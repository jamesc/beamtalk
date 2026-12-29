// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! The window of the list of projects, and what ends the app (ADR 0097's
//! amendment for BT-7349).
//!
//! It is one window, `picker`, with two forms. *Alone* it is a window like any
//! other: the app starts with it and shows there what is being opened, or why
//! that failed. *Over* a project's window it has no frame and sits below the
//! project's name. It is hidden, never closed, so that it keeps what it is doing.

#![allow(clippy::needless_pass_by_value)]

use std::sync::Mutex;
use std::time::{Duration, Instant};

use serde::Serialize;
use tauri::{AppHandle, Emitter, LogicalPosition, LogicalSize, Manager, WebviewWindow};

use beamtalk_desktop_shell::attach::window_label;

use crate::commands::{self, locked};
use crate::projects::Wanted;
use crate::state::AppState;

pub const LABEL: &str = "picker";

const ALONE: LogicalSize<f64> = LogicalSize::new(720.0, 480.0);
const ALONE_AT_LEAST: LogicalSize<f64> = LogicalSize::new(520.0, 360.0);
/// Over a project's window: its width, and the height within which it is as high as
/// what the page shows.
const OVER_WIDTH: f64 = 500.0;
const OVER_HEIGHT: std::ops::RangeInclusive<f64> = 160.0..=440.0;
/// As `ui/style.css` has it for the list in the app's own window.
#[cfg(target_os = "macos")]
const CORNERS: f64 = 10.0;
/// From the corner of the IDE's page: below the project's name.
const BELOW_THE_NAME: LogicalPosition<f64> = LogicalPosition::new(12.0, 38.0);

/// A click on the project's name first gives its window the focus, which puts
/// the list away, and then asks for it. So soon after, it means: away with it.
const SAME_CLICK: Duration = Duration::from_millis(400);

/// The dialog that asks for a folder gives the focus back to the project's window when
/// it goes. So soon after a failure that is no wish to put the list away, which says why.
const JUST_FAILED: Duration = Duration::from_secs(1);

/// Where the list is.
#[derive(Debug, Clone, PartialEq, Eq)]
enum Place {
    Alone,
    /// Over the window with this label.
    Over(String),
    Hidden,
}

/// What is known about the list's window and the projects' windows around it.
#[derive(Debug)]
pub struct ListWindow {
    place: Place,
    /// The window that put the list away by getting the focus, and when.
    put_away_by: Option<(String, Instant)>,
    /// When what the list was asked to do failed.
    failed: Option<Instant>,
    /// The project's window that had the focus last.
    last_used: Option<String>,
    /// How high the list was over a window, so that it appears so.
    height: f64,
}

impl Default for ListWindow {
    /// As the app starts (`tauri.conf.json`).
    fn default() -> Self {
        Self {
            place: Place::Alone,
            put_away_by: None,
            failed: None,
            last_used: None,
            height: *OVER_HEIGHT.end(),
        }
    }
}

impl ListWindow {
    /// Whether the list over a window stays although that gets the focus. Once.
    fn stays(&mut self, now: Instant) -> bool {
        let failed = self.failed.take();
        matches!(self.place, Place::Over(_))
            && failed.is_some_and(|at| now.duration_since(at) < JUST_FAILED)
    }

    /// The project's window `label` got the focus. Whether the list goes away.
    fn focused(&mut self, label: &str, now: Instant) -> bool {
        self.last_used = Some(label.to_string());
        let goes = matches!(self.place, Place::Over(_));
        if goes {
            self.place = Place::Hidden;
            self.put_away_by = Some((label.to_string(), now));
        }
        goes
    }

    /// The window `label` asks for the list. Whether it is shown.
    fn asked(&mut self, label: &str, now: Instant) -> bool {
        let same_click = self
            .put_away_by
            .take()
            .is_some_and(|(by, at)| by == label && now.duration_since(at) < SAME_CLICK);
        let over = Place::Over(label.to_string());
        if same_click || self.place == over {
            self.place = Place::Hidden;
            return false;
        }
        self.place = over;
        true
    }

    /// The page is `height` high. The height of the window if that changes.
    fn fitted(&mut self, height: f64) -> Option<f64> {
        let height = height.clamp(*OVER_HEIGHT.start(), *OVER_HEIGHT.end());
        let changes =
            matches!(self.place, Place::Over(_)) && height.to_bits() != self.height.to_bits();
        changes.then(|| {
            self.height = height;
            height
        })
    }

    fn is_shown(&self) -> bool {
        self.place != Place::Hidden
    }
}

/// What the page hears when its window is shown or hidden.
#[derive(Debug, Clone, Serialize)]
struct Shown {
    visible: bool,
    /// Whether it is over a project's window.
    over: bool,
    /// The project that did not open while the list was hidden.
    failed: Option<String>,
}

fn state(app: &AppHandle) -> tauri::State<'_, Mutex<ListWindow>> {
    app.state()
}

fn tell(app: &AppHandle, failed: Option<&str>) {
    let place = locked(&state(app)).place.clone();
    let shown = Shown {
        visible: place != Place::Hidden,
        over: matches!(place, Place::Over(_)),
        failed: failed.map(str::to_string),
    };
    let _ = app.emit_to(LABEL, "list-shown", shown);
}

/// Show the list over the project's window `label`, or put it away if it is
/// there already.
pub fn toggle_over(app: &AppHandle, label: &str) {
    let (Some(ide), Some(list)) = (app.get_webview_window(label), app.get_webview_window(LABEL))
    else {
        return;
    };
    // It can't appear over a window that fills the screen on macOS: that has a
    // space of its own.
    if cfg!(target_os = "macos") && ide.is_fullscreen().unwrap_or(false) {
        return show_alone(app, None);
    }
    if asks_in_the_list(app) {
        return;
    }
    if !locked(&state(app)).asked(label, Instant::now()) {
        let _ = list.hide();
        return tell(app, None);
    }
    let height = locked(&state(app)).height;
    if let Err(e) = place_over(&ide, &list, height) {
        tracing::warn!(error = %e, "could not place the list over the window");
    }
    tell(app, None);
}

/// Whether the app is asking something while the list is there: the question may
/// belong to it, and would go with it.
fn asks_in_the_list(app: &AppHandle) -> bool {
    !app.state::<AppState>().asking.is_idle() && locked(&state(app)).is_shown()
}

fn below_the_name(ide: &WebviewWindow) -> tauri::Result<LogicalPosition<f64>> {
    let scale = ide.scale_factor()?;
    let corner = ide.inner_position()?.to_logical::<f64>(scale);
    Ok(LogicalPosition::new(
        corner.x + BELOW_THE_NAME.x,
        corner.y + BELOW_THE_NAME.y,
    ))
}

/// The page of the list is `height` high now. Over a project's window the list is as
/// high as that.
#[tauri::command(async)]
pub fn fit(height: f64, app: AppHandle) {
    let (fitted, place) = {
        let state = state(&app);
        let mut list = locked(&state);
        (list.fitted(height), list.place.clone())
    };
    let (Some(height), Place::Over(label)) = (fitted, place) else {
        return;
    };
    let (Some(ide), Some(list)) = (
        app.get_webview_window(&label),
        app.get_webview_window(LABEL),
    ) else {
        return;
    };
    // macOS may keep the lower corner in its place.
    let fitted = list
        .set_size(LogicalSize::new(OVER_WIDTH, height))
        .and_then(|()| below_the_name(&ide))
        .and_then(|at| list.set_position(at));
    if let Err(e) = fitted {
        tracing::warn!(error = %e, "could not fit the list's window");
    }
}

fn place_over(ide: &WebviewWindow, list: &WebviewWindow, height: f64) -> tauri::Result<()> {
    let at = below_the_name(ide)?;
    list.unmaximize()?;
    list.set_decorations(false)?;
    list.set_skip_taskbar(true)?;
    list.set_min_size(None::<LogicalSize<f64>>)?;
    list.set_size(LogicalSize::new(OVER_WIDTH, height))?;
    #[cfg(target_os = "macos")]
    crate::mac::round(list, Some(CORNERS))?;
    list.set_position(at)?;
    list.show()?;
    // Some window managers place a window that appears themselves.
    list.set_position(at)?;
    list.set_focus()
}

/// Show the list as a window of its own. `failed` is a project that did not open.
pub fn show_alone(app: &AppHandle, failed: Option<&str>) {
    let Some(list) = app.get_webview_window(LABEL) else {
        return;
    };
    let before = std::mem::replace(&mut locked(&state(app)).place, Place::Alone);
    let shown = || -> tauri::Result<()> {
        if before != Place::Alone {
            #[cfg(target_os = "macos")]
            crate::mac::round(&list, None)?;
            list.set_decorations(true)?;
            list.set_skip_taskbar(false)?;
            list.set_size(ALONE)?;
            list.set_min_size(Some(ALONE_AT_LEAST))?;
            list.center()?;
        }
        list.unminimize()?;
        list.show()?;
        list.set_focus()
    };
    if let Err(e) = shown() {
        tracing::warn!(error = %e, "could not show the list");
    }
    tell(app, failed);
}

/// Put the list away. The app goes on.
pub fn hide(app: &AppHandle) {
    locked(&state(app)).place = Place::Hidden;
    if let Some(list) = app.get_webview_window(LABEL) {
        let _ = list.hide();
    }
    tell(app, None);
}

/// Show the list where it is of use now: over the project's window that has the
/// focus, else alone.
pub fn show(app: &AppHandle) {
    match focused(app) {
        Some(label) if label != LABEL => {
            if !locked(&state(app)).is_shown() {
                toggle_over(app, &label);
            }
        }
        Some(_) => {}
        None => show_alone(app, None),
    }
}

/// The menu's *Projects…*, and its key.
pub fn chosen_in_menu(app: &AppHandle) {
    match focused(app) {
        Some(label) if label == LABEL => {
            let _ = app.emit_to(LABEL, "projects-key", ());
        }
        Some(label) => toggle_over(app, &label),
        None => show_alone(app, None),
    }
}

/// The page in the window `label` followed the link to the list, or its key was
/// pressed there. Any page can do that at any moment, so only one counts that the
/// person has in front of them.
pub fn asked_by_page(app: &AppHandle, label: &str) {
    let (app, label) = (app.clone(), label.to_string());
    // Not in the webview's own callback, which waits for the answer.
    std::thread::spawn(move || {
        if focused(&app).as_deref() == Some(&label) {
            toggle_over(&app, &label);
        }
    });
}

fn focused(app: &AppHandle) -> Option<String> {
    let windows = app.webview_windows();
    let focused = windows
        .into_iter()
        .find(|(_, window)| window.is_focused().unwrap_or(false));
    focused.map(|(label, _)| label)
}

/// The window `label` got the focus. If it is a project's, the list over it goes,
/// unless that is asking something.
pub fn window_focused(app: &AppHandle, label: &str) {
    let Some(app_state) = app.try_state::<AppState>().filter(|_| label != LABEL) else {
        return;
    };
    if !app_state.asking.is_idle() {
        return;
    }
    if locked(&state(app)).stays(Instant::now()) {
        if let Some(list) = app.get_webview_window(LABEL) {
            let _ = list.set_focus();
        }
        return;
    }
    if locked(&state(app)).focused(label, Instant::now()) {
        if let Some(list) = app.get_webview_window(LABEL) {
            let _ = list.hide();
        }
        tell(app, None);
    }
}

/// Escape in the list over a project's window.
#[tauri::command(async)]
pub fn put_away(app: AppHandle) {
    if asks_in_the_list(&app) {
        return;
    }
    let place = locked(&state(&app)).place.clone();
    if let Place::Over(label) = place {
        hide(&app);
        if let Some(window) = app.get_webview_window(&label) {
            let _ = window.set_focus();
        }
    }
}

/// The person closes the list.
pub fn close_asked(app: &AppHandle) {
    let app_state = app.state::<AppState>();
    // The question may belong to this very window, and is to be answered first.
    if !app_state.asking.is_idle() {
        return;
    }
    let alone = locked(&state(app)).place == Place::Alone;
    if alone && ends_without_windows() && !goes_on(&app_state) {
        commands::ask_and_quit(app);
    } else {
        hide(app);
    }
}

/// Whether the app ends with its last window: not on macOS, where it stays in
/// the Dock.
fn ends_without_windows() -> bool {
    !cfg!(target_os = "macos")
}

/// Whether a project's window is open or the app is doing or asking something.
fn goes_on(app_state: &AppState) -> bool {
    !locked(&app_state.attach).attached_ids().is_empty()
        || !app_state.work.is_idle()
        || !app_state.asking.is_idle()
}

/// What becomes of the app after a project's window went.
#[derive(Debug, PartialEq, Eq)]
enum Then {
    GoOn,
    ShowTheList,
    Quit,
}

/// `closed`: the person closed the window. Else the app has done something that
/// they asked for, such as stopping a project.
fn then(place: &Place, over_is_open: bool, goes_on: bool, closed: bool) -> Then {
    match place {
        Place::Over(_) if over_is_open => Then::GoOn,
        Place::Over(_) => Then::ShowTheList,
        Place::Hidden if goes_on => Then::GoOn,
        Place::Hidden if !closed => Then::ShowTheList,
        Place::Hidden if ends_without_windows() => Then::Quit,
        Place::Alone | Place::Hidden => Then::GoOn,
    }
}

/// Look after the app when a project's window was closed or work is done: it must
/// not run without a window that a person can get at.
pub fn settle(app: &AppHandle, closed: bool) {
    let app_state = app.state::<AppState>();
    if app_state.quitting.is_cancelled() {
        return;
    }
    let place = locked(&state(app)).place.clone();
    let over_is_open = match &place {
        Place::Over(label) => is_open(&app_state, label),
        _ => false,
    };
    match then(&place, over_is_open, goes_on(&app_state), closed) {
        Then::GoOn => {}
        Then::ShowTheList => show_alone(app, None),
        Then::Quit => {
            if !commands::quit_if_allowed(app, &app_state) {
                show_alone(app, None);
            }
        }
    }
}

/// Whether the project's window `label` is open. Asks what is attached: a window
/// that was just destroyed can still be found for a moment.
fn is_open(app_state: &AppState, label: &str) -> bool {
    locked(&app_state.attach)
        .attached_ids()
        .iter()
        .any(|id| window_label(id) == label)
}

/// Do something that a person asked for, with the project `id` if there is one yet.
/// The app doesn't end meanwhile, and a list that was put away comes back if it fails.
pub fn working<T, E>(
    app: &AppHandle,
    id: Option<&str>,
    work: impl FnOnce() -> Result<T, E>,
) -> Result<T, E> {
    let app_state = app.state::<AppState>();
    let underway = app_state.work.begin();
    let done = work();
    drop(underway);
    locked(&state(app)).failed = done.is_err().then(Instant::now);
    let hidden = !locked(&state(app)).is_shown();
    if done.is_err() && hidden && !app_state.quitting.is_cancelled() {
        show_alone(app, id);
    } else {
        settle(app, false);
    }
    done
}

/// The project's window opened: the list has done its work.
pub fn project_opened(app: &AppHandle) {
    if app.state::<AppState>().asking.is_idle() {
        hide(app);
    }
}

/// Bring the app to the front: its icon was clicked with no window open, or it was
/// started a second time, with `wanted` for a certain project.
pub fn come_forward(app: &AppHandle, wanted: bool) {
    // While the app starts, it opens what is wanted anyway.
    let Some(app_state) = app.try_state::<AppState>() else {
        return;
    };
    if !wanted {
        if let Some(window) = last_used(app, &app_state) {
            let _ = window.unminimize();
            let _ = window.show();
            let _ = window.set_focus();
            return;
        }
        if locked(&state(app)).place == Place::Hidden && app_state.work.is_idle() {
            app.state::<Wanted>().want_the_last();
        }
    }
    show_alone(app, None);
}

fn last_used(app: &AppHandle, app_state: &AppState) -> Option<WebviewWindow> {
    let last = locked(&state(app)).last_used.clone();
    let any = locked(&app_state.attach)
        .attached_ids()
        .first()
        .map(|id| window_label(id));
    last.filter(|label| is_open(app_state, label))
        .or(any)
        .and_then(|label| app.get_webview_window(&label))
}

/// The window that a question belongs to: the one with the label `about` if it can
/// be seen, else the one used last, else the list, which is shown for it.
pub fn to_ask_in(app: &AppHandle, about: &str) -> Option<WebviewWindow> {
    let app_state = app.state::<AppState>();
    let seen = |window: &WebviewWindow| {
        window.is_visible().unwrap_or(false) && !window.is_minimized().unwrap_or(false)
    };
    app.get_webview_window(about)
        .filter(seen)
        .or_else(|| last_used(app, &app_state).filter(seen))
        .or_else(|| {
            show_alone(app, None);
            app.get_webview_window(LABEL)
        })
}

#[cfg(test)]
mod tests {
    use super::*;

    fn over(label: &str) -> Place {
        Place::Over(label.to_string())
    }

    #[test]
    fn the_same_way_opens_the_list_and_puts_it_away() {
        let mut list = ListWindow::default();
        let now = Instant::now();
        assert!(list.asked("ws-a", now));
        assert_eq!(list.place, over("ws-a"));
        assert!(!list.asked("ws-a", now));
        assert!(!list.is_shown());
        assert!(list.asked("ws-a", now));
        assert!(list.asked("ws-b", now), "it goes to the window that asks");
        assert_eq!(list.place, over("ws-b"));
    }

    #[test]
    fn a_click_on_the_name_puts_the_list_away_and_a_later_one_opens_it() {
        let mut list = ListWindow::default();
        let now = Instant::now();
        assert!(list.asked("ws-a", now));
        // The click gives the window the focus, and then follows the link.
        assert!(list.focused("ws-a", now));
        assert!(!list.asked("ws-a", now + SAME_CLICK / 4));
        assert!(!list.is_shown());
        assert!(list.asked("ws-a", now + SAME_CLICK / 2));

        assert!(list.focused("ws-a", now));
        assert!(list.asked("ws-a", now + SAME_CLICK * 2));
        assert!(list.focused("ws-a", now));
        assert!(list.asked("ws-b", now), "another window's name opens it");
    }

    #[test]
    fn the_list_over_a_window_is_as_high_as_its_page_up_to_a_limit() {
        let mut list = ListWindow::default();
        assert_eq!(
            list.fitted(300.0),
            None,
            "alone it has the size it was given"
        );
        assert!(list.asked("ws-a", Instant::now()));
        assert_eq!(list.fitted(300.0), Some(300.0));
        assert_eq!(list.fitted(300.0), None);
        assert_eq!(list.fitted(9000.0), Some(440.0));
        assert_eq!(list.fitted(1.0), Some(160.0));
    }

    #[test]
    fn only_the_list_over_a_window_goes_when_that_gets_the_focus() {
        let mut list = ListWindow::default();
        assert!(!list.focused("ws-a", Instant::now()));
        assert_eq!(list.place, Place::Alone);
        assert_eq!(list.last_used.as_deref(), Some("ws-a"));
    }

    #[test]
    fn the_list_that_says_what_failed_stays_when_the_dialog_gives_the_focus_back() {
        let mut list = ListWindow::default();
        let now = Instant::now();
        assert!(list.asked("ws-a", now));
        list.failed = Some(now);
        assert!(list.stays(now + JUST_FAILED / 2));
        assert!(!list.stays(now + JUST_FAILED / 2), "only once");
        list.failed = Some(now);
        assert!(!list.stays(now + JUST_FAILED * 2));
    }

    #[test]
    fn the_app_never_runs_without_a_window_but_in_the_dock() {
        let closed = true;
        let hidden = Place::Hidden;
        assert_eq!(then(&hidden, false, true, closed), Then::GoOn);
        let end = if cfg!(target_os = "macos") {
            Then::GoOn
        } else {
            Then::Quit
        };
        assert_eq!(then(&hidden, false, false, closed), end);
        // Stopped, say: the person didn't close anything.
        assert_eq!(then(&hidden, false, false, false), Then::ShowTheList);
        assert_eq!(then(&Place::Alone, false, false, closed), Then::GoOn);
        // What the list was over is gone.
        assert_eq!(then(&over("ws-a"), false, true, closed), Then::ShowTheList);
        assert_eq!(then(&over("ws-a"), true, true, false), Then::GoOn);
    }
}
