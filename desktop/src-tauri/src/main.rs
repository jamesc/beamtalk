// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

// Windows-only, no-op elsewhere: without this, a release build links as a
// console-subsystem binary, so every launch of the installed app pops a
// black console window behind the picker's GUI (BT-2988, adversarial-review
// follow-up — missing from the standard Tauri v2 scaffold's own
// `main.rs.hbs` template was the actual bug; this restores it). Kept as
// console-subsystem in debug builds so `println!`/panics stay visible during
// `cargo tauri dev`.
#![cfg_attr(not(debug_assertions), windows_subsystem = "windows")]

//! Beamtalk desktop picker (ADR 0097, BT-2986): a Tauri shell over
//! `beamtalk-desktop-broker`'s connection-broker core and
//! `beamtalk-desktop-shell`'s attach/empty-state decision logic.
//!
//! See `../../README.md` for the toolchain this crate needs — not available
//! in every dev sandbox, including the one this crate was authored in. This
//! crate could not be built, run, or manually `QAed` there; treat it as
//! reviewed-but-unverified until built on a machine with the Tauri
//! toolchain (`cargo tauri dev`).

// `APP_COMMANDS` is read by `build.rs` (which `include!`s the file) and this
// module's tests; the binary itself registers the commands by name in
// `generate_handler!` below.
#[cfg_attr(not(test), allow(dead_code))]
mod app_commands;
mod commands;
mod dto;
mod ide;
mod launcher;
mod links;
mod logging;
// The menu is only installed on macOS (see the `cfg(target_os = "macos")`
// block below), so on other targets its items are unused outside tests.
#[cfg_attr(not(target_os = "macos"), allow(dead_code))]
mod menu;
mod projects;
mod state;

use std::sync::Mutex;

use tauri::{Emitter, Manager};

use logging::LoggingGuard;
use state::AppState;

fn main() {
    // Must run before any other `tracing::` call this process makes,
    // including the reap sweep and `resolve_launcher` calls in
    // `.setup()` just below — see `logging::init_logging`'s doc comment.
    // Managed as Tauri state (below, in `.setup()`) rather than left as a
    // local binding: `commands::quit_app` and this file's own
    // `RunEvent::ExitRequested` handler both need to call
    // `LoggingGuard::flush` explicitly at shutdown — a plain `let` binding
    // here would only flush on `main()`'s own scope exit, which
    // `app.run()` below may never reach (see `LoggingGuard::flush`'s doc
    // comment for why).
    let logging_guard = logging::init_logging();

    let wanted = projects::Wanted::default();
    projects::wanted_by(&wanted, &std::env::args().collect::<Vec<_>>());
    let mut builder = tauri::Builder::default()
        // Before the plugin: a second launch may ask while this one sets up.
        .manage(wanted)
        .plugin(tauri_plugin_single_instance::init(|app, argv, _cwd| {
            // Second launch: focus the existing picker rather than starting
            // a second broker (ADR 0097 / BT-2984 spike: "the broker/
            // coordinator process itself should be single-instance").
            if let Some(window) = app.get_webview_window("picker") {
                let _ = window.set_focus();
                let _ = window.unminimize();
            }
            projects::wanted_by(&app.state::<projects::Wanted>(), &argv);
            let _ = app.emit("open-the-wanted", ());
        }));

    builder = builder
        .plugin(
            tauri_plugin_window_state::Builder::new()
                .with_state_flags(commands::REMEMBERED)
                .build(),
        )
        .plugin(tauri_plugin_dialog::init())
        .manage(Mutex::new(menu::CloseKey::default()))
        .on_window_event(|window, event| {
            if let tauri::WindowEvent::Focused(focused) = event {
                menu::focus_changed(window.app_handle(), window.label(), *focused);
            }
        });

    // BT-3244: a custom app-wide menu, replacing Tauri's own auto-generated
    // default — see `menu::build`'s doc comment. Must be set via this
    // builder hook (not `AppHandle::set_menu` from inside `.setup()` below):
    // `Builder::build()` only auto-installs its own default menu when no
    // menu was configured here, so setting one here is what stops the
    // native ⌘W-bound "Close Window" item from ever being created, rather
    // than replacing it after the fact (`PredefinedMenuItem` has no
    // accelerator-override API to do that with anyway).
    //
    // macOS-only (adversarial-review follow-up): Tauri's own auto-install of
    // `Menu::default()` only ever happens on macOS (`Builder::build`'s
    // `#[cfg(target_os = "macos")]` block) — on Windows/Linux, a
    // `tauri::Builder` that never calls `.menu(...)` gets no menu bar at
    // all, since nothing else installs one. Calling `.menu(menu::build)`
    // unconditionally would therefore *add* a File/Edit/Window/Help menu bar
    // to every window on Windows/Linux that never had one, which is not
    // this issue's scope (its Windows/Linux acceptance criterion is limited
    // to verifying/documenting whether Ctrl+W reaches the page — see
    // `menu::build`'s doc comment). Gating the call, not `menu::build`
    // itself, mirrors Tauri's own source shape exactly: `Menu::default` is
    // written generically over any platform but is only ever *called* from
    // within that macOS-only block.
    #[cfg(target_os = "macos")]
    {
        builder = builder
            .menu(menu::build)
            .on_menu_event(|app_handle, event| menu_chosen(app_handle, &event));
    }

    let app = builder
        .setup(move |app| {
            sweep_orphans();
            let launcher = launcher::resolve_launcher(app.handle());
            tracing::info!(?launcher, "resolved the app's own IDE");
            let mut state = AppState::new(launcher);
            match beamtalk_desktop_broker::projects::default_file() {
                Ok(file) => state = state.remembering(file),
                Err(err) => tracing::warn!(%err, "when projects were last open is not kept"),
            }
            app.manage(state);
            // Asks the login shell: ready before the first attach, usually.
            let handle = app.handle().clone();
            std::thread::spawn(move || {
                let state = handle.state::<AppState>();
                state.search_path();
            });
            app.manage(Mutex::new(logging_guard));

            // BT-3252: the picker (`tauri.conf.json`'s static `"picker"`
            // window) is the app's only always-present window and has no
            // tray icon or other affordance to reopen it — unlike each
            // per-workspace window (`commands::attach_and_open_window`'s own
            // `on_window_event`), closing it (traffic-light button, or the
            // app-wide "Close Window" menu item / ⇧⌘W now that it targets
            // whichever window has OS focus) previously just destroyed that
            // window with no app-level follow-up, leaving the app running
            // invisibly whenever a workspace window was still attached.
            // Closing the picker is therefore treated as equivalent to
            // quitting the whole app — the simplest, most predictable
            // behavior, and consistent with what closing what looks like the
            // app's main window intuitively does. Uses
            // `commands::quit_app`, as the menu's Quit does.
            if let Some(picker) = app.get_webview_window("picker") {
                let app_handle_for_close = app.handle().clone();
                picker.on_window_event(move |event| {
                    if let tauri::WindowEvent::CloseRequested { api, .. } = event {
                        api.prevent_close();
                        commands::ask_and_quit(&app_handle_for_close);
                    }
                });
            } else {
                // Should be unreachable — `tauri.conf.json` declares
                // `"picker"` as a static window Tauri creates before
                // `.setup()` runs — but logged rather than assumed, since a
                // future config change removing/renaming it would otherwise
                // silently regress back to this issue's exact bug with no
                // signal at all.
                tracing::warn!(
                    "picker window not found during setup; its CloseRequested handler was not \
                     registered (BT-3252 regression: closing it would leave the app running \
                     invisibly)"
                );
            }

            Ok(())
        })
        .invoke_handler(tauri::generate_handler![
            commands::list_workspaces,
            commands::attach,
            projects::choose_folder,
            projects::new_project,
            projects::start,
            projects::stop,
            projects::open_in_browser,
            projects::show_folder,
            projects::show_log,
            projects::hide,
        ])
        .build(tauri::generate_context!())
        .expect("error while building the beamtalk desktop app");

    app.run(|app_handle, event| {
        // OS-level quit (Cmd-Q, taskbar close, SIGTERM, …) delivers
        // `ExitRequested` directly — it does not go through
        // `commands::quit_app`'s own detach-all (that only runs for the menu's
        // Quit and for closing the list). Without this handler, an OS-level quit would leave every
        // attached front running as an orphan until the next broker
        // restart's sweep found it, instead of terminating it immediately
        // (ADR 0097 Broker §4 — "Detach/quit terminates the front process").
        //
        // `Exit` too: when macOS itself ends the app (the Dock's Quit, logging
        // out), that is all it delivers. The second time finds nothing to do.
        if let tauri::RunEvent::ExitRequested { .. } | tauri::RunEvent::Exit = event {
            commands::remember_windows(app_handle);
            let state = app_handle.state::<AppState>();
            commands::detach_all(app_handle, &state);
            // Best-effort and idempotent (`LoggingGuard::flush` is a
            // `.take()`) — `commands::quit_app` already
            // calls this itself, so this only matters for an OS-level quit
            // (Cmd-Q, taskbar close, SIGTERM, …), which never goes through
            // it at all.
            if let Some(guard) = app_handle.try_state::<Mutex<LoggingGuard>>() {
                guard
                    .lock()
                    .unwrap_or_else(std::sync::PoisonError::into_inner)
                    .flush();
            }
        }
    });
}

/// The menu is there only on macOS (see [`main`]).
#[cfg_attr(not(target_os = "macos"), allow(dead_code))]
fn menu_chosen(app_handle: &tauri::AppHandle, event: &tauri::menu::MenuEvent) {
    if event.id() == menu::QUIT_ITEM_ID {
        commands::ask_and_quit(app_handle);
    } else if event.id() == menu::OPEN_FOLDER_ITEM_ID {
        projects::ask_for_folder(app_handle);
    } else {
        menu::handle_event(app_handle, event);
    }
}

fn sweep_orphans() {
    // Broker-restart duty (ADR 0097 Broker §4 / spike criterion (g)):
    // sweep any fronts orphaned by a previous, uncleanly-terminated
    // broker process before this one starts tracking anything new.
    match beamtalk_desktop_broker::reap::state_dir() {
        Ok(dir) => match beamtalk_desktop_broker::reap::sweep(&dir) {
            Ok(report) => {
                tracing::info!(?report, "swept orphaned fronts from a previous broker run");
            }
            Err(err) => tracing::warn!(%err, "orphan sweep failed"),
        },
        Err(err) => {
            tracing::warn!(%err, "could not resolve broker state dir; skipped orphan sweep");
        }
    }
}
