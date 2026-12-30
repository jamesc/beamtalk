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
mod failures;
mod ide;
mod launcher;
mod links;
mod list_window;
mod logging;
#[cfg(target_os = "macos")]
mod mac;
// The menu is only installed on macOS (see the `cfg(target_os = "macos")`
// block below), so on other targets its items are unused outside tests.
#[cfg_attr(not(target_os = "macos"), allow(dead_code))]
mod menu;
mod projects;
mod state;
mod waits;

use std::sync::Mutex;

use tauri::Manager;

use logging::LoggingGuard;
use state::AppState;

fn main() {
    // First: nothing else may run while the environment changes.
    #[cfg(target_os = "linux")]
    keep_appimage_on_x11();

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

    let wanted = wanted_at_start();
    let mut builder = tauri::Builder::default()
        // Before the plugin: a second launch may ask while this one sets up.
        .manage(wanted)
        .manage(Mutex::new(list_window::ListWindow::default()))
        .plugin(tauri_plugin_single_instance::init(|app, argv, _cwd| {
            // A second start: this one goes on (ADR 0097).
            let wanted = app.state::<projects::Wanted>().by(&argv);
            list_window::come_forward(app, wanted);
        }));

    builder = builder
        .plugin(
            tauri_plugin_window_state::Builder::new()
                .with_state_flags(commands::REMEMBERED)
                // It changes its form and place.
                .with_denylist(&[list_window::LABEL])
                .build(),
        )
        .plugin(tauri_plugin_dialog::init())
        .manage(Mutex::new(menu::Keys::default()))
        .on_window_event(|window, event| {
            if let tauri::WindowEvent::Focused(focused) = event {
                menu::focus_changed(window.app_handle(), window.label(), *focused);
                if *focused {
                    list_window::window_focused(window.app_handle(), window.label());
                }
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

            // The list is hidden, not closed (`list_window`).
            if let Some(list) = app.get_webview_window(list_window::LABEL) {
                let handle = app.handle().clone();
                list.on_window_event(move |event| {
                    if let tauri::WindowEvent::CloseRequested { api, .. } = event {
                        api.prevent_close();
                        list_window::close_asked(&handle);
                    }
                });
            } else {
                // `tauri.conf.json` declares it. Without it nothing here works.
                tracing::error!("the window of the list is missing");
            }

            Ok(())
        })
        .invoke_handler(tauri::generate_handler![
            commands::list_workspaces,
            commands::attach,
            projects::choose_folder,
            projects::new_project,
            projects::start,
            projects::stop_question,
            projects::stop,
            projects::restart,
            list_window::put_away,
            list_window::fit,
            projects::open_in_browser,
            projects::show_folder,
            projects::show_log,
            projects::hide,
        ])
        .build(tauri::generate_context!())
        .expect("error while building the beamtalk desktop app");

    app.run(|app_handle, event| {
        // The app's icon in the Dock was clicked. What AppKit says about visible
        // windows is not asked: the app knows better which count.
        #[cfg(target_os = "macos")]
        if let tauri::RunEvent::Reopen { .. } = event {
            list_window::come_forward(app_handle, false);
        }
        // OS-level quit (Cmd-Q, taskbar close, SIGTERM, …) delivers
        // `ExitRequested` directly — it does not go through
        // `commands::quit_app`'s own detach-all (that only runs for the menu's
        // Quit and for closing the last window). Without this handler, an
        // OS-level quit would leave every attached front running as an orphan until the next broker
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

/// What the command line asks for, else the last project.
fn wanted_at_start() -> projects::Wanted {
    let wanted = projects::Wanted::default();
    if !wanted.by(&std::env::args().collect::<Vec<_>>()) {
        wanted.want_the_last();
    }
    wanted
}

/// Runs the `AppImage` through X11, on a Wayland desktop too. Wayland lets no app place
/// its windows, and the list of projects opens below the project's name
/// (`list_window::place_over`). The start script of the `AppImage` did this until
/// tauri-cli 2.12 (BT-7540): as there, also for an extracted one, and whatever
/// `GDK_BACKEND` the session has.
#[cfg(target_os = "linux")]
fn keep_appimage_on_x11() {
    // The start script exports `APPDIR`. An app that another `AppImage` starts inherits
    // that one's, so this program has to be in it.
    let Some(dir) = std::env::var_os("APPDIR").filter(|dir| !dir.is_empty()) else {
        return;
    };
    let (Ok(dir), Ok(exe)) = (std::fs::canonicalize(dir), std::env::current_exe()) else {
        return;
    };
    if exe.starts_with(dir) {
        // SAFETY: `main` calls this before it starts a thread, so no other thread
        // reads the environment.
        unsafe { std::env::set_var("GDK_BACKEND", "x11") };
    }
}

/// The menu is there only on macOS (see [`main`]).
#[cfg_attr(not(target_os = "macos"), allow(dead_code))]
fn menu_chosen(app_handle: &tauri::AppHandle, event: &tauri::menu::MenuEvent) {
    if event.id() == menu::QUIT_ITEM_ID {
        commands::ask_and_quit(app_handle);
    } else if event.id() == menu::OPEN_FOLDER_ITEM_ID {
        projects::ask_for_folder(app_handle);
    } else if event.id() == menu::PROJECTS_ITEM_ID {
        list_window::chosen_in_menu(app_handle);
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
