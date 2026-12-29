// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Which IDE a project opens with (BT-7348): the one that fits the Beamtalk its
//! workspace runs, from the places `beamtalk ide` takes it from, downloaded
//! after asking if it is on none of them. The app's own is what remains.

use std::path::{Path, PathBuf};

use beamtalk_desktop_broker::ide_release::launcher_version;
use beamtalk_desktop_broker::ide_source::{self, Archive, Choice, Ide};
use beamtalk_desktop_broker::{cli_ops, discovery, published};
use beamtalk_process::erl::Env;
use tauri::AppHandle;
use tauri_plugin_dialog::MessageDialogKind;

use crate::commands::{Question, ask, emit_progress, locked};
use crate::dto::VersionView;
use crate::launcher::Launcher;
use crate::projects;
use crate::state::AppState;

/// The launcher of the IDE to open the workspace `id` with, which runs already.
///
/// # Errors
///
/// Why there is none: a download failed, and the person doesn't want the app's
/// own instead.
pub fn launcher_for(app: &AppHandle, state: &AppState, id: &str) -> Result<PathBuf, String> {
    let own = state.launcher.path();
    let Launcher::Bundled(bundled) = &state.launcher else {
        return Ok(own);
    };
    // One too old to say what it runs gets the IDE of the installed Beamtalk.
    let runs = projects::version_of(state, id);
    let Some(version) = runs.or_else(|| projects::installed_version(state)) else {
        return Ok(own);
    };
    let archive = match choice(state, bundled, &version) {
        Choice::Here(ide) => return Ok(ide.launcher()),
        Choice::Published(archive) if is_offered(state, &archive, &version) => archive,
        Choice::Published(_) | Choice::None => return Ok(own),
    };
    let name = discovery::workspace_name(id);
    let title = format!("Download the IDE for {name}?");
    match offer(app, id, &title, "Use the app's own", &archive, &version) {
        Ok(Some(ide)) => return Ok(ide.launcher()),
        Ok(None) => {}
        Err(why) => {
            let instead = Question {
                window: "picker",
                title: "The IDE was not downloaded",
                message: &format!(
                    "The download failed: {why}\n\nThe app's own IDE may not fit {name}."
                ),
                verb: "Use the app's own",
                no: "Cancel",
                kind: MessageDialogKind::Warning,
            };
            if !ask(app, &instead) {
                return Err(why);
            }
        }
    }
    locked(&state.declined).insert(version);
    Ok(own)
}

/// Have the IDE of the installed Beamtalk on this computer, which `beamtalk ide`
/// opens the workspace `id` with in the browser. Nothing is downloaded for one
/// from before that command, which then says so itself. `false` if the person doesn't
/// want to download it.
///
/// # Errors
///
/// Why the download failed.
pub fn ready_for_browser(app: &AppHandle, state: &AppState, id: &str) -> Result<bool, String> {
    let env = Env::from_process();
    let (Some(version), Ok(root)) = (
        projects::installed_version(state),
        beamtalk_workspace::beamtalk_root_dir(),
    ) else {
        return Ok(true);
    };
    if !projects::has_ide_command(state) {
        return Ok(true);
    }
    let named = env.var_os(ide_source::IDE_DIR_VAR);
    let tree = source_tree(state);
    let found = ide_source::find(&root, None, tree.as_deref(), &version);
    if named.is_some_and(|dir| !dir.is_empty()) || !matches!(found, Ok(None)) {
        return Ok(true);
    }
    // What isn't published `beamtalk ide` says itself, and what to do then.
    match Archive::published_for(&version, &published::platform(), tree.as_deref()) {
        Ok(archive) => {
            let title = "Download the IDE?";
            Ok(offer(app, id, title, "Cancel", &archive, &version)?.is_some())
        }
        Err(_) => Ok(true),
    }
}

/// The version `runs` of a workspace as the list shows it: another one than the
/// app's only if it would open with an IDE that doesn't fit.
pub fn seen(state: &AppState, runs: &str) -> VersionView {
    let fits = match &state.launcher {
        Launcher::Named(_) => false,
        // Not known yet, and not waited for.
        Launcher::Bundled(_) if state.known_search_path().is_none() => true,
        Launcher::Bundled(bundled) => match choice(state, bundled, runs) {
            Choice::Here(_) => true,
            Choice::Published(archive) => is_offered(state, &archive, runs),
            Choice::None => false,
        },
    };
    let own = launcher_version(&state.launcher.path());
    VersionView::new(runs, if fits { Some(runs) } else { own.as_deref() })
}

/// Whether `archive` is offered for a workspace that runs `version`: not after a
/// no. Of the nightlies only the newest has its IDE published, so there it must
/// be the installed one.
fn is_offered(state: &AppState, archive: &Archive, version: &str) -> bool {
    !locked(&state.declined).contains(version)
        && (!archive.is_nightly() || projects::installed_version(state).as_deref() == Some(version))
}

fn choice(state: &AppState, bundled: &Path, version: &str) -> Choice {
    beamtalk_workspace::beamtalk_root_dir().map_or(Choice::None, |root| {
        let tree = source_tree(state);
        let platform = published::platform();
        ide_source::choose(&root, tree.as_deref(), bundled, version, &platform)
    })
}

/// The source tree that the installed `beamtalk` was built in, if it was.
fn source_tree(state: &AppState) -> Option<PathBuf> {
    let program = cli_ops::resolve_cli_path(state.search_path()).ok()?;
    ide_source::source_tree_of(&program)
}

/// Ask whether to download `archive`, and do it. `None` for a no.
fn offer(
    app: &AppHandle,
    id: &str,
    title: &str,
    no: &str,
    archive: &Archive,
    version: &str,
) -> Result<Option<Ide>, String> {
    let wanted = ask(
        app,
        &Question {
            window: "picker",
            title,
            message: &archive.question(version),
            verb: "Download",
            no,
            kind: MessageDialogKind::Info,
        },
    );
    tracing::info!(workspace_id = id, version, wanted, "asked for a download");
    if !wanted {
        return Ok(None);
    }
    emit_progress(app, id, "downloading");
    let root = beamtalk_workspace::beamtalk_root_dir().map_err(|e| e.to_string())?;
    archive
        .install(
            &Env::from_process(),
            &root,
            version,
            published::fetch,
            || tracing::info!("waiting for another download of an IDE"),
        )
        .map(Some)
        .map_err(|e| {
            tracing::error!(workspace_id = id, version, error = ?e, "the download failed");
            let why: Vec<_> = e.chain().map(ToString::to_string).collect();
            format!("{}.", why.join(": "))
        })
}

#[cfg(test)]
mod tests {
    use super::*;
    use beamtalk_desktop_broker::ide_source::choose;

    #[test]
    fn a_nightly_that_is_not_installed_and_one_declined_are_not_offered() {
        // Without a `beamtalk`, no nightly is the installed one.
        let state = AppState::new(Launcher::Bundled(PathBuf::new()));
        let nowhere = Path::new("/nonexistent");
        let of = |version: &str| match choose(nowhere, None, nowhere, version, "linux-x86_64") {
            Choice::Published(archive) => archive,
            _ => panic!("{version} has no published IDE"),
        };
        let nightly = "0.12.0-nightly+abc1234";
        assert!(is_offered(&state, &of("0.12.0"), "0.12.0"));
        assert!(!is_offered(&state, &of(nightly), nightly));
        locked(&state.declined).insert("0.12.0".to_string());
        assert!(!is_offered(&state, &of("0.12.0"), "0.12.0"));
    }
}
