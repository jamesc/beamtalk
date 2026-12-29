// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

// As in `commands.rs`: Tauri fixes the signatures of commands.
#![allow(clippy::needless_pass_by_value)]

//! The commands of the list of projects besides opening one (BT-7347): choose
//! or create a project, start and stop its workspace, show its folder or its
//! log, open it in the browser, take it off the list.
//!
//! They run off the main thread, like those in [`crate::commands`]; the native
//! dialogs they wait for need that too.

use std::path::{Path, PathBuf};
use std::sync::Mutex;

use tauri::{AppHandle, Emitter, State};
use tauri_plugin_dialog::{DialogExt, FileDialogBuilder};

use beamtalk_desktop_broker::cli_ops::{self, BROWSER_IDE_GRACE, BrowserIde, Cli};
use beamtalk_desktop_broker::discovery::{self, WorkspaceSummary, default_node_name};
use beamtalk_desktop_broker::error::BrokerError;
use beamtalk_desktop_broker::{browser, readiness};
use beamtalk_process::erl::Env;
use beamtalk_workspace::unsaved_edits::unsaved_edits_notice;

use crate::commands::{self, detach_internal, emit_progress, locked};
use crate::dto::{AttachOutcome, Failure, Help, StopQuestion, short};
use crate::state::AppState;
use crate::{ide, list_window};

/// Stands for the choice of a folder in [`AppState::closing`]; no id has a space.
const CHOOSING: &str = "a folder";

/// Every workspace of this computer, and the projects chosen here that have
/// none yet.
pub fn all(state: &AppState) -> Result<Vec<WorkspaceSummary>, BrokerError> {
    let mut found = discovery::discover_workspaces()?;
    let mut chosen = locked(&state.chosen);
    chosen.retain(|id, _| found.iter().all(|workspace| workspace.id != *id));
    found.extend(chosen.iter().map(|(id, folder)| WorkspaceSummary {
        id: id.clone(),
        project_path: Some(folder.clone()),
        node_name: default_node_name(id),
        alive: false,
        version: None,
        last_active: None,
        started: None,
        stopped_idle: false,
        no_application: None,
    }));
    Ok(found)
}

/// Ask for the folder of a project. Answers the id of its workspace, which may
/// not exist yet; `None` if the person chose nothing.
#[tauri::command(async)]
pub fn choose_folder(app: AppHandle, state: State<'_, AppState>) -> Result<Option<String>, String> {
    list_window::working(&app, None, || choose_known(&app, &state))
}

fn choose_known(app: &AppHandle, state: &AppState) -> Result<Option<String>, String> {
    let Some(folder) = choose(app, state, |dialog| {
        dialog.set_title("Open a folder").blocking_pick_folder()
    }) else {
        return Ok(None);
    };
    let known = discovery::discover_workspaces().map_err(|e| e.to_string())?;
    let id = workspace_of(&folder, &known)?;
    if known.iter().all(|workspace| workspace.id != id) {
        locked(&state.chosen).insert(id.clone(), folder);
    }
    // The person wants it: it is on the list again, whatever comes of it.
    remember(state, |projects| projects.opened(&id));
    Ok(Some(id))
}

/// Ask for the place and name of a new project and create it. Answers like
/// [`choose_folder`].
#[tauri::command(async)]
pub fn new_project(app: AppHandle, state: State<'_, AppState>) -> Result<Option<String>, String> {
    list_window::working(&app, None, || create(&app, &state))
}

fn create(app: &AppHandle, state: &AppState) -> Result<Option<String>, String> {
    let Some(folder) = choose(app, state, |dialog| {
        dialog
            .set_title("New project")
            .set_file_name("my_project")
            .blocking_save_file()
    }) else {
        return Ok(None);
    };
    let (Some(parent), Some(name)) = (folder.parent(), folder.file_name()) else {
        return Err(format!("{} can't be a project.", folder.display()));
    };
    with_cli(state, |cli| {
        cli.new_project(&name.to_string_lossy(), parent)
    })
    .map_err(|e| format!("No project was made: {}", reason(&e)))?;
    let id = workspace_of(&folder, &[])?;
    locked(&state.chosen).insert(id.clone(), folder);
    // One that was here before may have been taken off the list.
    remember(state, |projects| projects.opened(&id));
    Ok(Some(id))
}

/// Show a dialog that chooses a path; not a second one while one is open.
fn choose(
    app: &AppHandle,
    state: &AppState,
    show: impl FnOnce(FileDialogBuilder<tauri::Wry>) -> Option<tauri_plugin_dialog::FilePath>,
) -> Option<PathBuf> {
    if !locked(&state.closing).insert(CHOOSING.to_string()) {
        return None;
    }
    let window = list_window::to_ask_in(app, list_window::LABEL);
    let asking = state.asking.begin();
    let mut dialog = app.dialog().file();
    if let Some(window) = window {
        dialog = dialog.set_parent(&window);
    }
    // GTK's dialog else starts at "Recent", where no folder can be chosen. The
    // others start where they were last.
    #[cfg(target_os = "linux")]
    if let Some(home) = dirs::home_dir() {
        dialog = dialog.set_directory(home);
    }
    let chosen = show(dialog);
    drop(asking);
    locked(&state.closing).remove(CHOOSING);
    chosen?.into_path().ok()
}

/// The id of the workspace of the project in `folder`: one of `known`, the
/// running one first, else the one that starting it would create.
fn workspace_of(folder: &Path, known: &[WorkspaceSummary]) -> Result<String, String> {
    if !folder.join("beamtalk.toml").is_file() {
        return Err(format!(
            "{} is no Beamtalk project: there is no beamtalk.toml in it.",
            crate::dto::short(folder, dirs::home_dir().as_deref())
        ));
    }
    let own = beamtalk_workspace::generate_workspace_id(folder).map_err(|e| e.to_string())?;
    let real = |path: &Path| path.canonicalize().ok();
    let here = real(folder);
    Ok(known
        .iter()
        .filter(|workspace| workspace.project_path.as_deref().and_then(real) == here)
        .max_by_key(|workspace| (workspace.alive, workspace.id == own, workspace.last_active))
        .map_or(own, |workspace| workspace.id.clone()))
}

/// Start the workspace without opening it.
#[tauri::command(async)]
pub fn start(
    workspace_id: String,
    app: AppHandle,
    state: State<'_, AppState>,
) -> Result<(), Failure> {
    list_window::working(&app, Some(&workspace_id), || {
        ensure_running(&app, &state, &workspace_id).map(drop)
    })
}

/// Start the workspace of a project if it doesn't run, and say whether that was needed.
pub fn ensure_running(app: &AppHandle, state: &AppState, id: &str) -> Result<bool, Failure> {
    let failed = |why: &str, helps: &[Help]| Failure::new(format!("Did not start: {why}"), helps);
    let workspace = find(state, id)?;
    if workspace.alive {
        return Ok(false);
    }
    let Some(folder) = workspace.project_path else {
        return Err(failed(
            "its folder is not known. Open that again, with “Open a folder…” in the list.",
            &[],
        ));
    };
    if !folder.is_dir() {
        let gone = format!(
            "the folder {} is not there any more. If you moved it, open it at its new place.",
            short(&folder, dirs::home_dir().as_deref())
        );
        return Err(failed(&gone, &[Help::Retry]));
    }
    emit_progress(app, id, "starting");
    tracing::info!(workspace_id = id, "starting the workspace");
    with_cli(state, |cli| cli.start_workspace(id, &folder))
        .map(|()| true)
        .map_err(|e| {
            tracing::error!(workspace_id = id, error = %e, "the workspace did not start");
            let helps: &[Help] = match e {
                BrokerError::CliFailed(..) => &[Help::Retry, Help::Log],
                _ => &[Help::Retry],
            };
            failed(&reason(&e), helps)
        })
}

fn find(state: &AppState, id: &str) -> Result<WorkspaceSummary, Failure> {
    all(state)
        .map_err(|e| {
            tracing::error!(error = %e, "the projects can't be read");
            Failure::new(
                "The projects on this computer can't be read.".to_string(),
                &[],
            )
        })?
        .into_iter()
        .find(|workspace| workspace.id == id)
        .ok_or_else(|| Failure::new("It is not on this computer any more.".to_string(), &[]))
}

/// The version of Beamtalk that the workspace runs, if it says so or this app
/// has reached it. What it says goes first: it is of this very run.
pub fn version_in(state: &AppState, workspace: &WorkspaceSummary) -> Option<String> {
    let reached = || locked(&state.versions).get(&workspace.id).cloned();
    workspace.version.clone().or_else(reached)
}

/// [`version_in`] by the workspace's id.
pub fn version_of(state: &AppState, id: &str) -> Option<String> {
    version_in(state, &find(state, id).ok()?)
}

/// The version of the installed Beamtalk.
pub fn installed_version(state: &AppState) -> Option<String> {
    with_cli(state, |cli| cli.version())
        .inspect_err(|e| tracing::warn!(error = %e, "the version of `beamtalk` is not known"))
        .ok()
}

/// Whether the installed Beamtalk has the command `beamtalk ide`.
pub fn has_ide_command(state: &AppState) -> bool {
    with_cli(state, |cli| Ok(cli.has_ide())).unwrap_or(false)
}

/// What to ask a person before the workspace stops: if that loses edits, or the
/// coding agent is in the middle of a turn.
#[tauri::command(async)]
pub fn stop_question(workspace_id: String, state: State<'_, AppState>) -> Option<StopQuestion> {
    let edits = beamtalk_workspace::workspace_dir(&workspace_id)
        .ok()
        .and_then(|dir| unsaved_edits_notice(&dir));
    let message = what_a_stop_loses(edits, agent_works_in(&state, &workspace_id))?;
    let title = format!("Stop {}?", discovery::workspace_name(&workspace_id));
    Some(StopQuestion { title, message })
}

/// Stop the workspace and close its window. The list has asked [`stop_question`].
#[tauri::command(async)]
pub fn stop(
    workspace_id: String,
    app: AppHandle,
    state: State<'_, AppState>,
) -> Result<(), Failure> {
    list_window::working(&app, Some(&workspace_id), || {
        end(&workspace_id, &app, &state)?;
        let open: Vec<String> = locked(&state.attach)
            .attached_ids()
            .into_iter()
            .map(str::to_string)
            .collect();
        remember(&state, |projects| {
            projects.stopped(&workspace_id, open.iter().map(String::as_str));
        });
        Ok(())
    })
}

/// Stop the workspace and open it again. In one, so that it doesn't end halfway
/// if the list is put away meanwhile.
#[tauri::command(async)]
pub fn restart(
    workspace_id: String,
    app: AppHandle,
    state: State<'_, AppState>,
) -> Result<AttachOutcome, Failure> {
    list_window::working(&app, Some(&workspace_id), || {
        end(&workspace_id, &app, &state)?;
        commands::open(&workspace_id, &app, &state)
    })
}

fn end(workspace_id: &str, app: &AppHandle, state: &AppState) -> Result<(), Failure> {
    tracing::info!(workspace_id, "stopping the workspace");
    emit_progress(app, workspace_id, "stopping");
    with_cli(state, |cli| cli.stop_workspace(workspace_id))
        .map_err(|e| Failure::new(format!("Did not stop: {}", reason(&e)), &[Help::Log]))?;
    locked(&state.versions).remove(workspace_id);
    stop_browser_ide(state, workspace_id);
    let _ = detach_internal(app, state, workspace_id);
    Ok(())
}

/// What to say before a workspace stops; `None` if nothing is lost.
fn what_a_stop_loses(edits: Option<String>, agent_works: bool) -> Option<String> {
    let agent =
        agent_works.then(|| "The agent is still working in it. Stopping ends that.".to_string());
    let parts: Vec<_> = edits.into_iter().chain(agent).collect();
    (!parts.is_empty()).then(|| parts.join("\n\n"))
}

/// Whether the coding agent is in the middle of a turn in an IDE that this app
/// started for the workspace: its window, or the page in the browser.
pub fn agent_works_in(state: &AppState, id: &str) -> bool {
    let window = locked(&state.attach).get(id).map(|front| front.port);
    let pages: Vec<u16> = locked(&state.browser_ides)
        .get(id)
        .map(|ides| ides.iter().map(|ide| ide.port).collect())
        .unwrap_or_default();
    window
        .into_iter()
        .chain(pages)
        .any(readiness::agent_working)
}

/// Open the workspace in the browser, with the IDE of the installed Beamtalk.
#[tauri::command(async)]
pub fn open_in_browser(
    workspace_id: String,
    app: AppHandle,
    state: State<'_, AppState>,
) -> Result<(), Failure> {
    list_window::working(&app, Some(&workspace_id), || {
        in_the_browser(&workspace_id, &app, &state)
    })
}

fn in_the_browser(workspace_id: &str, app: &AppHandle, state: &AppState) -> Result<(), Failure> {
    // Not left to `beamtalk ide`: on Windows what that starts ends with it.
    ensure_running(app, state, workspace_id)?;
    let failed = |why: &str| {
        let message = format!("Did not open in the browser: {why}");
        Failure::new(message, &[Help::Browser, Help::Restart, Help::Log])
    };
    if !ide::ready_for_browser(app, state, workspace_id).map_err(|why| failed(&why))? {
        return Ok(());
    }
    let starting = state.starting.begin();
    let ide = with_cli(state, |cli| cli.open_ide(workspace_id, &state.quitting))
        .map_err(|e| failed(&reason(&e)))?;
    keep(
        locked(&state.browser_ides)
            .entry(workspace_id.to_string())
            .or_default(),
        ide,
    );
    drop(starting);
    remember(state, |projects| projects.opened(workspace_id));
    Ok(())
}

/// Keep `ide` beside those that still run: if one does, the CLI has only opened
/// its page again.
fn keep(ides: &mut Vec<BrowserIde>, ide: BrowserIde) {
    ides.retain_mut(BrowserIde::is_running);
    ides.push(ide);
}

fn stop_browser_ide(state: &AppState, id: &str) {
    let ides = locked(&state.browser_ides).remove(id);
    for mut ide in ides.into_iter().flatten() {
        ide.stop(BROWSER_IDE_GRACE);
    }
}

/// End the IDEs in the browser with the app that started them.
pub fn stop_browser_ides(state: &AppState) {
    let ids: Vec<_> = locked(&state.browser_ides).keys().cloned().collect();
    for id in ids {
        stop_browser_ide(state, &id);
    }
}

/// Show the project's folder in the file manager.
#[tauri::command(async)]
pub fn show_folder(workspace_id: String, state: State<'_, AppState>) -> Result<(), Failure> {
    let folder = find(&state, &workspace_id)?.project_path;
    let folder = folder.unwrap_or_default();
    browser::open_folder(&Env::from_process(), &folder)
        .map_err(|e| Failure::new(format!("Can't show the folder: {e}."), &[]))
}

/// Open the workspace's newest log: that of the IDE's front, or of its start.
#[tauri::command(async)]
pub fn show_log(workspace_id: String) -> Result<(), Failure> {
    let failed = |why: String| Failure::new(format!("Can't show the log: {why}"), &[]);
    let dir =
        beamtalk_workspace::workspace_dir(&workspace_id).map_err(|e| failed(e.to_string()))?;
    let log = newest_log(&dir).ok_or_else(|| failed("there is none.".to_string()))?;
    browser::open_log(&Env::from_process(), &log).map_err(|e| failed(format!("{e}.")))
}

fn newest_log(dir: &Path) -> Option<PathBuf> {
    ["attach.log", "startup.log"]
        .map(|name| dir.join(name))
        .into_iter()
        .filter_map(|log| Some((log.metadata().ok()?.modified().ok()?, log)))
        .max()
        .map(|(_, log)| log)
}

/// Take a stopped project off the list. Nothing of it is deleted.
#[tauri::command(async)]
pub fn hide(workspace_id: String, state: State<'_, AppState>) {
    locked(&state.chosen).remove(&workspace_id);
    remember(&state, |projects| projects.hide(&workspace_id));
}

/// Change what the list remembers, and write it down.
pub fn remember(
    state: &AppState,
    change: impl FnOnce(&mut beamtalk_desktop_broker::projects::Projects),
) {
    let mut projects = locked(&state.projects);
    change(&mut projects);
    if let Some(file) = &state.projects_file
        && let Err(e) = projects.save(file)
    {
        tracing::warn!(error = %e, "could not write down what the list remembers");
    }
}

/// The project to open without a click in the list, until that has heard of it.
/// Apart from [`AppState`], which is ready later than another start of the app may
/// ask.
#[derive(Debug, Default)]
pub struct Wanted(Mutex<Want>);

#[derive(Debug, Default)]
enum Want {
    #[default]
    Nothing,
    /// The one opened last: the app was started, or its icon in the Dock clicked.
    TheLast,
    /// The workspace that `beamtalk ide --app` asked for.
    This(String),
}

impl Wanted {
    /// Told once, so that one that fails to open is not tried again.
    pub fn take(&self, last: impl FnOnce() -> Option<String>) -> Option<String> {
        match std::mem::take(&mut *locked(&self.0)) {
            Want::Nothing => None,
            Want::TheLast => last(),
            Want::This(id) => Some(id),
        }
    }

    pub fn want_the_last(&self) {
        *locked(&self.0) = Want::TheLast;
    }

    /// Note the workspace that `args` ask to open: `--workspace <id>`, which
    /// `beamtalk ide --app` starts the app with. Whether they do.
    pub fn by(&self, args: &[String]) -> bool {
        let mut args = args.iter().skip_while(|arg| *arg != "--workspace");
        let Some(id) = args.nth(1) else {
            return false;
        };
        tracing::info!(workspace_id = %id, "asked to open a workspace");
        *locked(&self.0) = Want::This(id.clone());
        true
    }
}

/// The menu's *Open a Folder…*: the list asks, so that it shows what comes of it.
pub fn ask_for_folder(app: &AppHandle) {
    list_window::show(app);
    let _ = app.emit("open-a-folder", ());
}

fn with_cli<T>(
    state: &AppState,
    run: impl FnOnce(Cli<'_>) -> Result<T, BrokerError>,
) -> Result<T, BrokerError> {
    let path = state.search_path();
    let program = cli_ops::resolve_cli_path(path)?;
    run(Cli {
        program: &program,
        path,
    })
}

/// Why something failed: in the CLI's own words where it has some.
fn reason(error: &BrokerError) -> String {
    match error {
        BrokerError::CliFailed(_, _, said) if !said.is_empty() => said.clone(),
        BrokerError::CliFailed(..) => "Beamtalk did not say why.".to_string(),
        BrokerError::CliNotFound => {
            "Beamtalk was not found on this computer. Install it, and try again.".to_string()
        }
        _ => "Beamtalk could not be run.".to_string(),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::launcher::Launcher;
    use std::time::Duration;

    fn workspace(id: &str, folder: &Path, alive: bool) -> WorkspaceSummary {
        WorkspaceSummary {
            id: id.to_string(),
            project_path: Some(folder.to_path_buf()),
            node_name: String::new(),
            alive,
            version: None,
            last_active: None,
            started: None,
            stopped_idle: false,
            no_application: None,
        }
    }

    #[test]
    fn a_workspace_started_again_elsewhere_has_the_version_it_says() {
        let state = AppState::new(Launcher::Named(PathBuf::new()));
        let mut shop = workspace("shop", Path::new("/shop"), true);
        locked(&state.versions).insert("shop".to_string(), "0.11.0".to_string());
        assert_eq!(version_in(&state, &shop).as_deref(), Some("0.11.0"));
        shop.version = Some("0.12.0".to_string());
        assert_eq!(version_in(&state, &shop).as_deref(), Some("0.12.0"));
    }

    #[test]
    fn the_app_is_asked_for_a_workspace_by_its_arguments() {
        let wanted = Wanted::default();
        let asked = |args: &[&str]| {
            let args: Vec<_> = args.iter().map(ToString::to_string).collect();
            wanted.want_the_last();
            let by_them = wanted.by(&args);
            (by_them, wanted.take(|| Some("last".to_string())).unwrap())
        };
        let last = (false, "last".to_string());
        assert_eq!(asked(&["beamtalk-desktop"]), last);
        assert_eq!(asked(&["beamtalk-desktop", "--workspace"]), last);
        let this = asked(&["beamtalk-desktop", "--workspace", "3440f4509825"]);
        assert_eq!(this, (true, "3440f4509825".to_string()));
    }

    #[test]
    fn what_is_wanted_is_opened_once() {
        let wanted = Wanted::default();
        let last = || Some("last".to_string());
        assert_eq!(wanted.take(last), None);
        wanted.want_the_last();
        assert_eq!(wanted.take(last), last());
        assert_eq!(wanted.take(last), None);
    }

    #[test]
    fn a_folder_without_a_project_is_said_to_be_none() {
        let folder = tempfile::TempDir::new().unwrap();
        let said = workspace_of(folder.path(), &[]).unwrap_err();
        assert!(said.contains("is no Beamtalk project"), "{said}");
    }

    #[test]
    fn a_folder_opens_the_workspace_it_has() {
        let folder = tempfile::TempDir::new().unwrap();
        let other = tempfile::TempDir::new().unwrap();
        std::fs::write(folder.path().join("beamtalk.toml"), "").unwrap();
        let own = beamtalk_workspace::generate_workspace_id(folder.path()).unwrap();
        let of = |known: &[WorkspaceSummary]| workspace_of(folder.path(), known).unwrap();

        assert_eq!(of(&[]), own);
        assert_eq!(of(&[workspace("other", other.path(), true)]), own);
        assert_eq!(of(&[workspace("staging", folder.path(), false)]), "staging");
        let both = |staging_runs| {
            [
                workspace(&own, folder.path(), false),
                workspace("staging", folder.path(), staging_runs),
            ]
        };
        assert_eq!(of(&both(false)), own);
        assert_eq!(of(&both(true)), "staging");
    }

    #[test]
    fn a_stop_asks_only_if_something_is_lost() {
        assert_eq!(what_a_stop_loses(None, false), None);
        let edits = || Some("1 unsaved edit".to_string());
        assert_eq!(what_a_stop_loses(edits(), false), edits());
        assert!(what_a_stop_loses(None, true).unwrap().contains("The agent"));
        let both = what_a_stop_loses(edits(), true).unwrap();
        assert!(both.starts_with("1 unsaved edit\n\nThe agent"), "{both}");
    }

    #[cfg(unix)]
    #[test]
    fn opening_the_browser_again_leaves_the_running_ide_alone() {
        use beamtalk_desktop_broker::cancel::Cancel;
        use std::os::unix::fs::PermissionsExt;
        let dir = tempfile::TempDir::new().unwrap();
        let program = dir.path().join("beamtalk");
        // Like `beamtalk ide`: the first runs the IDE, the next finds it.
        let script = "#!/bin/sh\ncd \"$(dirname \"$0\")\"\n\
                      echo http://localhost:4000/next\n\
                      mkdir ran 2>/dev/null && exec sleep 60\n";
        std::fs::write(&program, script).unwrap();
        std::fs::set_permissions(&program, std::fs::Permissions::from_mode(0o755)).unwrap();
        let path = std::env::var_os("PATH").unwrap();
        let cli = Cli {
            program: &program,
            path: &path,
        };
        let mut ides = Vec::new();
        keep(&mut ides, cli.open_ide("w", &Cancel::default()).unwrap());
        // The second must find that the first one ran.
        while !dir.path().join("ran").exists() {
            std::thread::yield_now();
        }
        keep(&mut ides, cli.open_ide("w", &Cancel::default()).unwrap());
        keep(&mut ides, cli.open_ide("w", &Cancel::default()).unwrap());
        assert!(ides[0].is_running(), "the first one was stopped");
        for ide in &mut ides {
            ide.stop(Duration::ZERO);
            assert!(!ide.is_running());
        }
    }

    #[test]
    fn the_newest_log_is_shown() {
        let dir = tempfile::TempDir::new().unwrap();
        assert_eq!(newest_log(dir.path()), None);
        let [attach, startup] = ["attach.log", "startup.log"].map(|name| dir.path().join(name));
        std::fs::write(&attach, "").unwrap();
        std::fs::write(&startup, "").unwrap();
        let earlier = std::time::SystemTime::now() - Duration::from_secs(60);
        for (old, new) in [(&attach, &startup), (&startup, &attach)] {
            let set = |log: &Path, time| {
                let file = std::fs::File::options().write(true).open(log).unwrap();
                file.set_modified(time).unwrap();
            };
            set(old, earlier);
            set(new, std::time::SystemTime::now());
            assert_eq!(newest_log(dir.path()).as_ref(), Some(new));
        }
    }

    #[test]
    fn a_hidden_project_is_written_down() {
        let dir = tempfile::TempDir::new().unwrap();
        let file = dir.path().join("projects.json");
        let state = AppState::new(Launcher::Named(PathBuf::new())).remembering(file.clone());
        remember(&state, |projects| projects.hide("w1"));
        let state = AppState::new(Launcher::Named(PathBuf::new())).remembering(file);
        let gone = workspace("w1", dir.path(), false);
        assert!(locked(&state.projects).is_hidden(&gone));
    }
}
