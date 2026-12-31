// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! A workspace that runs already and is of another build than this command
//! (BT-7416).
//!
//! **DDD Context:** CLI
//!
//! This command may use such a workspace, but must not compile its project: the
//! files would replace the ones that the running workspace loads its code from.
//! All workspaces of a project load from the same files. So a command that
//! compiles a project to start or use a workspace claims the project first
//! ([`super::ProjectStart::claim_project`]). One that compiles it for itself, such
//! as `beamtalk test`, writes to a folder of its own
//! ([`compile_beside_other_builds`]).

use std::path::{Path, PathBuf};

use beamtalk_cli::env::{BeamtalkPaths, Env};
use beamtalk_core::build_layout::{BUILD_DIR_NAME, BuildLayout};
use beamtalk_process::errln;
use beamtalk_repl_protocol::handshake;
use miette::{Result, miette};

use super::lifecycle::{workspaces_of_project, workspaces_where};
use super::process::{has_unrecorded_node, node_to_use, settle_cut_off_start};
use super::storage::{NodeInfo, get_workspace_metadata, lock_workspace_announcing};
use super::{
    get_node_info, is_node_running, read_workspace_cookie, unresponsive_node_error,
    workspace_id_for_project,
};
use crate::commands::dir_lock::{DirLock, lock_file_announcing};
use crate::commands::repl::client::ReplClient;

/// A running workspace of another build.
#[derive(Debug)]
pub(crate) struct OtherBuild {
    pub(crate) workspace_id: String,
    pub(crate) node_info: NodeInfo,
    /// One line for the person: the two versions, and which one compiles the code.
    pub(crate) note: String,
}

impl OtherBuild {
    /// The two versions, for a command that doesn't use the workspace.
    pub(crate) fn versions(&self) -> &str {
        handshake::versions_of_note(&self.note)
    }
}

/// [`ProjectStart::claim_project`](super::ProjectStart::claim_project): the lock of
/// the project, and the running workspace of another build. `workspace_id` is of the
/// workspace to start or use.
pub(super) fn claim_project(
    env: &Env,
    paths: &BeamtalkPaths,
    project_root: &Path,
    workspace_id: &str,
) -> Result<(Option<DirLock>, Option<OtherBuild>)> {
    let lock = lock_project(env, paths, project_root)?;
    let other = other_build_once_started(env, paths, workspace_id)?;
    if other.is_none() {
        refuse_beside_other_builds(env, paths, project_root, Some(workspace_id))?;
    }
    Ok((lock, other))
}

/// Claim the project at `project_root` only to compile it, for a node that is no
/// workspace.
///
/// # Errors
/// As [`claim_project`], for each workspace of the project.
pub(crate) fn claim_project_to_compile(
    env: &Env,
    paths: &BeamtalkPaths,
    project_root: &Path,
) -> Result<Option<DirLock>> {
    let lock = lock_project(env, paths, project_root)?;
    refuse_beside_other_builds(env, paths, project_root, None)?;
    Ok(lock)
}

/// Without a manifest nothing is compiled, so nothing is replaced.
fn has_manifest(project_root: &Path) -> bool {
    project_root.join("beamtalk.toml").is_file()
}

/// The lock that a command holds from before it compiles the project until it has
/// started its workspace, and that every start of a workspace of the project takes.
/// It comes before the lock of a workspace. That one isn't held while compiling, as
/// a start needs it to record itself (BT-7373).
pub(super) fn lock_project(
    env: &Env,
    paths: &BeamtalkPaths,
    project_root: &Path,
) -> Result<Option<DirLock>> {
    if !has_manifest(project_root) {
        return Ok(None);
    }
    let path = project_lock_path(paths, project_root)?;
    lock_file_announcing(env, &path, "project", || {
        errln!("Waiting for another beamtalk process that starts a workspace of this project...");
    })
    .map(Some)
}

fn project_lock_path(paths: &BeamtalkPaths, project_root: &Path) -> Result<PathBuf> {
    let id = workspace_id_for_project(project_root, None)?;
    // No workspace's lock file: a name has no dot.
    Ok(paths
        .workspaces_base_dir()?
        .join(format!("{id}.project.lock")))
}

/// Fail if a workspace of the project other than `except` runs and is of another build.
fn refuse_beside_other_builds(
    env: &Env,
    paths: &BeamtalkPaths,
    project_root: &Path,
    except: Option<&str>,
) -> Result<()> {
    if !has_manifest(project_root) {
        return Ok(());
    }
    for id in workspaces_of_project(paths, project_root)? {
        if Some(id.as_str()) != except
            && let Some(other) = other_build_once_started(env, paths, &id)?
        {
            return Err(not_compiled(&other));
        }
    }
    Ok(())
}

/// [`running_other_build`] after a start or stop in progress, which holds the lock of
/// the workspace.
fn other_build_once_started(
    env: &Env,
    paths: &BeamtalkPaths,
    workspace_id: &str,
) -> Result<Option<OtherBuild>> {
    let _started = lock_workspace_announcing(env, paths, workspace_id, || {
        errln!("Waiting for another beamtalk process that starts or stops {workspace_id}...");
    })?;
    // A start that was killed doesn't hold the lock any more, and its node may still boot:
    // one that has no PID on record yet is ended, any other waited for.
    settle_cut_off_start(paths, workspace_id)?;
    node_to_use(paths, workspace_id)?;
    running_other_build(paths, workspace_id)
}

/// What a command that doesn't use the workspace has to do with the files of a project.
#[derive(Clone, Copy, PartialEq, Eq)]
pub(crate) enum OwnBuild {
    /// It compiles the project.
    Project,
    /// It compiles the project, or each one in the folder.
    Folder,
    /// It only reads what such commands wrote.
    Read,
}

/// Before a command that compiles the project in `dir` for itself: if a workspace of it
/// runs and is of another build, have this process write what it compiles to
/// `_build/separate/`, and say so. So the command works while a service goes on.
///
/// A workspace that doesn't say what it is counts as one of another build.
pub(crate) fn compile_beside_other_builds(
    env: &Env,
    paths: &BeamtalkPaths,
    dir: &Path,
    build: OwnBuild,
) {
    if build == OwnBuild::Read && !has_separate_build(dir) {
        return;
    }
    let Some(other) = other_build_in(env, paths, dir, build) else {
        return;
    };
    beamtalk_core::build_layout::use_separate_dir();
    if build != OwnBuild::Read {
        errln!(
            "{versions}\nThe workspace {id} loads its code from `{dir}`, so this command writes \
             to `{dir}/separate`.",
            versions = other
                .not_ended
                .or(other.versions)
                .unwrap_or_else(|| "It did not say which Beamtalk it runs.".to_owned()),
            id = other.workspace_id,
            dir = other.build_dir.display()
        );
    }
}

/// Why a workspace can't have the dependencies of the project in `dir` built: another one
/// of the project runs, is of another build and loads them from the same files. Or one
/// doesn't answer, which may be the workspace itself.
pub(crate) fn other_build_beside(env: &Env, paths: &BeamtalkPaths, dir: &Path) -> Option<String> {
    let other = other_build_in(env, paths, dir, OwnBuild::Project)?;
    let id = other.workspace_id;
    if let Some(why) = other.not_ended {
        return Some(format!("{why}\nNothing was built."));
    }
    let Some(versions) = other.versions else {
        return Some(format!(
            "The workspace {id} of this project did not say which Beamtalk it runs, so nothing \
             was built. Sync again."
        ));
    };
    Some(format!(
        "The workspace {id} of this project is of another build and loads its code from the same \
         files.\n{versions}\nStop it with `beamtalk workspace stop {id}`."
    ))
}

fn has_separate_build(project: &Path) -> bool {
    camino::Utf8Path::from_path(project)
        .is_some_and(|root| BuildLayout::new(root).separate().compiled_dir().is_dir())
}

/// A running workspace of another build beside a command.
#[derive(Debug, PartialEq)]
struct Beside {
    workspace_id: String,
    /// A sentence with the two versions. `None` if the workspace did not answer.
    versions: Option<String>,
    /// The error, if it has the node of a killed start that could not be ended.
    not_ended: Option<String>,
    /// From the folder of the command.
    build_dir: PathBuf,
}

fn other_build_in(env: &Env, paths: &BeamtalkPaths, dir: &Path, build: OwnBuild) -> Option<Beside> {
    // A first start in progress may have no workspace yet. A project whose workspace
    // was never started has no lock file, and a build doesn't make one.
    let _started = project_lock_path(paths, dir)
        .is_ok_and(|path| path.is_file())
        .then(|| lock_project(env, paths, dir));
    let dir = beamtalk_core::paths::canonicalize(dir).ok()?;
    let below = |project: &Path| {
        let project = beamtalk_core::paths::canonicalize(project).ok()?;
        let below = project.strip_prefix(&dir).ok()?.to_owned();
        (build == OwnBuild::Folder || below.as_os_str().is_empty()).then_some(below)
    };
    let workspaces = workspaces_where(paths, |project| below(project).is_some()).ok()?;
    workspaces.into_iter().find_map(|id| {
        // Most have never run, or not for long. The permit comes first: without a lock, a
        // node that boots makes it its PID file.
        if !has_unrecorded_node(paths, &id) && get_node_info(paths, &id).ok()?.is_none() {
            return None;
        }
        let (versions, not_ended) = match other_build_once_started(env, paths, &id) {
            Ok(other) => (Some(other?.versions().to_owned()), None),
            Err(e) => (None, has_unrecorded_node(paths, &id).then(|| e.to_string())),
        };
        let project = get_workspace_metadata(paths, &id).ok()?.project_path;
        Some(Beside {
            workspace_id: id,
            versions,
            not_ended,
            build_dir: below(&project)?.join(BUILD_DIR_NAME),
        })
    })
}

fn not_compiled(other: &OtherBuild) -> miette::Report {
    let (id, versions) = (&other.workspace_id, other.versions());
    miette!(
        "The project was not compiled: its workspace {id} is of another build and loads its code \
         from the same files.\n{versions}\n\
         Stop it with `beamtalk workspace stop {id}`, or use it as it is with \
         `beamtalk workspace attach {id}`."
    )
}

/// The workspace `workspace_id` if it runs and is of another build. `None` if it
/// doesn't run or is of this one.
///
/// The workspace itself is asked. One that refuses this command for its version
/// (up to 0.11, or of another protocol) is of another build too.
///
/// # Errors
/// It runs, but doesn't say what it is.
fn running_other_build(paths: &BeamtalkPaths, workspace_id: &str) -> Result<Option<OtherBuild>> {
    let Some(node_info) = get_node_info(paths, workspace_id)? else {
        return Ok(None);
    };
    if !is_node_running(paths, &node_info, Some(workspace_id)) {
        return match unresponsive_node_error(paths, workspace_id, &node_info) {
            Some(error) => Err(error),
            None => Ok(None),
        };
    }
    let cookie = read_workspace_cookie(paths, workspace_id)?;
    let connected = ReplClient::connect(
        &paths.workspaces_base_dir()?,
        node_info.connect_host(),
        node_info.port,
        &cookie,
    );
    let note = match connected {
        Ok(mut client) => {
            let note = client.other_build_note("this command");
            client.close_session();
            note
        }
        Err(e) => match handshake::version_mismatch(&e.to_string()) {
            Some(versions) => Some(versions.to_string()),
            None => {
                return Err(miette!(
                    "The workspace {workspace_id} of this project runs, but did not say which \
                     Beamtalk it is: {e}"
                ));
            }
        },
    };
    Ok(note.map(|note| OtherBuild {
        workspace_id: workspace_id.to_string(),
        node_info,
        note,
    }))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::commands::test_support::{
        TestHome, WorkspaceFixture, closed_port, spawn_auth_error_server, spawn_auth_ok_server,
        spawn_auth_ok_server_of,
    };
    use crate::commands::workspace::storage::{
        acquire_workspace_lock, get_workspace_metadata, save_workspace_metadata,
    };
    use beamtalk_repl_protocol::test_versions::{OTHER_BUILD, other_build_versions};

    /// Instead of an answer to `close`.
    fn hang_up(_: serde_json::Value, ws: &mut tungstenite::WebSocket<std::net::TcpStream>) {
        let _ = ws.close(None);
    }

    fn asked(port: u16) -> Result<Option<OtherBuild>> {
        let home = TestHome::new();
        let workspace =
            WorkspaceFixture::new(home.paths(), "other-build", port, std::process::id());
        running_other_build(home.paths(), &workspace.id)
    }

    #[test]
    fn a_running_workspace_of_another_build_is_found() {
        let port = spawn_auth_ok_server_of(Some(other_build_versions()), hang_up);
        let other = asked(port).unwrap().expect("it is of another build");
        assert_eq!(other.node_info.port, port);
        assert!(other.note.contains(OTHER_BUILD), "{}", other.note);
    }

    /// As the workspaces up to 0.11 do.
    #[test]
    fn a_workspace_that_refuses_the_version_is_of_another_build() {
        let port = spawn_auth_error_server(
            "Version mismatch: client is beamtalk 2 protocol 2.0, this workspace node is \
             beamtalk 1 protocol 2.0. Stop this node with `beamtalk workspace stop x`, then",
        );
        let other = asked(port).unwrap().expect("it is of another build");
        assert!(other.note.contains("beamtalk 1 protocol"), "{}", other.note);
        assert!(!other.note.contains("workspace stop"), "{}", other.note);
    }

    #[test]
    fn a_workspace_of_this_build_or_none_is_not() {
        assert!(asked(spawn_auth_ok_server(hang_up)).unwrap().is_none());
        assert!(asked(closed_port()).unwrap().is_none());
    }

    #[test]
    fn a_workspace_that_does_not_say_is_an_error() {
        let error = asked(spawn_auth_error_server("Invalid cookie")).unwrap_err();
        assert!(error.to_string().contains("did not say"), "{error}");
    }

    /// Two workspaces of one project, `target` and `other`, on the given ports.
    struct Two {
        home: TestHome,
        project: tempfile::TempDir,
        target: WorkspaceFixture,
        other: WorkspaceFixture,
    }

    impl Two {
        fn new(target: u16, other: u16) -> Self {
            let home = TestHome::new();
            let project = tempfile::tempdir().unwrap();
            std::fs::write(project.path().join("beamtalk.toml"), "").unwrap();
            let workspace = |name, port| {
                let of = WorkspaceFixture::new(home.paths(), name, port, std::process::id());
                let mut metadata = get_workspace_metadata(home.paths(), &of.id).unwrap();
                metadata.project_path = project.path().to_path_buf();
                save_workspace_metadata(home.paths(), &metadata).unwrap();
                of
            };
            Self {
                target: workspace("target", target),
                other: workspace("other", other),
                project,
                home,
            }
        }

        fn claim(&self) -> Result<Option<OtherBuild>> {
            claim_project(
                &Env::from_process(),
                self.home.paths(),
                self.project.path(),
                &self.target.id,
            )
            .map(|(_, other)| other)
        }
    }

    /// All workspaces of a project load their code from the same files.
    #[test]
    fn a_project_is_not_compiled_beside_another_workspace_of_another_build() {
        let other = spawn_auth_ok_server_of(Some(other_build_versions()), hang_up);
        let two = Two::new(closed_port(), other);
        let error = two.claim().unwrap_err().to_string();
        assert!(error.contains("was not compiled"), "{error}");
        assert!(error.contains(&two.other.id), "{error}");
        assert!(error.contains(OTHER_BUILD), "{error}");
        let error =
            claim_project_to_compile(&Env::from_process(), two.home.paths(), two.project.path())
                .unwrap_err();
        assert!(error.to_string().contains(&two.other.id), "{error}");
        assert!(!error.to_string().contains("Your code"), "{error}");

        // Nothing is compiled without a manifest.
        std::fs::remove_file(two.project.path().join("beamtalk.toml")).unwrap();
        assert!(two.claim().unwrap().is_none());
    }

    #[test]
    fn a_workspace_of_another_build_is_used_and_not_compiled_for() {
        let target = spawn_auth_ok_server_of(Some(other_build_versions()), hang_up);
        let claim = Two::new(target, closed_port()).claim().unwrap();
        assert!(claim.is_some());
    }

    #[test]
    fn a_project_is_free_beside_workspaces_of_this_build() {
        let own = spawn_auth_ok_server(hang_up);
        let claim = Two::new(closed_port(), own).claim().unwrap();
        assert!(claim.is_none(), "{claim:?}");
    }

    /// A start in progress holds the lock of its workspace, and what it starts counts.
    #[test]
    fn a_claim_waits_for_a_start_in_progress() {
        let env = Env::from_process();
        for of_target in [true, false] {
            let two = Two::new(closed_port(), closed_port());
            let id = if of_target {
                &two.target.id
            } else {
                &two.other.id
            };
            let starting = acquire_workspace_lock(&env, two.home.paths(), id).unwrap();
            std::thread::scope(|threads| {
                let claimed = threads.spawn(|| two.claim());
                std::thread::sleep(std::time::Duration::from_millis(200)); // sleep: it must wait
                assert!(!claimed.is_finished());
                let port = spawn_auth_ok_server_of(Some(other_build_versions()), hang_up);
                let mut info = get_node_info(two.home.paths(), id).unwrap().unwrap();
                info.port = port;
                let dir = two.home.paths().workspace_dir(id).unwrap();
                let nonce = crate::commands::test_support::FAKE_NODE_NONCE;
                std::fs::write(dir.join("port"), format!("{port}\n{nonce}\n")).unwrap();
                crate::commands::workspace::storage::save_node_info(two.home.paths(), id, &info)
                    .unwrap();
                drop(starting);
                let claim = claimed.join().unwrap();
                assert!(!matches!(claim, Ok(None)), "{claim:?}");
            });
        }
    }

    /// `workspace create <name> --background` starts one without compiling.
    #[test]
    fn a_start_under_another_name_waits_for_a_claim() {
        let env = Env::from_process();
        let two = Two::new(closed_port(), closed_port());
        let project = two.project.path();
        let claim = claim_project_to_compile(&env, two.home.paths(), project).unwrap();
        std::thread::scope(|threads| {
            let started = threads.spawn(|| lock_project(&env, two.home.paths(), project).map(drop));
            std::thread::sleep(std::time::Duration::from_millis(200)); // sleep: it must wait
            assert!(!started.is_finished());
            drop(claim);
            started.join().unwrap().unwrap();
        });
    }

    #[test]
    fn a_command_that_compiles_for_itself_sees_other_builds_in_the_folder() {
        let env = Env::from_process();
        let other = spawn_auth_ok_server_of(Some(other_build_versions()), hang_up);
        let two = Two::new(closed_port(), other);
        let project = two.project.path();
        let sees = |dir: &Path, build| other_build_in(&env, two.home.paths(), dir, build);
        let folder = project.parent().unwrap();
        let name = beamtalk_core::paths::canonicalize(project).unwrap();
        let name = Path::new(name.file_name().unwrap());
        for (dir, build, build_dir) in [
            (project, OwnBuild::Project, PathBuf::from("_build")),
            (folder, OwnBuild::Folder, name.join("_build")),
        ] {
            let other = sees(dir, build).unwrap();
            assert_eq!(other.workspace_id, two.other.id);
            assert_eq!(other.build_dir, build_dir);
            let versions = other.versions.unwrap();
            assert!(versions.contains(OTHER_BUILD), "{versions}");
        }
        assert_eq!(sees(folder, OwnBuild::Project), None, "it isn't compiled");
        let elsewhere = tempfile::tempdir().unwrap();
        assert_eq!(sees(elsewhere.path(), OwnBuild::Folder), None);

        let of = |two: &Two| {
            other_build_in(
                &env,
                two.home.paths(),
                two.project.path(),
                OwnBuild::Project,
            )
        };
        let same = Two::new(closed_port(), spawn_auth_ok_server(hang_up));
        assert_eq!(of(&same), None);
        let silent = Two::new(closed_port(), spawn_auth_error_server("Invalid cookie"));
        assert_eq!(of(&silent).unwrap().versions, None);
        // It may be the one that asks, so it isn't to be stopped.
        for (two, sync_again) in [(&silent, true), (&two, false)] {
            let why = other_build_beside(&env, two.home.paths(), two.project.path()).unwrap();
            assert_eq!(why.contains("Sync again"), sync_again, "{why}");
            assert_eq!(why.contains("workspace stop"), !sync_again, "{why}");
        }
    }

    #[test]
    fn a_node_that_can_not_be_ended_is_named_as_the_reason() {
        let two = Two::new(closed_port(), closed_port());
        let other = two.home.paths().workspace_dir(&two.other.id).unwrap();
        // It can't be taken back, as it is no file.
        std::fs::create_dir(other.join("node-stuck.permit")).unwrap();
        let env = Env::from_process();
        let why = other_build_beside(&env, two.home.paths(), two.project.path()).unwrap();
        assert!(why.contains("could not be ended"), "{why}");
        assert!(!why.contains("Sync again"), "{why}");
    }
}
