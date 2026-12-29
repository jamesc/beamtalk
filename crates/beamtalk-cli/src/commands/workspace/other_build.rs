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
//! ([`super::ProjectStart::claim_project`]).

use std::path::Path;

use beamtalk_cli::env::{BeamtalkPaths, Env};
use beamtalk_process::errln;
use beamtalk_repl_protocol::handshake;
use miette::{Result, miette};

use super::lifecycle::workspaces_of_project;
use super::storage::{NodeInfo, lock_workspace_announcing};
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
    let id = workspace_id_for_project(project_root, None)?;
    // No workspace's lock file: a name has no dot.
    let path = paths
        .workspaces_base_dir()?
        .join(format!("{id}.project.lock"));
    lock_file_announcing(env, &path, "project", || {
        errln!("Waiting for another beamtalk process that starts a workspace of this project...");
    })
    .map(Some)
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
    running_other_build(paths, workspace_id)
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
}
