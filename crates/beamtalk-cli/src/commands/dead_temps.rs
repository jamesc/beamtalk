// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Removes the staging files a killed build leaves in `_build/`.
//!
//! Every build output is written to a sibling temporary file and renamed into
//! place, so a reader never sees part of one. A process killed between the two
//! steps cannot remove its temporary file. The file's name carries the pid of
//! its writer, so the next holder of the project build lock can tell a leftover
//! from a file still in use. A beam is moved into place by the CLI, not by the
//! compile worker that wrote it, so the CLI keeps that worker alive until then.
//!
//! On Windows OTP's rename has a temporary file of its own: it moves the old file
//! aside before it moves the new one in ([`otp_swap_writer`]). No build output is
//! replaced that way any more (BT-7325), but older versions left such files, and so
//! does a workspace that writes `beamtalk_classes.hrl` without the `beamtalk-exec` helper.
//!
//! A native build's staging directory carries no pid and needs none: only the
//! holder of the lock uses it, and the `erlc` that writes there ends with that
//! holder. Not covered is a workspace's
//! `beamtalk_classes.hrl.tmp.<n>`, which it writes without the build lock.
//!
//! **DDD Context:** Build System

use beamtalk_core::build_layout::BuildLayout;
use beamtalk_workspace::pid_liveness::is_process_alive;
use camino::{Utf8Path, Utf8PathBuf};
use tracing::debug;

use crate::beam_compiler::beam_temp_writer;
use crate::commands::native_beams::remove_leftover_staging;
use crate::commands::util::atomic_temp_writer;

/// Remove the staging files of dead processes from the build output of the
/// project at `project_root` and of its dependencies.
///
/// The caller holds the project build lock: only its holder writes these
/// directories, so a pid that is dead here cannot be a builder in another pid
/// namespace that shares the directory. Files of a living process are left
/// alone, since the compile worker of a killed `beamtalk` finishes its batch.
/// Links inside `_build/` are not followed: what they point at is not covered
/// by this lock. (A linked `_build/` is: the lock file lies in its target.)
/// `_build/type_cache/` is left out, since the language server writes it
/// without the lock.
///
/// Best effort: a leftover that cannot be removed does no harm to a build.
pub(crate) fn sweep(project_root: &Utf8Path) {
    let layout = BuildLayout::new(project_root);
    if is_real_dir(&layout.profile_dir()) {
        sweep_dir(&layout.profile_dir());
        sweep_dir(&layout.ebin_dir());
        // The stamp of the fixtures' ebin is kept beside it.
        if let Some(test_fixtures) = layout.test_fixtures_ebin_dir().parent()
            && is_real_dir(test_fixtures)
        {
            sweep_dir(test_fixtures);
            sweep_dir(&layout.test_fixtures_ebin_dir());
        }
        if is_real_dir(&layout.native_dir()) {
            sweep_dir(&layout.native_dir());
            sweep_dir(&layout.native_include_dir());
            remove_leftover_staging(&layout.native_dir());
        }
        // The records of a native ebin's modules are kept beside it.
        if let Some(native_test) = layout.native_test_ebin_dir().parent() {
            sweep_dir(native_test);
            if is_real_dir(native_test) {
                remove_leftover_staging(native_test);
            }
        }
    }
    let deps_dir = layout.deps_dir();
    sweep_dir(&deps_dir);
    for dep in real_dirs_in(&deps_dir) {
        sweep_dir(&dep);
        sweep_dir(&dep.join("ebin"));
    }
}

/// Remove the staging files of dead processes directly in `dir`.
///
/// Without a lock on `dir` this is safe beside other builds on the same machine,
/// since a writer lives as long as its file is in use. It is not safe beside a
/// build in another pid namespace, whose writers look dead from here.
pub(crate) fn sweep_dir(dir: &Utf8Path) {
    if !is_real_dir(dir) {
        return;
    }
    let Ok(entries) = dir.read_dir_utf8() else {
        return;
    };
    for entry in entries.flatten() {
        let name = entry.file_name();
        let Some(writer) = beam_temp_writer(name)
            .or_else(|| atomic_temp_writer(name))
            .or_else(|| otp_swap_writer(name))
        else {
            continue;
        };
        if is_process_alive(writer) || !entry.file_type().is_ok_and(|t| t.is_file()) {
            continue;
        }
        match std::fs::remove_file(entry.path()) {
            Ok(()) => debug!("removed '{}', left by dead process {writer}", entry.path()),
            Err(e) => debug!(error = %e, "could not remove '{}'", entry.path()),
        }
    }
}

/// The pid in `erl-<pid>-<n>.tmp`, both in hexadecimal: the name to which OTP's
/// `file:rename/2` moves an existing destination on Windows, until the new file
/// is in place. `None` for any other name. Pinned to
/// `tests/conformance/otp_swap_name_conformance.json`.
fn otp_swap_writer(name: &str) -> Option<u32> {
    let is_hex = |text: &str| {
        !text.is_empty() && text.bytes().all(|b| matches!(b, b'0'..=b'9' | b'a'..=b'f'))
    };
    let (pid, counter) = name
        .strip_prefix("erl-")?
        .strip_suffix(".tmp")?
        .split_once('-')?;
    if !is_hex(pid) || !is_hex(counter) {
        return None;
    }
    u32::from_str_radix(pid, 16).ok()
}

fn is_real_dir(dir: &Utf8Path) -> bool {
    std::fs::symlink_metadata(dir).is_ok_and(|m| m.is_dir())
}

fn real_dirs_in(dir: &Utf8Path) -> Vec<Utf8PathBuf> {
    if !is_real_dir(dir) {
        return Vec::new();
    }
    let Ok(entries) = dir.read_dir_utf8() else {
        return Vec::new();
    };
    entries
        .flatten()
        .filter(|e| e.file_type().is_ok_and(|t| t.is_dir()))
        .map(camino::Utf8DirEntry::into_path)
        .collect()
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::commands::dir_lock::{NO_BUILD_LOCK_ENV, lock_project_build};
    use beamtalk_cli::env::Env;
    use std::process::{Child, Command, Stdio};

    /// A process that runs until it is killed or its stdin closes.
    fn running_child() -> Child {
        // `Command` looks for `more.exe` when the name has no extension.
        let program = if cfg!(windows) { "more.com" } else { "cat" };
        Command::new(program)
            .stdin(Stdio::piped())
            .stdout(Stdio::null())
            .spawn()
            .expect("spawn a child that waits for input")
    }

    fn kill(mut child: Child) -> u32 {
        child.kill().unwrap();
        child.wait().unwrap();
        child.id()
    }

    fn project() -> (tempfile::TempDir, Utf8PathBuf) {
        let dir = tempfile::tempdir().unwrap();
        let root = Utf8PathBuf::from_path_buf(dir.path().to_path_buf()).unwrap();
        (dir, root)
    }

    fn write(path: &Utf8Path) {
        std::fs::create_dir_all(path.parent().unwrap()).unwrap();
        std::fs::write(path, b"x").unwrap();
    }

    /// One leftover of `pid` in every swept directory.
    fn leftovers(root: &Utf8Path, pid: u32) -> Vec<Utf8PathBuf> {
        let layout = BuildLayout::new(root);
        let files = vec![
            layout.ebin_dir().join(format!("bt@app@a.beam.tmp-{pid}")),
            layout
                .ebin_dir()
                .join(format!(".beamtalk-cache.{pid}.3.tmp")),
            layout.ebin_dir().join(format!("erl-{pid:x}-7.tmp")),
            layout
                .profile_dir()
                .join(format!(".beamtalk-stamp.{pid}.0.tmp")),
            layout
                .native_include_dir()
                .join(format!(".beamtalk-classes.{pid}.1.tmp")),
            layout
                .native_dir()
                .join(format!(".beamtalk-cache.{pid}.5.tmp")),
            layout
                .native_test_ebin_dir()
                .with_file_name(format!(".beamtalk-cache.{pid}.6.tmp")),
            layout
                .test_fixtures_ebin_dir()
                .join(format!("bt@fixture.beam.tmp-{pid}")),
            layout
                .test_fixtures_ebin_dir()
                .join(format!("erl-{pid:x}-1f.tmp")),
            layout
                .test_fixtures_ebin_dir()
                .with_file_name(format!(".beamtalk-stamp.{pid}.7.tmp")),
            layout
                .deps_dir()
                .join(format!(".beamtalk-dep-graph.{pid}.2.tmp")),
            layout
                .dep_checkout_dir("dep")
                .join(format!(".beamtalk-stamp.{pid}.4.tmp")),
            layout
                .dep_ebin_dir("dep")
                .join(format!("bt@dep@b.beam.tmp-{pid}")),
            layout
                .dep_ebin_dir("dep")
                .join(format!("erl-{pid:x}-0.tmp")),
        ];
        for file in &files {
            write(file);
        }
        files
    }

    fn existing(files: &[Utf8PathBuf]) -> Vec<&Utf8PathBuf> {
        files.iter().filter(|f| f.exists()).collect()
    }

    #[test]
    fn otp_swap_writer_matches_the_shared_conformance_fixture() {
        let path = std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
            .join("../../tests/conformance/otp_swap_name_conformance.json");
        let fixture: serde_json::Value =
            serde_json::from_str(&std::fs::read_to_string(path).unwrap()).unwrap();
        let swap = fixture["swap"].as_array().unwrap();
        let not_swap = fixture["not_swap"].as_array().unwrap();
        assert!(!swap.is_empty() && !not_swap.is_empty());
        for case in swap {
            let name = case["name"].as_str().unwrap();
            let pid = u32::try_from(case["pid"].as_u64().unwrap()).unwrap();
            assert_eq!(otp_swap_writer(name), Some(pid), "{name}");
        }
        for name in not_swap {
            let name = name.as_str().unwrap();
            assert_eq!(otp_swap_writer(name), None, "{name}");
        }
    }

    #[test]
    fn the_lock_holder_removes_what_a_dead_process_left() {
        let (_dir, root) = project();
        let files = leftovers(&root, kill(running_child()));
        let ebin = BuildLayout::new(&root).ebin_dir();
        let others = [
            "bt@app@a.beam",
            "bt@app@a.beam.tmp-",
            "bt@app@a.beam.tmp-12x",
            "notes.tmp",
            "erl-notes.tmp",
        ]
        .map(|name| ebin.join(name));
        for file in &others {
            write(file);
        }

        drop(lock_project_build(&Env::from_process(), &root).unwrap());

        assert_eq!(existing(&files), Vec::<&Utf8PathBuf>::new());
        assert_eq!(existing(&others).len(), others.len(), "removed other files");
    }

    /// The compile worker of a killed `beamtalk` outlives it, so it can die
    /// after the next build has taken the lock.
    #[test]
    fn a_writer_that_dies_while_the_lock_is_held_leaves_nothing() {
        let (_dir, root) = project();
        let worker = running_child();
        let files = leftovers(&root, worker.id());

        let lock = lock_project_build(&Env::from_process(), &root).unwrap();
        assert_eq!(existing(&files).len(), files.len());
        kill(worker);
        drop(lock);

        assert_eq!(existing(&files), Vec::<&Utf8PathBuf>::new());
    }

    /// Also when the build compiled nothing: the edit it was killed over may
    /// have been taken back.
    #[test]
    fn the_staging_of_a_killed_native_build_is_removed() {
        let (_dir, root) = project();
        let layout = BuildLayout::new(&root);
        let native_test = layout.native_test_ebin_dir();
        let staged = [layout.native_dir().as_path(), native_test.parent().unwrap()]
            .map(|dir| dir.join(".native-staging/half.beam"));
        for file in &staged {
            write(file);
        }

        drop(lock_project_build(&Env::from_process(), &root).unwrap());

        for file in &staged {
            assert!(!file.parent().unwrap().exists(), "{file}");
        }
    }

    #[test]
    fn files_of_a_living_process_stay() {
        let (_dir, root) = project();
        let worker = running_child();
        let files = leftovers(&root, worker.id());

        drop(lock_project_build(&Env::from_process(), &root).unwrap());

        assert_eq!(existing(&files).len(), files.len());
        kill(worker);
    }

    #[test]
    fn nothing_is_removed_without_the_lock() {
        let (_dir, root) = project();
        let files = leftovers(&root, kill(running_child()));
        let env = Env::from_pairs([(NO_BUILD_LOCK_ENV, "1")]);

        drop(lock_project_build(&env, &root).unwrap());

        assert_eq!(existing(&files).len(), files.len());
    }

    /// A nested hold releases nothing, so it does not sweep either.
    #[test]
    fn only_the_outermost_hold_sweeps() {
        let (_dir, root) = project();
        let env = Env::from_process();
        let files = leftovers(&root, kill(running_child()));

        let outer = lock_project_build(&env, &root).unwrap();
        drop(lock_project_build(&env, &root).unwrap());
        assert_eq!(existing(&files).len(), files.len());
        drop(outer);

        assert_eq!(existing(&files), Vec::<&Utf8PathBuf>::new());
    }

    #[cfg(unix)]
    #[test]
    fn a_linked_build_directory_is_swept() {
        let (_dir, root) = project();
        let (_other_dir, other) = project();
        std::os::unix::fs::symlink(&other, root.join("_build")).unwrap();
        let files = leftovers(&root, kill(running_child()));

        drop(lock_project_build(&Env::from_process(), &root).unwrap());

        assert_eq!(existing(&files), Vec::<&Utf8PathBuf>::new());
    }

    /// The project's lock does not cover what a linked dependency directory
    /// points at: another project's build may be writing there.
    #[cfg(unix)]
    #[test]
    fn a_linked_directory_is_not_swept() {
        let (_dir, root) = project();
        let (_other_dir, other) = project();
        let file = other.join(format!("ebin/a.beam.tmp-{}", kill(running_child())));
        write(&file);
        let layout = BuildLayout::new(&root);
        std::fs::create_dir_all(layout.dep_checkout_dir("copied")).unwrap();
        std::os::unix::fs::symlink(&other, layout.dep_checkout_dir("linked")).unwrap();
        std::os::unix::fs::symlink(other.join("ebin"), layout.dep_ebin_dir("copied")).unwrap();

        drop(
            crate::commands::dir_lock::lock_project_build_to_clean(&Env::from_process(), &root)
                .unwrap(),
        );

        assert!(file.exists());
    }
}
