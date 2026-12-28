// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-5075: concurrent `beamtalk` processes on one project are serialised by
//! the project build lock (`_build/.build.lock`). Each test runs real
//! subprocesses against a fixture project with a git dependency; before the
//! lock, concurrent cold builds failed with "Failed to remove existing
//! checkout" / "Failed to clone git dependency", and concurrent `deps add`
//! calls lost a manifest or `beamtalk.lock` entry.

use crate::cli_common;
use crate::cli_common::git;
use std::io::{BufRead, BufReader};
use std::path::Path;
use std::process::{Command as StdCommand, Output, Stdio};
use std::sync::mpsc;
use std::time::{Duration, Instant};

const WAITING: &str = "waiting for another beamtalk process in";
const HEADER: &str = "// Copyright 2026 James Casey\n// SPDX-License-Identifier: Apache-2.0\n\n";

/// A git repo holding a one-class Beamtalk package `name`.
fn make_dep_repo(parent: &Path, name: &str) -> String {
    let repo = parent.join(name);
    std::fs::create_dir_all(repo.join("src")).unwrap();
    std::fs::write(
        repo.join("beamtalk.toml"),
        format!("[package]\nname = \"{name}\"\nversion = \"0.1.0\"\n"),
    )
    .unwrap();
    std::fs::write(
        repo.join(format!("src/dep_{name}.bt")),
        format!("{HEADER}Object subclass: Dep{}\n  hello => 1\n", {
            let mut c = name.chars();
            c.next()
                .map(|f| f.to_uppercase().chain(c).collect::<String>())
                .unwrap()
        }),
    )
    .unwrap();
    git(&repo, &["init", "-q", "-b", "main"]);
    git(&repo, &["add", "-A"]);
    git(&repo, &["commit", "-q", "-m", "one"]);
    cli_common::file_url(&repo)
}

fn write_project(project: &Path, deps: &str) {
    std::fs::create_dir_all(project.join("src")).unwrap();
    std::fs::write(
        project.join("beamtalk.toml"),
        format!("[package]\nname = \"proj\"\nversion = \"0.1.0\"\n\n[dependencies]\n{deps}\n"),
    )
    .unwrap();
    for i in 1..=4 {
        std::fs::write(
            project.join(format!("src/c{i}.bt")),
            format!("{HEADER}Object subclass: C{i}\n  run => {i}\n"),
        )
        .unwrap();
    }
}

/// Run `beamtalk <args>` in `project` on its own thread; join for the output.
fn spawn_beamtalk(project: &Path, args: &[&str]) -> std::thread::JoinHandle<Output> {
    let mut cmd = cli_common::beamtalk();
    cmd.current_dir(project).args(args);
    std::thread::spawn(move || cmd.output().expect("run beamtalk"))
}

fn assert_ok(label: &str, out: &Output) {
    assert!(
        out.status.success(),
        "{label} failed:\nstdout: {}\nstderr: {}",
        String::from_utf8_lossy(&out.stdout),
        String::from_utf8_lossy(&out.stderr)
    );
}

#[test]
fn concurrent_cold_builds_both_succeed_and_agree() {
    let tmp = tempfile::tempdir().unwrap();
    let url = make_dep_repo(tmp.path(), "gdep");
    let project = tmp.path().join("proj");
    write_project(
        &project,
        &format!("gdep = {{ git = \"{url}\", branch = \"main\" }}"),
    );

    let runs: Vec<_> = (0..3)
        .map(|_| spawn_beamtalk(&project, &["build"]))
        .collect();
    for (i, run) in runs.into_iter().enumerate() {
        assert_ok(&format!("concurrent build {i}"), &run.join().unwrap());
    }

    // One more serial build: nothing left behind may break the next build, and
    // it must find everything up to date (consistent outputs and sidecars).
    let out = cli_common::beamtalk()
        .current_dir(&project)
        .arg("build")
        .output()
        .unwrap();
    assert_ok("follow-up build", &out);
    let report = format!(
        "{}{}",
        String::from_utf8_lossy(&out.stdout),
        String::from_utf8_lossy(&out.stderr)
    );
    assert!(
        report.contains("unchanged"),
        "expected a no-op rebuild: {report}"
    );
    for i in 1..=4 {
        assert!(
            project
                .join(format!("_build/dev/ebin/bt@proj@c{i}.beam"))
                .is_file()
        );
    }
    assert!(
        std::fs::read_to_string(project.join("beamtalk.lock"))
            .unwrap()
            .contains("name = \"gdep\"")
    );
}

#[test]
fn concurrent_deps_add_keeps_both_manifest_and_lock_entries() {
    let tmp = tempfile::tempdir().unwrap();
    let url_a = make_dep_repo(tmp.path(), "depa");
    let url_b = make_dep_repo(tmp.path(), "depb");
    let project = tmp.path().join("proj");
    write_project(&project, "");

    let a = spawn_beamtalk(
        &project,
        &["deps", "add", "depa", "--git", &url_a, "--branch", "main"],
    );
    let b = spawn_beamtalk(
        &project,
        &["deps", "add", "depb", "--git", &url_b, "--branch", "main"],
    );
    assert_ok("deps add depa", &a.join().unwrap());
    assert_ok("deps add depb", &b.join().unwrap());

    let manifest = std::fs::read_to_string(project.join("beamtalk.toml")).unwrap();
    let lock = std::fs::read_to_string(project.join("beamtalk.lock")).unwrap();
    for name in ["depa", "depb"] {
        assert!(
            manifest.contains(&format!("{name} =")),
            "manifest lost {name}:\n{manifest}"
        );
        assert!(
            lock.contains(&format!("name = \"{name}\"")),
            "lock lost {name}:\n{lock}"
        );
    }
}

/// A lock file left by a killed build is not a lock: the OS releases the lock
/// with the process, so the next build must not wait or need cleanup.
#[test]
fn stale_lock_file_from_a_dead_process_does_not_block_a_build() {
    let tmp = tempfile::tempdir().unwrap();
    let project = tmp.path().join("proj");
    write_project(&project, "");
    std::fs::create_dir_all(project.join("_build")).unwrap();
    std::fs::write(
        project.join("_build/.build.lock"),
        b"left by a crashed build",
    )
    .unwrap();

    let out = cli_common::beamtalk()
        .current_dir(&project)
        .arg("build")
        .output()
        .unwrap();
    assert_ok("build with stale lock file", &out);
    assert!(
        !String::from_utf8_lossy(&out.stderr).contains("waiting for another beamtalk process"),
        "must not wait on a dead holder"
    );
}

/// BT-7167, BT-7172: on Windows, OTP's rename over an old `.beam` moves it to
/// `erl-<pid>-<n>.tmp` first and deletes it last. A build killed in between left that
/// file in the output for good. Builds no longer use that rename (BT-7325), but older
/// versions did. Here a real one goes over a read-only `.beam`: OTP can move that but
/// not delete it, which leaves the same file at the same place, without a kill to time.
#[cfg(windows)]
#[test]
fn the_old_beam_that_a_rename_moved_aside_is_removed_by_the_next_build() {
    let tmp = tempfile::tempdir().unwrap();
    let project = tmp.path().join("proj");
    write_project(&project, "");
    let ebin = project.join("_build/dev/ebin");
    let build = || {
        let out = cli_common::beamtalk()
            .current_dir(&project)
            .arg("build")
            .output()
            .unwrap();
        assert_ok("build", &out);
    };
    let names = || -> std::collections::BTreeSet<String> {
        std::fs::read_dir(&ebin)
            .unwrap()
            .map(|entry| entry.unwrap().file_name().into_string().unwrap())
            .collect()
    };
    build();
    let clean = names();

    let beam = ebin.join("bt@proj@c1.beam");
    std::fs::copy(&beam, ebin.join("new")).unwrap();
    make_read_only(&beam);
    let renamed = beamtalk_process::erl::ErlCommand::eval_probe(
        &beamtalk_cli::env::Env::from_process(),
        "ok = file:rename(\"new\", \"bt@proj@c1.beam\"), halt().",
    )
    .into_command()
    .current_dir(&ebin)
    .status()
    .unwrap();
    assert!(renamed.success());
    let left: Vec<_> = names().difference(&clean).cloned().collect();
    assert!(
        matches!(&left[..], [name] if name.starts_with("erl-")),
        "{left:?}"
    );

    build();
    assert_eq!(names(), clean);
}

/// BT-7325: a build replaces a read-only `.beam`, which Windows itself refuses, and
/// leaves nothing beside it.
#[test]
fn a_build_replaces_a_read_only_beam() {
    let tmp = tempfile::tempdir().unwrap();
    let project = tmp.path().join("proj");
    write_project(&project, "");
    let beam = project.join("_build/dev/ebin/bt@proj@c1.beam");
    let files = || std::fs::read_dir(beam.parent().unwrap()).unwrap().count();
    let build = || {
        let out = cli_common::beamtalk()
            .current_dir(&project)
            .arg("build")
            .output()
            .unwrap();
        assert_ok("build", &out);
    };
    build();
    let (old, count) = (std::fs::read(&beam).unwrap(), files());
    make_read_only(&beam);
    std::fs::write(
        project.join("src/c1.bt"),
        format!("{HEADER}Object subclass: C1\n  run => 11\n"),
    )
    .unwrap();
    build();
    assert_ne!(std::fs::read(&beam).unwrap(), old);
    assert_eq!(files(), count);
}

fn make_read_only(file: &Path) {
    let mut permissions = std::fs::metadata(file).unwrap().permissions();
    permissions.set_readonly(true);
    std::fs::set_permissions(file, permissions).unwrap();
}

/// While one process holds the lock, a build announces the wait and finishes
/// once the holder lets go.
#[test]
fn build_waits_with_message_while_lock_is_held_then_proceeds() {
    use fs2::FileExt;
    let tmp = tempfile::tempdir().unwrap();
    let project = tmp.path().join("proj");
    write_project(&project, "");
    std::fs::create_dir_all(project.join("_build")).unwrap();
    let held = std::fs::OpenOptions::new()
        .create(true)
        .write(true)
        .truncate(false)
        .open(project.join("_build/.build.lock"))
        .unwrap();
    held.lock_exclusive().unwrap();

    let configured = cli_common::beamtalk();
    let mut std_cmd = StdCommand::new(configured.get_program());
    for (key, val) in configured.get_envs() {
        match val {
            Some(val) => std_cmd.env(key, val),
            None => std_cmd.env_remove(key),
        };
    }
    let mut child = std_cmd
        .current_dir(&project)
        .arg("build")
        .stdout(Stdio::null())
        .stderr(Stdio::piped())
        .spawn()
        .expect("spawn beamtalk build");
    let stderr = child.stderr.take().expect("piped stderr");
    let (tx, rx) = mpsc::channel::<String>();
    let reader = std::thread::spawn(move || {
        for line in BufReader::new(stderr).lines().map_while(Result::ok) {
            if tx.send(line).is_err() {
                break;
            }
        }
    });

    // Release the lock only once the build reports it is waiting: the build
    // probes OTP before taking the lock, which can be arbitrarily slow on a
    // loaded runner, so no fixed delay is safe.
    let mut stderr_lines = Vec::new();
    let deadline = Instant::now() + Duration::from_mins(1);
    loop {
        let remaining = deadline.saturating_duration_since(Instant::now());
        if let Ok(line) = rx.recv_timeout(remaining) {
            let seen = line.contains(WAITING);
            stderr_lines.push(line);
            if seen {
                break;
            }
        } else {
            let _ = child.kill();
            panic!("build never reported waiting for the lock; stderr so far: {stderr_lines:?}");
        }
    }
    assert!(
        child.try_wait().unwrap().is_none(),
        "build must wait for the held lock"
    );
    assert!(
        !project
            .join("_build/dev/ebin")
            .join("bt@proj@c1.beam")
            .exists(),
        "nothing may be built while the lock is held"
    );
    held.unlock().unwrap();

    let status = child.wait().unwrap();
    reader.join().unwrap();
    stderr_lines.extend(rx.try_iter());
    let stderr = stderr_lines.join("\n");
    assert!(status.success(), "build after lock freed failed:\n{stderr}");
    assert_eq!(
        stderr.matches(WAITING).count(),
        1,
        "expected the waiting message exactly once, got: {stderr}"
    );
}

/// BT-5813: `check` writes `_build/` too (it `erlc`-compiles the package's own
/// `native/*.erl` into `_build/dev/native/ebin`), so it must hold the project
/// build lock while it does. Before the fix it held the lock only for
/// dependency resolution, and a `check` beside a `test`'s build raced it on
/// erlc's `<mod>.bea#` → `<mod>.beam` rename ("failed to rename … no such file").
///
/// Deterministic: the native module's parse transform runs `cat` on a FIFO, so
/// erlc stays mid-compile from the moment `cat` opens the FIFO (our blocking
/// open for writing returns then) until we close our end. The lock is probed
/// in between, while the compile is provably still running.
#[cfg(unix)]
#[test]
fn check_holds_the_project_lock_while_compiling_native_sources() {
    let tmp = tempfile::tempdir().unwrap();
    let project = tmp.path().join("proj");
    write_project(&project, "");
    assert_check_holds_lock_while_compiling_native(tmp.path(), &project);
}

/// BT-5815: outside a package (no `beamtalk.toml`) `check` still
/// `erlc`-compiles `native/*.erl` into `_build/dev/native/ebin`, so it must
/// hold the project build lock there too. Before the fix the lock was taken
/// only for package builds, and this probe found it free mid-compile.
#[cfg(unix)]
#[test]
fn manifestless_check_holds_the_project_lock_while_compiling_native_sources() {
    let tmp = tempfile::tempdir().unwrap();
    let project = tmp.path().join("proj");
    std::fs::create_dir_all(project.join("src")).unwrap();
    std::fs::write(
        project.join("src/c1.bt"),
        format!("{HEADER}Object subclass: C1\n  run => 1\n"),
    )
    .unwrap();
    assert_check_holds_lock_while_compiling_native(tmp.path(), &project);
}

/// Run `beamtalk check` in `project` with a `native/` module whose parse
/// transform blocks on a FIFO, and assert the project build lock is held
/// while that compile is provably running. `scratch` holds the transform and
/// the FIFO.
#[cfg(unix)]
fn assert_check_holds_lock_while_compiling_native(scratch: &Path, project: &Path) {
    use fs2::FileExt;
    let project = project.to_path_buf();

    // The parse transform, compiled where erlc's `-pa` (via ERL_FLAGS) finds it.
    let transform_dir = scratch.join("transform");
    std::fs::create_dir_all(&transform_dir).unwrap();
    let fifo = scratch.join("gate");
    std::fs::write(
        transform_dir.join("bt5813_gate.erl"),
        "-module(bt5813_gate).\n-export([parse_transform/2]).\n\
         parse_transform(Forms, _Options) ->\n    \
         _ = os:cmd(\"cat '\" ++ os:getenv(\"BT5813_GATE\") ++ \"'\"),\n    Forms.\n",
    )
    .unwrap();
    let erlc = StdCommand::new("erlc")
        .current_dir(&transform_dir)
        .arg("bt5813_gate.erl")
        .status()
        .expect("run erlc");
    assert!(erlc.success(), "compiling the parse transform failed");
    let made = StdCommand::new("mkfifo")
        .arg(&fifo)
        .status()
        .expect("run mkfifo");
    assert!(made.success(), "mkfifo failed");

    std::fs::create_dir_all(project.join("native")).unwrap();
    std::fs::write(
        project.join("native/gated_native.erl"),
        "-module(gated_native).\n-compile({parse_transform, bt5813_gate}).\n\
         -export([answer/0]).\nanswer() -> 42.\n",
    )
    .unwrap();

    let mut cmd = cli_common::beamtalk_std();
    cmd.current_dir(&project)
        .arg("check")
        .env("BT5813_GATE", &fifo)
        .env("ERL_FLAGS", format!("-pa {}", transform_dir.display()));
    let check = std::thread::spawn(move || cli_common::output_within(cmd, Duration::from_mins(3)));

    // Returns once the parse transform's `cat` has opened the FIFO.
    let (tx, rx) = mpsc::channel();
    let fifo_writer = fifo.clone();
    std::thread::spawn(move || {
        let _ = tx.send(std::fs::OpenOptions::new().write(true).open(&fifo_writer));
    });
    let writer = rx
        .recv_timeout(Duration::from_mins(2))
        .expect("check never compiled native/gated_native.erl")
        .expect("open the FIFO for writing");

    let lock = std::fs::OpenOptions::new()
        .create(true)
        .write(true)
        .truncate(false)
        .open(project.join("_build/.build.lock"))
        .unwrap();
    let free = lock.try_lock_exclusive().is_ok();
    if free {
        lock.unlock().unwrap();
    }

    // Closing our end gives `cat` end of file, and the compile goes on.
    drop(writer);
    let out = check
        .join()
        .unwrap()
        .unwrap_or_else(|e| panic!("check: {e}"));
    assert!(
        !free,
        "the project build lock was free while `check` compiled native sources\nstderr: {}",
        String::from_utf8_lossy(&out.stderr)
    );
    assert_ok("check", &out);
    assert!(
        project
            .join("_build/dev/native/ebin/gated_native.beam")
            .is_file(),
        "check compiled the native module"
    );
}
