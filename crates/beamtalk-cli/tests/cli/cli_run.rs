// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Subprocess tests for `beamtalk run`.
//!
//! Covers the script-mode entry-point invocation. Connected mode
//! (`run ... --connect`) and service mode (`run .`) both need a live BEAM
//! workspace, so each is covered by an `#[ignore]`d end-to-end test below
//! that boots a real one.

use crate::cli_common;
use crate::cli_common::WorkspaceStopGuard;

use predicates::prelude::*;
use predicates::str::contains;

#[test]
fn run_script_mode_invokes_class_method() {
    let project = cli_common::fixture_project();
    // Add a class with a class method that returns a value `run` can invoke.
    std::fs::write(
        project.path().join("src/Smoke.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         Object subclass: Smoke\n\
         \n\
         \x20\x20class run => 21 + 21\n",
    )
    .unwrap();

    cli_common::beamtalk_run()
        .current_dir(project.path())
        .args(["Smoke", "run"])
        .assert()
        .success()
        // Status/progress lines go to stderr, keeping stdout clean for
        // the program's own output (the entry's return value is discarded here).
        .stdout(contains("Running Smoke>>run").not())
        .stdout(contains("Building...").not())
        .stderr(contains("Running Smoke>>run"))
        .stderr(contains("Building..."));
}

/// BT-3634: in run mode the program owns the node, so `Program exit: 3` (from
/// the entry's own call chain and from an actor) stops it gracefully with
/// status 3, and `System halt: 4` halts it with status 4.
#[test]
fn run_script_mode_program_exit_and_system_halt_status() {
    let project = cli_common::fixture_project();
    std::fs::write(
        project.path().join("src/Quitter.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         Actor subclass: Quitter\n\
         \n\
         \x20\x20quit => Program exit: 3\n",
    )
    .unwrap();
    std::fs::write(
        project.path().join("src/Exits.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         Object subclass: Exits\n\
         \n\
         \x20\x20class direct => Program exit: 3\n\
         \x20\x20class viaActor => Quitter spawn quit\n\
         \x20\x20class halted => System halt: 4\n",
    )
    .unwrap();

    for (selector, code) in [("direct", 3), ("viaActor", 3), ("halted", 4)] {
        cli_common::beamtalk_run()
            .current_dir(project.path())
            .args(["Exits", selector])
            .assert()
            .code(code);
    }
}

/// BT-5028: a BEAM killed by a signal (SIGKILL, OOM kill) must not look like
/// success to CI: `beamtalk run` exits 128 + signal. The program writes a marker
/// file once it is running; a watcher thread then finds the project's BEAM
/// (the only process with the unique temp project as its cwd and `-noshell`
/// in its command line) and SIGKILLs it. Runs in the default suite: it needs
/// only the BEAM that `run` always boots. Linux-only for `/proc`.
#[cfg(target_os = "linux")]
#[test]
fn run_exits_128_plus_signal_when_the_beam_is_sigkilled_bt_5028() {
    let project = cli_common::fixture_project();
    std::fs::write(
        project.path().join("src/Victim.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         Object subclass: Victim\n\
         \n\
         \x20\x20class run =>\n\
         \x20\x20\x20\x20handle := (File open: \"bt5028_ready.txt\" mode: #write) unwrap\n\
         \x20\x20\x20\x20handle close\n\
         \x20\x20\x20\x20Timer sleep: 600000\n",
    )
    .unwrap();

    let root = project.path().canonicalize().unwrap();
    let marker = root.join("bt5028_ready.txt");
    let watcher = std::thread::spawn(move || {
        // Wait for the program to be running (polling for state, no timing claim).
        while !marker.exists() {
            std::thread::sleep(std::time::Duration::from_millis(20)); // sleep: poll for the ready marker
        }
        let mut killed = 0;
        for entry in std::fs::read_dir("/proc").unwrap().flatten() {
            let Ok(pid) = entry.file_name().to_string_lossy().parse::<i32>() else {
                continue;
            };
            let in_project = std::fs::read_link(entry.path().join("cwd")).ok().as_deref()
                == Some(root.as_path());
            let is_beam = std::fs::read(entry.path().join("cmdline"))
                .is_ok_and(|c| c.split(|b| *b == 0).any(|a| a == b"-noshell"));
            if in_project && is_beam {
                // SAFETY: kill(2) on a PID we just matched by its unique cwd.
                unsafe { libc::kill(pid, libc::SIGKILL) };
                killed += 1;
            }
        }
        killed
    });

    cli_common::beamtalk_run()
        .current_dir(project.path())
        // Hang guard only: the watcher kills the BEAM long before this.
        .timeout(std::time::Duration::from_mins(5))
        .args(["Victim", "run"])
        .assert()
        .code(128 + libc::SIGKILL);
    assert!(
        watcher.join().unwrap() >= 1,
        "the watcher must have found the BEAM"
    );
}

#[test]
fn run_script_mode_dispatches_subdirectory_class_by_name() {
    // ADR 0119 Phase 3: package-compiler/e2e regression test for the
    // subdirectory-dispatch bug this guards against.
    //
    // A reference from a root-level class to a class declared in a
    // package subdirectory (`src/scheme/SchemeEnv.bt`) must not compile to
    // the wrong module name: reverse-parsing an already-computed module
    // name to guess a package prefix would discard subdirectory segments
    // (e.g. its `bt@sicp@scheme@eval` -> `bt@sicp@` example), making the
    // generated call target a nonexistent module and fail at runtime with
    // `undef`. `compiled_module_name` resolves such references through the
    // shared `ClassModuleRegistry`, built from the real, parsed file paths
    // (Pass 1) — no guessing, no dropped subdirectory segment.
    let project = cli_common::fixture_project();
    std::fs::create_dir_all(project.path().join("src/scheme")).expect("mkdir src/scheme");
    std::fs::write(
        project.path().join("src/scheme/SchemeEnv.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         /// A class declared in a package subdirectory (BT-3437 regression fixture).\n\
         Value subclass: SchemeEnv\n\
         \n\
         \x20\x20greet => \"hello-from-subdir\"\n",
    )
    .expect("write src/scheme/SchemeEnv.bt");
    // A root-level class referencing the subdirectory class by bare name —
    // exactly the reference shape `user_package_prefix` mis-resolved.
    std::fs::write(
        project.path().join("src/Runner.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         Object subclass: Runner\n\
         \n\
         \x20\x20class run => Console printLine: SchemeEnv new greet\n",
    )
    .expect("write src/Runner.bt");

    cli_common::beamtalk_run()
        .current_dir(project.path())
        .args(["Runner", "run"])
        .assert()
        .success()
        .stdout(contains("hello-from-subdir"));
}

/// BT-4300 (ADR 0142 §3): in run mode a dynamic `File open:mode:` (the class
/// held in a variable) runs in the caller, which has no session and no
/// mirrored caller pid, so the handle's owner resolves to `self()`: the process
/// running the entry. The entry's own class is stateless, so it runs there too.
#[test]
fn run_script_mode_dynamic_file_open_is_caller_owned() {
    let project = cli_common::fixture_project();
    std::fs::write(
        project.path().join("src/Owner.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         Object subclass: Owner\n\
         \n\
         \x20\x20class run =>\n\
         \x20\x20\x20\x20file := File\n\
         \x20\x20\x20\x20handle := (file open: \"bt4300_owner.txt\" mode: #write) unwrap\n\
         \x20\x20\x20\x20entry := File openHandles detect: [:e | (e at: 1) =:= \"bt4300_owner.txt\"]\n\
         \x20\x20\x20\x20owned := (entry at: 3) =:= Erlang erlang self\n\
         \x20\x20\x20\x20handle close\n\
         \x20\x20\x20\x20Console printLine: (owned ifTrue: [\"owner-is-caller\"] ifFalse: [\"owner-is-other\"])\n",
    )
    .unwrap();

    cli_common::beamtalk_run()
        .current_dir(project.path())
        .args(["Owner", "run"])
        .assert()
        .success()
        .stdout(contains("owner-is-caller"));
}

#[test]
fn run_without_manifest_errors() {
    // `run` requires a beamtalk.toml in the cwd.
    let empty = tempfile::tempdir().unwrap();
    cli_common::beamtalk_run()
        .current_dir(empty.path())
        .args(["Smoke", "run"])
        .assert()
        .failure()
        .stderr(contains("beamtalk.toml"));
}

#[test]
fn run_class_without_selector_errors() {
    let project = cli_common::fixture_project();
    cli_common::beamtalk_run()
        .current_dir(project.path())
        .arg("Greeter")
        .assert()
        .failure()
        .stderr(contains("selector").or(contains("Missing")));
}

#[test]
fn run_dot_without_application_section_errors() {
    // The fixture is a library, not an [application]; `run .` should bail
    // with an actionable error pointing the user at `[application]`.
    let project = cli_common::fixture_project();
    cli_common::beamtalk_run()
        .current_dir(project.path())
        .arg(".")
        .assert()
        .failure()
        .stderr(contains("entry point").or(contains("[application]")));
}

// ---------------------------------------------------------------------------
// Connected mode (`--connect`) stream split — the program's
// output on stdout, status lines on stderr
// ---------------------------------------------------------------------------

#[test]
#[ignore = "requires beamtalk binary and erlang runtime (boots a live workspace, slow)"]
fn run_connected_status_lines_go_to_stderr_not_stdout() {
    // `run_connected`'s two status lines —
    // "Connecting to workspace ..." and "Running ... (connected)..." — must
    // land on stderr, keeping stdout clean for the program's own output.
    // `cli_run.rs`'s script-mode test covers the `run_script` path; this
    // covers the `--connect` path against a real shared workspace.
    //
    // The other half of that split — the entry's own `Console` output
    // must actually *reach* stdout: the entry runs in its class's
    // gen_server, which keeps the node's group leader, so without routing
    // the writes would never reach the dispatching session's IO capture.
    // `Helper shout` guards the nested hop as well, since a class method
    // calling another class method has to re-propagate the sink to keep
    // streaming.
    let project = cli_common::fixture_project();
    std::fs::write(
        project.path().join("src/Helper.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         Object subclass: Helper\n\
         \n\
         \x20\x20class shout => Console printLine: \"connected-nested-99\"\n",
    )
    .unwrap();
    std::fs::write(
        project.path().join("src/Smoke.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         Object subclass: Smoke\n\
         \n\
         \x20\x20class run =>\n\
         \x20\x20\x20\x20Console printLine: \"connected-output-42\".\n\
         \x20\x20\x20\x20Helper shout\n",
    )
    .unwrap();

    // Boot the project's shared workspace via a headless REPL: piping "exit"
    // lets the CLI build the project, start the detached workspace node, and
    // return while the node stays up (the temp project dir gives this test a
    // unique workspace ID, so parallel runs don't collide).
    let _guard = WorkspaceStopGuard {
        project_dir: project.path().to_path_buf(),
        name: None,
    };
    cli_common::beamtalk()
        .current_dir(project.path())
        .arg("repl")
        .write_stdin("exit\n")
        .timeout(std::time::Duration::from_mins(2))
        .assert()
        .success();

    cli_common::beamtalk_run()
        .current_dir(project.path())
        .args(["Smoke", "run", "--connect"])
        .timeout(std::time::Duration::from_mins(1))
        .assert()
        .success()
        // Status lines must NOT leak onto stdout ...
        .stdout(contains("Connecting to workspace").not())
        .stdout(contains("Running Smoke>>run (connected)").not())
        // ... they belong on stderr ...
        .stderr(contains("Connecting to workspace"))
        .stderr(contains("Running Smoke>>run (connected)"))
        // ... and stdout carries the program's own output, in order, from both
        // the entry and the class method it calls.
        .stdout(contains("connected-output-42"))
        .stdout(contains("connected-nested-99"))
        .stdout(predicate::function(|out: &str| {
            out.find("connected-output-42") < out.find("connected-nested-99")
        }))
        // Exactly once: `do_dispatch` also returns the captured output in the
        // terminal reply, so a client that both streams and prints that fallback
        // would emit every line twice.
        .stdout(predicate::function(|out: &str| {
            out.matches("connected-output-42").count() == 1
                && out.matches("connected-nested-99").count() == 1
        }))
        // The program's output must not be duplicated onto stderr.
        .stderr(contains("connected-output-42").not());
}

// ---------------------------------------------------------------------------
// Service mode (`run .`) stream split — the third run mode joins
// script and connected mode in keeping status lines off stdout
// ---------------------------------------------------------------------------

/// The library fixture turned into an OTP application: `run .` requires an
/// `[application]` section naming a root supervisor.
fn application_fixture_project() -> tempfile::TempDir {
    let project = cli_common::fixture_project();
    std::fs::write(
        project.path().join("beamtalk.toml"),
        "# Copyright 2026 James Casey\n\
         # SPDX-License-Identifier: Apache-2.0\n\
         \n\
         [package]\n\
         name = \"cli_subprocess_fixture\"\n\
         version = \"0.1.0\"\n\
         \n\
         [application]\n\
         supervisor = \"SmokeSup\"\n\
         \n\
         [dependencies]\n",
    )
    .unwrap();
    std::fs::write(
        project.path().join("src/SmokeSup.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         Supervisor subclass: SmokeSup\n\
         \n\
         \x20\x20childSpecs => #()\n",
    )
    .unwrap();
    project
}

/// BT-5376: `run .` starts a background workspace and *returns*, also to a
/// caller that pipes its stdout and stderr and reads them to end of output
/// (CI, scripts, editor integrations; uat's J2 lifecycle journey). On Windows
/// the detached workspace node used to inherit `beamtalk.exe`'s own stdio
/// handles, i.e. the caller's pipes, so the caller never saw end of output
/// although the workspace was up within seconds.
///
/// Runs on Windows, where the bug was; elsewhere it is `#[ignore]`d with the
/// other live-workspace tests (the contract is the same, it is just slow).
/// The bound turns the old hang into a failure instead of a stuck CI leg.
#[test]
#[cfg_attr(
    not(windows),
    ignore = "requires beamtalk binary and erlang runtime (boots a live workspace, slow)"
)]
fn run_service_mode_returns_to_a_caller_that_reads_its_output_bt_5376() {
    let project = application_fixture_project();
    let _guard = WorkspaceStopGuard {
        project_dir: project.path().to_path_buf(),
        name: None,
    };
    let mut cmd = cli_common::beamtalk_run_std();
    cmd.current_dir(project.path()).arg(".");

    let out = cli_common::output_within(cmd, std::time::Duration::from_secs(150))
        .unwrap_or_else(|e| panic!("`beamtalk run .` did not return to its caller: {e}"));
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert!(out.status.success(), "run . failed: {stderr}");
    assert!(
        stderr.contains("Started cli_subprocess_fixture v0.1.0"),
        "unexpected output: {stderr}"
    );
}

/// One `beamtalk <args>` in `project`, with its output piped, bounded like
/// `run .` below so a leaked pipe holder fails instead of hanging.
fn bt_step_within(project: &std::path::Path, args: &[&str], limit_secs: u64) -> String {
    let mut cmd = cli_common::beamtalk_std();
    cmd.current_dir(project).args(args);
    let out = cli_common::output_within(cmd, std::time::Duration::from_secs(limit_secs))
        .unwrap_or_else(|e| panic!("`beamtalk {}` did not return: {e}", args.join(" ")));
    let text = format!(
        "{}{}",
        String::from_utf8_lossy(&out.stdout),
        String::from_utf8_lossy(&out.stderr)
    );
    assert!(
        out.status.success(),
        "`beamtalk {}` failed:\n{text}",
        args.join(" ")
    );
    text
}

/// A local git repository holding the one-class library `seeds`, tagged
/// `v0.1.0`; its `file://` URL.
fn seeds_git_repo(parent: &std::path::Path) -> String {
    let repo = parent.join("seeds");
    std::fs::create_dir_all(repo.join("src")).unwrap();
    std::fs::write(
        repo.join("beamtalk.toml"),
        "[package]\nname = \"seeds\"\nversion = \"0.1.0\"\n\n[dependencies]\n",
    )
    .unwrap();
    std::fs::write(
        repo.join("src/seed.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         Object subclass: Seed\n\
         \n\
         \x20\x20class sprout: n :: Integer -> Integer => n * 2\n",
    )
    .unwrap();
    let git = |args: &[&str]| {
        let out = std::process::Command::new("git")
            .args(["-c", "user.email=test@example.com", "-c", "user.name=test"])
            .args(args)
            .current_dir(&repo)
            .output()
            .expect("run git");
        assert!(
            out.status.success(),
            "git {args:?}: {}",
            String::from_utf8_lossy(&out.stderr)
        );
    };
    git(&["init", "-q", "-b", "main"]);
    git(&["add", "-A"]);
    git(&["commit", "-q", "-m", "seeds 0.1.0"]);
    git(&["tag", "v0.1.0"]);
    cli_common::file_url(&repo)
}

/// What uat's J8 does to a project before its `run .` (BT-5667).
#[derive(Clone, Copy)]
struct J8Steps {
    git_dep: bool,
    test: bool,
    release: bool,
}

/// BT-5667: J8's sequence on the application fixture: optionally a git
/// dependency (`deps add --git`), then `build`, `test` and `release`, each
/// with its output piped, then `run .`, which must return to a caller that
/// reads its output to the end.
fn run_dot_after_j8_steps(steps: J8Steps) {
    let project = application_fixture_project();
    let _guard = WorkspaceStopGuard {
        project_dir: project.path().to_path_buf(),
        name: None,
    };
    let repos = tempfile::tempdir().unwrap();
    if steps.git_dep {
        let url = seeds_git_repo(repos.path());
        bt_step_within(
            project.path(),
            &["deps", "add", "seeds", "--git", &url, "--tag", "v0.1.0"],
            150,
        );
    }
    bt_step_within(project.path(), &["build"], 240);
    if steps.test {
        bt_step_within(project.path(), &["test"], 240);
    }
    if steps.release {
        bt_step_within(project.path(), &["release"], 240);
    }

    let mut cmd = cli_common::beamtalk_run_std();
    cmd.current_dir(project.path()).arg(".");
    let out = cli_common::output_within(cmd, std::time::Duration::from_secs(150))
        .unwrap_or_else(|e| panic!("`beamtalk run .` did not return to its caller: {e}"));
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert!(out.status.success(), "run . failed: {stderr}");
    assert!(
        stderr.contains("Started cli_subprocess_fixture v0.1.0"),
        "unexpected output: {stderr}"
    );
}

#[test]
#[cfg_attr(
    not(windows),
    ignore = "requires beamtalk binary and erlang runtime (boots a live workspace, slow)"
)]
fn run_service_mode_returns_after_a_git_dependency_bt_5667() {
    run_dot_after_j8_steps(J8Steps {
        git_dep: true,
        test: false,
        release: false,
    });
}

#[test]
#[cfg_attr(
    not(windows),
    ignore = "requires beamtalk binary and erlang runtime (boots a live workspace, slow)"
)]
fn run_service_mode_returns_after_test_bt_5667() {
    run_dot_after_j8_steps(J8Steps {
        git_dep: false,
        test: true,
        release: false,
    });
}

#[test]
#[cfg_attr(
    not(windows),
    ignore = "requires beamtalk binary and erlang runtime (boots a live workspace, slow)"
)]
fn run_service_mode_returns_after_release_bt_5667() {
    run_dot_after_j8_steps(J8Steps {
        git_dep: false,
        test: false,
        release: true,
    });
}

#[test]
#[cfg_attr(
    not(windows),
    ignore = "requires beamtalk binary and erlang runtime (boots a live workspace, slow)"
)]
fn run_service_mode_returns_after_the_j8_sequence_bt_5667() {
    run_dot_after_j8_steps(J8Steps {
        git_dep: true,
        test: true,
        release: true,
    });
}

#[test]
#[ignore = "requires beamtalk binary and erlang runtime (boots a live workspace, slow)"]
fn run_service_mode_status_lines_go_to_stderr_not_stdout() {
    // `run_package_as_otp_application`'s status
    // banner — "Building..." and the "Started <pkg> v<ver> / Supervisor /
    // REPL port" block — must land on stderr, matching the script-mode split
    // asserted by `run_script_mode_invokes_class_method` above. Service mode
    // has no dispatched program output of its own to protect, but leaving it
    // on stdout made `beamtalk run`'s stream contract mode-dependent.
    let project = application_fixture_project();

    // `run .` leaves a detached workspace node running; stop it on drop so a
    // failed assertion doesn't leak a BEAM node between test runs.
    let _guard = WorkspaceStopGuard {
        project_dir: project.path().to_path_buf(),
        name: None,
    };

    cli_common::beamtalk_run()
        .current_dir(project.path())
        .arg(".")
        .timeout(std::time::Duration::from_mins(2))
        .assert()
        .success()
        // Status lines must NOT leak onto stdout ...
        .stdout(contains("Building...").not())
        .stdout(contains("Started cli_subprocess_fixture").not())
        .stdout(contains("REPL port").not())
        // ... they belong on stderr.
        .stderr(contains("Building..."))
        .stderr(contains("Started cli_subprocess_fixture"))
        .stderr(contains("REPL port"));
}

/// BT-3915: a path dependency whose `Rank` does `uses: Comparable` of the
/// dependency's *own* `Comparable` (providing `foo`) is compiled as its own
/// package, so its own protocol shadows the stdlib's in the generated code
/// too — not only in the exported `ClassInfo`s. The dependency's `.core`
/// defines `foo` and none of the stdlib `Comparable`'s provisions, and a
/// consumer's `Rank new foo` runs (no `does_not_understand` at runtime).
#[test]
fn dependency_own_stdlib_named_protocol_is_compiled_and_runs_bt_3915() {
    let root = tempfile::tempdir().unwrap();
    let dep = root.path().join("producer");
    std::fs::create_dir_all(dep.join("src")).unwrap();
    std::fs::write(
        dep.join("beamtalk.toml"),
        "[package]\nname = \"producer\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    std::fs::write(
        dep.join("src/comparable.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         Protocol define: Comparable\n\
         \x20\x20< other -> Boolean\n\
         \n\
         \x20\x20foo -> Integer => 42\n",
    )
    .unwrap();
    std::fs::write(
        dep.join("src/rank.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         Value subclass: Rank\n\
         \x20\x20uses: Comparable\n\
         \x20\x20field: level :: Integer = 0\n\
         \n\
         \x20\x20< other :: Rank -> Boolean => self.level < other level\n",
    )
    .unwrap();

    let consumer = root.path().join("consumer");
    std::fs::create_dir_all(consumer.join("src")).unwrap();
    std::fs::write(
        consumer.join("beamtalk.toml"),
        "[package]\nname = \"consumer\"\nversion = \"0.1.0\"\n\n\
         [dependencies]\nproducer = { path = \"../producer\" }\n",
    )
    .unwrap();
    std::fs::write(
        consumer.join("src/main.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         Object subclass: Main\n\
         \n\
         \x20\x20class run => Program exit: Rank new foo\n",
    )
    .unwrap();

    // `run` builds first; `Program exit:` makes the provided `foo`'s answer
    // the exit status.
    cli_common::beamtalk_run()
        .current_dir(&consumer)
        .args(["Main", "run"])
        .assert()
        .code(42);

    let core =
        std::fs::read_to_string(consumer.join("_build/deps/producer/ebin/bt@producer@rank.core"))
            .expect("the dependency's generated .core");
    assert!(
        core.contains("'foo'/1"),
        "Rank must define its own Comparable's `foo`"
    );
    assert!(
        !core.contains("'between:and:'"),
        "Rank must not gain the stdlib Comparable's provisions"
    );
}

/// BT-4821: `beamtalk run --raw-mfa` follows an uncaught error with the whole
/// stack, each frame's display name beside its raw MFA; the default output
/// lists only the visible frames and names the switch.
#[test]
fn run_raw_mfa_lists_frames_with_raw_mfa_bt_4821() {
    let project = cli_common::fixture_project();
    std::fs::write(
        project.path().join("src/Boom.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         Object subclass: Boom\n\
         \n\
         \x20\x20class run => Error signal: \"bt4821 boom\"\n",
    )
    .unwrap();

    cli_common::beamtalk_run()
        .current_dir(project.path())
        .args(["Boom", "run"])
        .assert()
        .failure()
        .stderr(contains("bt4821 boom"))
        .stderr(contains("[beamtalk_script_harness:").not());

    cli_common::beamtalk_run()
        .current_dir(project.path())
        .args(["Boom", "run", "--raw-mfa"])
        .assert()
        .failure()
        .stderr(contains("bt4821 boom"))
        .stderr(contains("  at "))
        .stderr(contains("[beamtalk_script_harness:dispatch/4]"));
}

#[test]
fn run_raw_mfa_rejects_service_mode_bt_4821() {
    let project = cli_common::fixture_project();
    cli_common::beamtalk_run()
        .current_dir(project.path())
        .args([".", "--raw-mfa"])
        .assert()
        .failure()
        .stderr(contains("`--raw-mfa` applies to script mode"));
}

fn write_run_fixture(project: &std::path::Path, name: &str, source: &str) {
    std::fs::write(
        project.join(format!("src/{name}.bt")),
        format!(
            "// Copyright 2026 James Casey\n// SPDX-License-Identifier: Apache-2.0\n\n{source}"
        ),
    )
    .unwrap();
}

/// BT-4835: an uncaught error from `beamtalk run` lists the frames of where it
/// was raised: the visible ones by default, every one under `--raw-mfa`.
#[test]
fn run_lists_the_raise_site_frames_bt_4835() {
    let project = cli_common::fixture_project();
    write_run_fixture(
        project.path(),
        "Main",
        "Object subclass: Main\n\n  class run =>\n    x := 1 / 0.\n    x\n",
    );

    cli_common::beamtalk_run()
        .current_dir(project.path())
        .args(["Main", "run"])
        .assert()
        .failure()
        .stderr(contains("  at Main class>>run (src/Main.bt:"))
        .stderr(contains("--raw-mfa shows all)"))
        .stderr(contains("bt@").not())
        .stderr(contains("beamtalk_script_harness").not());

    cli_common::beamtalk_run()
        .current_dir(project.path())
        .args(["Main", "run", "--raw-mfa"])
        .assert()
        .failure()
        .stderr(contains("  at Main class>>run (src/Main.bt:"))
        .stderr(contains("--raw-mfa shows all)").not());
}

/// BT-4829: a class with class variables runs its class methods in the class
/// process; the frames from there cross the relay, so the trace still names the
/// method, under the default output and `--raw-mfa`.
#[test]
fn run_shows_class_process_frames_bt_4829() {
    let project = cli_common::fixture_project();
    write_run_fixture(
        project.path(),
        "Counter",
        "Object subclass: Counter\n\n  class run =>\n    x := 1 / 0.\n    x\n",
    );

    for extra in [&[][..], &["--raw-mfa"][..]] {
        cli_common::beamtalk_run()
            .current_dir(project.path())
            .args(["Counter", "run"])
            .args(extra)
            .assert()
            .failure()
            .stderr(contains("  at Counter class>>run (src/Counter.bt:"));
    }
}

/// BT-4850: a does-not-understand raised inside an actor method renders the
/// actor's frames as `Class>>selector (file.bt:N)`, for the raising method and
/// the actor method that called it, never as `Class>>dispatch`.
#[test]
fn run_names_actor_frames_for_a_dnu_in_an_actor_method_bt_4850() {
    let project = cli_common::fixture_project();
    write_run_fixture(
        project.path(),
        "DnuActor",
        "Actor subclass: DnuActor\n\n  outer =>\n    x := self inner.\n    x\n\n  inner =>\n    self noSuchThing.\n    1\n",
    );
    write_run_fixture(
        project.path(),
        "Main",
        "Object subclass: Main\n\n  class run =>\n    a := DnuActor spawn.\n    x := a outer.\n    x\n",
    );

    // `--raw-mfa` lists the raw MFA beside each name, so only the default output
    // is free of compiler-made names.
    for (extra, raw) in [(&[][..], false), (&["--raw-mfa"][..], true)] {
        let assert = cli_common::beamtalk_run()
            .current_dir(project.path())
            .args(["Main", "run"])
            .args(extra)
            .assert()
            .failure()
            .stderr(contains("DnuActor does not understand 'noSuchThing'"))
            .stderr(contains("  at DnuActor>>inner (src/DnuActor.bt:11)"))
            .stderr(contains("  at DnuActor>>outer (src/DnuActor.bt:7)"))
            .stderr(contains("  at DnuActor>>dispatch").not());
        if !raw {
            assert.stderr(contains("bt@").not());
        }
    }
}

/// Writes a package-native Erlang module whose `inner/1` fails with the bare reason
/// `not_found`, and a class whose class methods reach it (and raise bare
/// `throw`/`exit` reasons), for the bare-reason frame tests.
fn write_bare_reason_fixture(project: &std::path::Path) {
    std::fs::create_dir_all(project.join("native")).unwrap();
    std::fs::write(
        project.join("native/my_native.erl"),
        "%% Copyright 2026 James Casey\n\
         %% SPDX-License-Identifier: Apache-2.0\n\
         -module(my_native).\n\
         -moduledoc \"Fixture native module for the BT-4850 tests.\".\n\
         -export([outer/1]).\n\
         -doc \"Fails with a bare reason one frame down.\".\n\
         outer(X) ->\n\
         \x20\x20\x20\x20Y = inner(X),\n\
         \x20\x20\x20\x20{ok, Y}.\n\
         %% Two clauses, so the call in `outer/1` stays a real frame.\n\
         inner([]) -> erlang:error(not_found);\n\
         inner([H | _]) -> H.\n",
    )
    .unwrap();
    write_run_fixture(
        project,
        "Bare",
        "Object subclass: Bare\n\n  class viaNative =>\n    x := Erlang my_native outer: (List new).\n    x\n\n  class viaThrow =>\n    x := Erlang erlang throw: #bare_throw.\n    x\n",
    );
}

/// BT-4850: a class method that fails with a bare Erlang `error(not_found)` (not a
/// Beamtalk error) shows the Erlang frames that raised it, `module:function/arity
/// (file:line)`, under the default output and `--raw-mfa`.
#[test]
fn run_shows_frames_for_a_bare_erlang_reason_bt_4850() {
    let project = cli_common::fixture_project();
    write_bare_reason_fixture(project.path());

    for extra in [&[][..], &["--raw-mfa"][..]] {
        cli_common::beamtalk_run()
            .current_dir(project.path())
            .args(["Bare", "viaNative"])
            .args(extra)
            .assert()
            .failure()
            .stderr(contains("not_found"))
            .stderr(contains("  at my_native:inner/1 (native/my_native.erl:11)"))
            .stderr(contains("  at my_native:outer/1 (native/my_native.erl:8)"));
    }
    // A bare `throw` carries only the catch stack: its frames are listed, not dropped.
    cli_common::beamtalk_run()
        .current_dir(project.path())
        .args(["Bare", "viaThrow"])
        .assert()
        .failure()
        .stderr(contains("bare_throw"))
        .stderr(contains("frames hidden; --raw-mfa shows all)"));
}

/// BT-4850: `run --connect` prints the same frames as script mode for a bare Erlang
/// reason: the native module's frames by default, and the catch stack's hidden-frames
/// notice for a reason with no frame of its own.
#[test]
#[ignore = "requires beamtalk binary and erlang runtime (boots a live workspace, slow)"]
fn run_connected_matches_script_mode_for_bare_reasons_bt_4850() {
    let project = cli_common::fixture_project();
    write_bare_reason_fixture(project.path());
    let _guard = WorkspaceStopGuard {
        project_dir: project.path().to_path_buf(),
        name: None,
    };
    cli_common::beamtalk()
        .current_dir(project.path())
        .arg("repl")
        .write_stdin("exit\n")
        .timeout(std::time::Duration::from_mins(2))
        .assert()
        .success();

    for extra in [&[][..], &["--connect"][..]] {
        cli_common::beamtalk_run()
            .current_dir(project.path())
            .args(["Bare", "viaNative"])
            .args(extra)
            .timeout(std::time::Duration::from_mins(1))
            .assert()
            .failure()
            .stderr(contains("  at my_native:inner/1 (native/my_native.erl:11)"))
            .stderr(contains("  at my_native:outer/1 (native/my_native.erl:8)"));
        cli_common::beamtalk_run()
            .current_dir(project.path())
            .args(["Bare", "viaThrow"])
            .args(extra)
            .timeout(std::time::Duration::from_mins(1))
            .assert()
            .failure()
            .stderr(contains("bare_throw"))
            .stderr(contains("frames hidden; --raw-mfa shows all)"));
    }
}

/// BT-4835: `run --connect` prints the same frames as script mode: the visible
/// ones by default (with the hidden-frames notice), everything under `--raw-mfa`.
#[test]
#[ignore = "requires beamtalk binary and erlang runtime (boots a live workspace, slow)"]
fn run_connected_lists_the_raise_site_frames_bt_4835() {
    let project = cli_common::fixture_project();
    write_run_fixture(
        project.path(),
        "Main",
        "Object subclass: Main\n\n  class run =>\n    x := 1 / 0.\n    x\n",
    );
    let _guard = WorkspaceStopGuard {
        project_dir: project.path().to_path_buf(),
        name: None,
    };
    cli_common::beamtalk()
        .current_dir(project.path())
        .arg("repl")
        .write_stdin("exit\n")
        .timeout(std::time::Duration::from_mins(2))
        .assert()
        .success();

    cli_common::beamtalk_run()
        .current_dir(project.path())
        .args(["Main", "run", "--connect"])
        .timeout(std::time::Duration::from_mins(1))
        .assert()
        .failure()
        .stderr(contains("  at Main class>>run (src/Main.bt:"))
        .stderr(contains("--raw-mfa shows all)"))
        .stderr(contains("bt@").not());

    cli_common::beamtalk_run()
        .current_dir(project.path())
        .args(["Main", "run", "--connect", "--raw-mfa"])
        .timeout(std::time::Duration::from_mins(1))
        .assert()
        .failure()
        .stderr(contains("  at Main class>>run (src/Main.bt:"))
        .stderr(contains("--raw-mfa shows all)").not());
}
