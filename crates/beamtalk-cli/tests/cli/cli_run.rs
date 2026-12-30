// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Subprocess tests for `beamtalk run`.
//!
//! Covers the script-mode entry-point invocation. Connected mode
//! (`run ... --connect`) and service mode (`run .`) both need a live BEAM
//! workspace, so each is covered by an `#[ignore]`d end-to-end test below
//! that boots a real one.

use crate::cli_common;
use crate::cli_common::{WorkspaceStopGuard, write_run_fixture};
use crate::cli_mcp_start::McpClient;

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

fn log_main_project() -> tempfile::TempDir {
    let project = cli_common::fixture_project();
    cli_common::add_log_main_class(project.path());
    project
}

/// BT-6934: a script node has no log file, so its log is stderr. OTP's default
/// handler dropped every event with Beamtalk's domain, and wrote to stdout.
#[test]
fn run_script_mode_logs_warnings_and_errors_to_stderr_bt_6934() {
    let project = log_main_project();
    let run = |entry: &str| {
        cli_common::beamtalk_run_std()
            .current_dir(project.path())
            .args(["LogMain", entry])
            .output()
            .expect("run")
    };

    cli_common::assert_log_main_output(&run("go"));
    cli_common::assert_log_main_traced(&run("goTraced"));

    let at_info = run("goAtInfo");
    let stderr = String::from_utf8_lossy(&at_info.stderr);
    assert!(stderr.contains("[info] an info"), "stderr:\n{stderr}");
    assert_eq!(String::from_utf8_lossy(&at_info.stdout).trim_end(), "done");
}

/// BT-7140: the logger's overload protection dropped all but 500 of them.
#[test]
fn run_script_mode_prints_every_transcript_line_bt_7140() {
    let project = cli_common::fixture_project();
    cli_common::add_many_lines_class(project.path());
    let output = cli_common::beamtalk_run_std()
        .current_dir(project.path())
        .args(["ManyLines", "go"])
        .output()
        .expect("run");
    cli_common::assert_many_lines(&output);
}

/// BT-6954: a debug target shows its events in a program's log, once and not
/// on stdout, whatever the level is; a secret in one is redacted. `logLevel`
/// answers the node's level, which a debug target does not change.
#[test]
fn run_script_mode_shows_the_events_of_debug_targets_bt_6954() {
    let project = log_main_project();
    std::fs::write(
        project.path().join("src/Traced.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         Actor subclass: Traced\n\
         \n\
         \x20\x20step: text :: String -> Nil =>\n\
         \x20\x20\x20\x20Logger debug: text\n\
         \x20\x20\x20\x20nil\n",
    )
    .expect("write src/Traced.bt");
    std::fs::write(
        project.path().join("src/Key.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         Value subclass: Key\n\
         \n\
         \x20\x20field: pin :: String = \"hunter2\"\n\
         \n\
         \x20\x20class secretFields -> List(Symbol) => #(#pin)\n",
    )
    .expect("write src/Key.bt");
    std::fs::write(
        project.path().join("src/DebugMain.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         Object subclass: DebugMain\n\
         \n\
         \x20\x20class go -> Nil =>\n\
         \x20\x20\x20\x20Console printLine: Logger logLevel\n\
         \x20\x20\x20\x20one := Traced spawn\n\
         \x20\x20\x20\x20two := Traced spawn\n\
         \x20\x20\x20\x20one step: \"no target\"\n\
         \x20\x20\x20\x20Logger enableDebug: one\n\
         \x20\x20\x20\x20one step: \"actor one\"\n\
         \x20\x20\x20\x20two step: \"actor two\"\n\
         \x20\x20\x20\x20Logger enableDebug: Traced\n\
         \x20\x20\x20\x20two step: \"class\"\n\
         \x20\x20\x20\x20Logger debug: \"another class\"\n\
         \x20\x20\x20\x20Logger disableAllDebug\n\
         \x20\x20\x20\x20one step: \"disabled\"\n\
         \x20\x20\x20\x20Logger enableDebug: #user\n\
         \x20\x20\x20\x20Logger warning: \"user\"\n\
         \x20\x20\x20\x20Logger logFormat: #json\n\
         \x20\x20\x20\x20Logger debug: \"secret\" metadata: #{#key => Key new}\n\
         \x20\x20\x20\x20Console printLine: Logger logLevel\n",
    )
    .expect("write src/DebugMain.bt");

    let output = cli_common::beamtalk_run_std()
        .current_dir(project.path())
        .args(["DebugMain", "go"])
        .output()
        .expect("run");
    let stderr = String::from_utf8_lossy(&output.stderr);
    let (text, json): (Vec<&str>, Vec<&str>) = stderr
        .lines()
        .filter(|line| line.starts_with("20") || line.starts_with('{'))
        .partition(|line| line.starts_with("20"));
    let events: Vec<&str> = text
        .iter()
        .filter_map(|line| line.split_once(' '))
        .map(|(_, event)| event)
        .collect();
    assert_eq!(
        events,
        ["[debug] actor one", "[debug] class", "[warning] user"],
        "stderr:\n{stderr}"
    );
    assert_eq!(json.len(), 1, "stderr:\n{stderr}");
    assert!(json[0].contains("[redacted]"), "stderr:\n{stderr}");
    assert!(!stderr.contains("hunter2"), "stderr:\n{stderr}");
    assert_eq!(
        String::from_utf8_lossy(&output.stdout)
            .lines()
            .collect::<Vec<_>>(),
        ["notice", "notice"]
    );
}

/// BT-6954: in a workspace a debug target's events go to its log file, at the
/// workspace's default level.
#[test]
fn a_workspace_logs_the_events_of_a_debug_target_bt_6954() {
    let project = log_main_project();
    let _guard = WorkspaceStopGuard {
        project_dir: project.path().to_path_buf(),
        name: None,
    };
    cli_common::beamtalk()
        .current_dir(project.path())
        .arg("repl")
        .write_stdin("LogMain goTraced\nLogger logLevel\nexit\n")
        .timeout(std::time::Duration::from_mins(2))
        .assert()
        .success()
        .stdout(contains("#info"))
        .stdout(contains("a trace").not());

    let shown = cli_common::beamtalk()
        .current_dir(project.path())
        .args(["workspace", "logs", "--path"])
        .output()
        .expect("beamtalk workspace logs --path");
    // The log file is written with a delay; a node that has stopped wrote it all.
    let path = String::from_utf8_lossy(&shown.stdout);
    cli_common::beamtalk()
        .current_dir(project.path())
        .args(["workspace", "stop"])
        .assert()
        .success();
    let log = std::fs::read_to_string(path.trim()).expect("the workspace's log");
    let debug: Vec<&str> = log
        .lines()
        .filter(|line| line.contains("\"level\":\"debug\""))
        .collect();
    assert_eq!(debug.len(), 1, "{debug:#?}");
    assert!(debug[0].contains("a trace"), "{debug:#?}");
}

/// BT-6934: a crash report on stderr is redacted like one in the log file.
#[test]
fn run_script_mode_redacts_secrets_in_a_crash_report_bt_6934() {
    let project = log_main_project();
    let mut child = spawn_log_main(project.path(), "crash");
    let stdin = child.stdin.take().expect("stdin");

    // The program waits for a line, so the report is complete before it ends.
    let mut seen = String::new();
    let mut stderr = std::io::BufReader::new(child.stderr.take().expect("stderr"));
    while !seen.contains("vault broke") {
        let read = std::io::BufRead::read_line(&mut stderr, &mut seen).expect("read stderr");
        assert!(read > 0, "no crash report on stderr:\n{seen}");
    }
    drop(stdin);
    std::io::Read::read_to_string(&mut stderr, &mut seen).expect("read stderr");
    let output = child.wait_with_output().expect("wait");

    assert!(seen.contains("[redacted]"), "stderr:\n{seen}");
    assert!(!seen.contains("hunter2"), "stderr:\n{seen}");
    assert_eq!(String::from_utf8_lossy(&output.stdout), "");
}

/// BT-6934: `beamtalk run … 2>&1 | head -1`. The reader of stderr is gone when
/// the program logs: it runs to its end, with its own output and exit status.
/// A warning that met the dying log handler used to raise in the program (1 run
/// in 10); `log_to_stderr_survives_the_death_of_its_handler_test` forces that.
#[test]
fn run_script_mode_survives_a_closed_stderr_bt_6934() {
    let project = log_main_project();
    let mut child = spawn_log_main(project.path(), "goAfterALine");

    // Hang up once the CLI has written its last status line, then let the
    // program, which waits for a line, start to log.
    let mut stderr = std::io::BufReader::new(child.stderr.take().expect("stderr"));
    let mut line = String::new();
    while !line.contains("Running LogMain>>goAfterALine") {
        line.clear();
        let read = std::io::BufRead::read_line(&mut stderr, &mut line).expect("read stderr");
        assert!(read > 0, "the program did not start");
    }
    drop(stderr);
    drop(child.stdin.take());

    let output = child.wait_with_output().expect("wait");
    assert_eq!(
        String::from_utf8_lossy(&output.stdout)
            .lines()
            .collect::<Vec<_>>(),
        ["done"; 20]
    );
    assert_eq!(output.status.code(), Some(3));
}

fn spawn_log_main(project: &std::path::Path, entry: &str) -> std::process::Child {
    use std::process::Stdio;
    cli_common::beamtalk_run_std()
        .current_dir(project)
        .args(["LogMain", entry])
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .expect("spawn beamtalk run")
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
pub(crate) fn application_fixture_project() -> tempfile::TempDir {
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

    // BT-6934: the service logs to a file; the command shown works anywhere.
    let logs = stderr
        .lines()
        .find_map(|line| line.trim().strip_prefix("Logs       : beamtalk "))
        .unwrap_or_else(|| panic!("no Logs line: {stderr}"));
    let elsewhere = tempfile::tempdir().unwrap();
    let shown = cli_common::beamtalk()
        .current_dir(elsewhere.path())
        .args(logs.split(' '))
        .arg("--path")
        .output()
        .expect("run the Logs command");
    let path = String::from_utf8_lossy(&shown.stdout);
    assert!(shown.status.success(), "`beamtalk {logs}`: {shown:?}");
    assert!(
        std::path::Path::new(path.trim()).is_file(),
        "no log file at {path}"
    );
}

/// One `beamtalk <args>` in `project`, with its output piped, bounded like
/// `run .` below so a leaked pipe holder fails instead of hanging.
fn bt_step_within(project: &std::path::Path, args: &[&str], limit_secs: u64) {
    let mut cmd = cli_common::beamtalk_std();
    cmd.current_dir(project).args(args);
    let out = cli_common::output_within(cmd, std::time::Duration::from_secs(limit_secs))
        .unwrap_or_else(|e| panic!("`beamtalk {}` did not return: {e}", args.join(" ")));
    assert!(
        out.status.success(),
        "`beamtalk {}` failed:\n{}{}",
        args.join(" "),
        String::from_utf8_lossy(&out.stdout),
        String::from_utf8_lossy(&out.stderr)
    );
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
    cli_common::git(&repo, &["init", "-q", "-b", "main"]);
    cli_common::git(&repo, &["add", "-A"]);
    cli_common::git(&repo, &["commit", "-q", "-m", "seeds 0.1.0"]);
    cli_common::git(&repo, &["tag", "v0.1.0"]);
    cli_common::file_url(&repo)
}

/// BT-5667: uat's J8 upgrade journey runs `run .` after a git dependency
/// (`deps add --git`), `build`, `test` and `release`, each with its output
/// piped, and must get end of output back. Before the BT-5376 fix (v0.6.0,
/// J8's previous release) it never did on Windows: `run .` exited 0 while the
/// workspace node held the caller's pipes. This replays that sequence on the
/// application fixture, every step bounded.
///
/// Runs on Windows, where the bug was; elsewhere it is `#[ignore]`d with the
/// other live-workspace tests.
#[test]
#[cfg_attr(
    not(windows),
    ignore = "requires beamtalk binary and erlang runtime (boots a live workspace, slow)"
)]
fn run_service_mode_returns_after_the_j8_sequence_bt_5667() {
    cli_common::require_built_stdlib();
    let project = application_fixture_project();
    let _guard = WorkspaceStopGuard {
        project_dir: project.path().to_path_buf(),
        name: None,
    };
    let repos = tempfile::tempdir().unwrap();
    let url = seeds_git_repo(repos.path());
    bt_step_within(
        project.path(),
        &["deps", "add", "seeds", "--git", &url, "--tag", "v0.1.0"],
        150,
    );
    bt_step_within(project.path(), &["build"], 240);
    bt_step_within(project.path(), &["test"], 240);
    bt_step_within(project.path(), &["release"], 240);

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

/// `beamtalk build` stderr from a project; fails the test if the build fails.
fn build_stderr(project: &std::path::Path, args: &[&str]) -> String {
    let out = cli_common::beamtalk()
        .current_dir(project)
        .arg("build")
        .args(args)
        .output()
        .unwrap();
    let stderr = String::from_utf8_lossy(&out.stderr).into_owned();
    assert!(out.status.success(), "build failed: {stderr}");
    stderr
}

/// BT-6201: a second build of a project with a git dependency compiles nothing.
/// uat's J3 asserts this for a registry package after `run .`; the registry
/// and git paths share one dependency build, so a local `file://` repository
/// covers both without the network.
#[test]
fn warm_rebuild_with_a_git_dependency_compiles_nothing_bt_6201() {
    let project = application_fixture_project();
    let repos = tempfile::tempdir().unwrap();
    let url = seeds_git_repo(repos.path());
    cli_common::beamtalk()
        .current_dir(project.path())
        .args(["deps", "add", "seeds", "--git", &url, "--tag", "v0.1.0"])
        .assert()
        .success();
    let cold = build_stderr(project.path(), &["--warnings-as-errors"]);
    assert!(cold.contains("Compiling"), "cold build: {cold}");
    let warm = build_stderr(project.path(), &["--warnings-as-errors"]);
    assert!(warm.contains("nothing to compile"), "warm rebuild: {warm}");
}

/// BT-6201: `run .` builds with the same flags as `build` (they are
/// part of the provenance stamp), so the `build` after a `run .` of the same
/// project, with its git dependency, recompiles nothing. uat's J3 sequence:
/// build, run, stop, build. `run --optimize` is the opt-in that changes
/// them, and rebuilds once, as `build --optimize` does.
#[test]
#[ignore = "requires beamtalk binary and erlang runtime (boots a live workspace, slow)"]
fn build_after_run_service_mode_compiles_nothing_bt_6201() {
    cli_common::require_built_stdlib();
    let project = application_fixture_project();
    let _guard = WorkspaceStopGuard {
        project_dir: project.path().to_path_buf(),
        name: None,
    };
    let repos = tempfile::tempdir().unwrap();
    let url = seeds_git_repo(repos.path());
    bt_step_within(
        project.path(),
        &["deps", "add", "seeds", "--git", &url, "--tag", "v0.1.0"],
        150,
    );
    build_stderr(project.path(), &["--warnings-as-errors"]);
    bt_step_within(project.path(), &["run", "."], 240);
    bt_step_within(project.path(), &["workspace", "stop"], 120);
    let warm = build_stderr(project.path(), &["--warnings-as-errors"]);
    assert!(
        warm.contains("nothing to compile"),
        "a build after `run .` recompiled: {warm}"
    );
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

/// BT-7348: a service runs for days with nobody connected. `run .` starts its
/// workspace without the idle stop, and ends that of a workspace it finds: one
/// that has the service already, and one in which it starts it.
#[test]
#[ignore = "requires beamtalk binary and erlang runtime (boots a live workspace, slow)"]
fn a_service_is_never_stopped_for_being_idle_bt_7348() {
    let project = application_fixture_project();
    let _guard = WorkspaceStopGuard {
        project_dir: project.path().to_path_buf(),
        name: None,
    };
    let eval = |expression: &str| {
        let out = cli_common::beamtalk()
            .current_dir(project.path())
            .arg("repl")
            .write_stdin(format!("{expression}\n"))
            .timeout(std::time::Duration::from_mins(2))
            .output()
            .unwrap();
        String::from_utf8_lossy(&out.stdout).into_owned()
    };
    let monitor = || eval("(Erlang erlang) whereis: #beamtalk_idle_monitor");
    let run = |says: &str| {
        cli_common::beamtalk_run()
            .current_dir(project.path())
            .arg(".")
            .timeout(std::time::Duration::from_mins(2))
            .assert()
            .success()
            .stderr(contains(says));
    };

    run("Started cli_subprocess_fixture v0.1.0\n");
    let state = eval("(Erlang sys) get_state: #beamtalk_idle_monitor");
    assert!(
        state.contains("#state, false"),
        "the idle stop is on: {state}"
    );
    bt_step_within(project.path(), &["workspace", "stop"], 120);

    bt_step_within(project.path(), &["workspace", "start"], 240);
    assert!(monitor().contains("#Actor<"), "{}", monitor());
    run("is already running");
    assert!(!monitor().contains("#Actor<"), "{}", monitor());
}

/// BT-5890 (replaces BT-3915's "a dependency's own `Comparable` shadows the
/// stdlib's"): a path dependency that declares a protocol named like a stdlib
/// protocol fails the consumer's `run` build, and nothing runs.
#[test]
fn dependency_declaring_a_stdlib_protocol_name_fails_the_build_bt_5890() {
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
         \x20\x20< other -> Boolean\n",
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
         \x20\x20class run => Program exit: 42\n",
    )
    .unwrap();

    cli_common::beamtalk_run()
        .current_dir(&consumer)
        .args(["Main", "run"])
        .assert()
        .failure()
        .code(predicates::prelude::predicate::ne(42))
        .stderr(contains("`Comparable` is a stdlib"));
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
            .stderr(contains("DnuActor has no `noSuchThing`."))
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

/// BT-6159: a node the CLI starts finds its install's `beamtalk-exec` helper
/// without help from `PATH`, so `Subprocess open:` starts a real program.
///
/// The project sits in a temp dir (no Cargo project root above it, so the
/// dev-tree lookup finds nothing), `PATH` holds no directory with the helper
/// and no `BEAMTALK_EXEC_PORT_BIN` is set: the only way left to the helper is
/// the path the CLI hands the node. Before the fix this raised
/// `exec_not_found`; on Windows that is every `Subprocess open:`.
#[test]
fn run_subprocess_open_finds_the_installed_helper_without_path_bt_6159() {
    let project = cli_common::fixture_project();
    let (beamtalk, bundle) = cli_common::beamtalk_under_test();
    let helper_dir = beamtalk.parent().expect("beamtalk has a directory");
    let helper = helper_dir.join(format!("beamtalk-exec{}", std::env::consts::EXE_SUFFIX));
    assert!(
        helper.is_file(),
        "the helper must sit beside beamtalk, as in a release bundle: {helper:?}"
    );
    // A real program: the `beamtalk` binary itself, by absolute path.
    let program = beamtalk.to_string_lossy().replace('\\', "/");
    std::fs::write(
        project.path().join("src/Spawner.bt"),
        format!(
            "// Copyright 2026 James Casey\n\
             // SPDX-License-Identifier: Apache-2.0\n\
             \n\
             Object subclass: Spawner\n\
             \n\
             \x20\x20class go =>\n\
             \x20\x20\x20\x20agent := (Subprocess open: \"{program}\" args: #(\"--version\")) unwrap.\n\
             \x20\x20\x20\x20line := agent readLine.\n\
             \x20\x20\x20\x20Console printLine: \"spawned: \" ++ (line ifNil: [\"\"])\n"
        ),
    )
    .unwrap();

    // `PATH` without any directory that holds the helper.
    let path = std::env::var_os("PATH").unwrap_or_default();
    let (hidden, mut kept): (Vec<_>, Vec<_>) = std::env::split_paths(&path)
        .partition(|dir| dir.join(helper.file_name().unwrap()).is_file());
    // A machine that installed beamtalk into a shared bin (`/usr/local/bin`)
    // keeps `erl` there too, and the node needs it: link the Erlang tools
    // into a shim directory that holds no helper.
    let shim = tempfile::tempdir().expect("shim dir");
    #[cfg(unix)]
    for tool in ["erl", "erlc", "escript", "epmd"] {
        if let Some(found) = hidden.iter().map(|d| d.join(tool)).find(|p| p.exists()) {
            std::os::unix::fs::symlink(found, shim.path().join(tool)).expect("link tool");
        }
    }
    let _ = &hidden;
    kept.push(shim.path().to_path_buf());
    let path = std::env::join_paths(kept).expect("join PATH");

    // The dev build runs with the usual pins; a bundle with none of them.
    let mut cmd = assert_cmd::Command::new(&beamtalk);
    if !bundle {
        cli_common::require_built_stdlib();
        cmd.envs(cli_common::test_env());
    }
    cmd.env_remove("RUST_LOG")
        .current_dir(project.path())
        .env("PATH", path)
        .env_remove("BEAMTALK_EXEC_PORT_BIN")
        .args(["run", "Spawner", "go"])
        .assert()
        .success()
        .stdout(contains("spawned: beamtalk"));
}

/// BT-6569: program arguments reach a `main:` entry as `String`, not a bare
/// `Binary`, so `args first ++ "/x"` works.
#[test]
fn run_main_entry_arguments_are_strings_bt_6569() {
    let project = cli_common::fixture_project();
    write_run_fixture(
        project.path(),
        "ArgsMain",
        "Object subclass: ArgsMain\n\n  class main: args :: List(String) -> Nil =>\n    Console printLine: args first class printString\n    Console printLine: args first ++ \"/x\"\n",
    );

    cli_common::beamtalk_run()
        .current_dir(project.path())
        .args(["ArgsMain", "main:", "alice"])
        .assert()
        .success()
        .stdout(contains("String"))
        .stdout(contains("alice/x"));
}

/// BT-6585: `beamtalk run` boots a UTF-8 `standard_io`, so non-ASCII text is
/// UTF-8 bytes on stdout and stderr, and a piped-in `café` reads back as the
/// same String. Piped, not a terminal: the default there is latin1, where `é`
/// is the single byte `0xE9`.
#[test]
fn run_console_io_is_utf8_when_piped_bt_6585() {
    let project = cli_common::fixture_project();
    write_run_fixture(
        project.path(),
        "Utf8Probe",
        "Object subclass: Utf8Probe\n\
         \n\
         \x20\x20class main: args =>\n\
         \x20\x20\x20\x20Console printLine: \"café\"\n\
         \x20\x20\x20\x20Console printLine: args first\n\
         \x20\x20\x20\x20Console errorLine: \"café\"\n\
         \x20\x20\x20\x20line := Console readLine.\n\
         \x20\x20\x20\x20Console printLine: line size printString\n\
         \x20\x20\x20\x20Console printLine: line\n",
    );

    let out = cli_common::beamtalk_run()
        .current_dir(project.path())
        .args(["Utf8Probe", "main:", "café"])
        .write_stdin("café\n")
        .assert()
        .success()
        .get_output()
        .clone();

    let cafe = b"caf\xc3\xa9\n";
    // stdout: literal, argument, then (length 4, so decoded) the piped line.
    let mut expected = Vec::new();
    expected.extend_from_slice(cafe);
    expected.extend_from_slice(cafe);
    expected.extend_from_slice(b"4\n");
    expected.extend_from_slice(cafe);
    assert_eq!(out.stdout, expected, "stdout bytes: {:?}", out.stdout);
    assert!(
        out.stderr.windows(cafe.len()).any(|w| w == cafe),
        "stderr lacks UTF-8 café: {:?}",
        String::from_utf8_lossy(&out.stderr)
    );
}

/// BT-6597: `Console writeBytes:` is the byte path. Bytes 1-255 reach a
/// pipe unchanged, in order with surrounding text, whereas the same bytes
/// through `print:` would be read as (invalid) UTF-8.
#[test]
fn run_console_write_bytes_reaches_pipe_unchanged_bt_6597() {
    let project = cli_common::fixture_project();
    write_run_fixture(
        project.path(),
        "ByteProbe",
        "Object subclass: ByteProbe\n\
         \n\
         \x20\x20class main: args =>\n\
         \x20\x20\x20\x20Console print: \"caf\u{e9}|\"\n\
         \x20\x20\x20\x20Console writeBytes: (Binary fromBytes: ((1 to: 255) collect: [:i | i]))\n\
         \x20\x20\x20\x20Console print: \"|caf\u{e9}\"\n",
    );

    let out = cli_common::beamtalk_run()
        .current_dir(project.path())
        .args(["ByteProbe", "main:", "x"])
        .assert()
        .success()
        .get_output()
        .clone();

    let mut expected = b"caf\xc3\xa9|".to_vec();
    expected.extend((1u8..=255).collect::<Vec<u8>>());
    expected.extend_from_slice(b"|caf\xc3\xa9");
    assert_eq!(out.stdout, expected, "stdout bytes: {:?}", out.stdout);
}

/// BT-6630: `Console readAll` answers the rest of a multi-megabyte stdin as
/// one `String`, after a `readLine` has taken the first line. The program
/// echoes the class, the size and the text, and the test checks every byte.
///
/// Timing note (not a gate): on a 5 MB input `readAll` reads in about 60 ms
/// where a `readLine` loop over the same io server takes about 340 ms.
#[test]
fn run_console_read_all_answers_the_rest_of_stdin_bt_6630() {
    let project = cli_common::fixture_project();
    write_run_fixture(
        project.path(),
        "ReadAllProbe",
        "Object subclass: ReadAllProbe\n\
         \n\
         \x20\x20class main: args =>\n\
         \x20\x20\x20\x20header := Console readLine.\n\
         \x20\x20\x20\x20rest := Console readAll.\n\
         \x20\x20\x20\x20Console printLine: header\n\
         \x20\x20\x20\x20Console printLine: rest class printString\n\
         \x20\x20\x20\x20Console printLine: rest size printString\n\
         \x20\x20\x20\x20Console print: rest\n\
         \x20\x20\x20\x20Console printLine: Console readAll size printString\n",
    );

    // ~4 MB over 80,000 lines, with a two-byte character on every line so a
    // chunk boundary inside a character would show.
    let mut body = String::new();
    for i in 0..80_000 {
        use std::fmt::Write as _;
        writeln!(body, "{i:06} ACGTACGTACGTACGTACGTACGTACGTACGTACGTACGT café").unwrap();
    }
    let input = format!(">header\n{body}");

    let out = cli_common::beamtalk_run()
        .current_dir(project.path())
        .args(["ReadAllProbe", "main:", "x"])
        .write_stdin(input)
        .assert()
        .success()
        .get_output()
        .clone();

    // The second `readAll` is at end of input, so it answers "" (size 0).
    let expected = format!(">header\nString\n{}\n{body}0\n", body.chars().count());
    assert!(
        out.stdout == expected.as_bytes(),
        "stdout ({} bytes) differs from expected ({} bytes); head: {:?}",
        out.stdout.len(),
        expected.len(),
        String::from_utf8_lossy(&out.stdout[..out.stdout.len().min(200)])
    );
}

/// BT-6631: `Console linesDo:` answers every line of a multi-megabyte stdin, a
/// pipe (read line by line) and a redirected file (read in large chunks) alike,
/// and a block that leaves early with `^` loses none of the input read ahead:
/// `readLine`, a second `linesDo:` and `readAll` go on with the next line.
#[test]
fn run_console_lines_do_and_early_exit_keep_all_of_stdin_bt_6631() {
    let project = cli_common::fixture_project();
    write_run_fixture(
        project.path(),
        "LinesDoProbe",
        "Object subclass: LinesDoProbe\n\
         \n\
         \x20\x20class upTo: last :: String -> String =>\n\
         \x20\x20\x20\x20Console linesDo: [:line | line =:= last ifTrue: [^line]]\n\
         \x20\x20\x20\x20\"none\"\n\
         \n\
         \x20\x20class main: args =>\n\
         \x20\x20\x20\x20Console printLine: (LinesDoProbe upTo: \"stop\")\n\
         \x20\x20\x20\x20Console printLine: Console readLine\n\
         \x20\x20\x20\x20Console printLine: (LinesDoProbe upTo: \"stop\")\n\
         \x20\x20\x20\x20Console print: Console readAll\n\
         \x20\x20\x20\x20Console linesDo: [:line | Console printLine: \"unexpected {line}\"]\n",
    );

    // Over 2 MB before the second `stop`, so it lies chunks after the first.
    let mut body = String::new();
    for i in 0..45_000 {
        use std::fmt::Write as _;
        writeln!(body, "{i:06} ACGTACGTACGTACGTACGTACGTACGTACGTACGTACGT café").unwrap();
    }
    let rest = "rest é\r\nno newline";
    let input = format!("a\r\nstop\r\nnext\n{body}stop\n{rest}");

    let file = project.path().join("input.txt");
    std::fs::write(&file, &input).expect("write input");
    let expected = format!("stop\nnext\nstop\n{rest}");

    let piped = cli_common::beamtalk_run()
        .current_dir(project.path())
        .args(["LinesDoProbe", "main:", "x"])
        .write_stdin(input)
        .assert()
        .success()
        .get_output()
        .clone();
    assert_eq!(String::from_utf8_lossy(&piped.stdout), expected);

    let redirected = cli_common::beamtalk_run_std()
        .current_dir(project.path())
        .args(["LinesDoProbe", "main:", "x"])
        .stdin(std::fs::File::open(&file).expect("open input"))
        .output()
        .expect("run beamtalk");
    assert!(redirected.status.success(), "{redirected:?}");
    assert_eq!(String::from_utf8_lossy(&redirected.stdout), expected);
}

/// BT-6643: `File open: "/dev/stdin" do: [:h | h lines do: …]` answers each
/// line as it arrives on a pipe, not all of them at end of input. The reader
/// hands each line to an actor that sends to a not-yet-loaded class
/// (`Helper twice:`), the shape that first looked like a code-loading stall.
/// The test writes one line, waits for both of its outputs, and only then
/// writes the next, so a reader that waits for end of input never answers.
/// Linux only: elsewhere `File` keeps reading a pipe to end of input (see
/// `beamtalk_file_stream_reader:wants_stream_reader/1`).
#[cfg(target_os = "linux")]
#[test]
fn run_file_lines_of_piped_stdin_arrive_before_end_of_input_bt_6643() {
    let project = cli_common::fixture_project();
    write_run_fixture(
        project.path(),
        "Helper",
        "Value subclass: Helper\n\
         \x20\x20class twice: s :: String -> String => s ++ s\n",
    );
    write_run_fixture(
        project.path(),
        "Registry",
        "Server subclass: Registry\n\
         \x20\x20state: n :: Integer = 0\n\
         \x20\x20receive: line :: String -> Nil =>\n\
         \x20\x20\x20\x20Console printLine: \"got {line}\"\n\
         \x20\x20\x20\x20Console printLine: \"h {Helper twice: line}\"\n\
         \x20\x20\x20\x20nil\n\
         \x20\x20class serve: r :: Registry -> Nil =>\n\
         \x20\x20\x20\x20File open: \"/dev/stdin\" do: [:h :: FileHandle | h lines do: [:line :: String | r receive: line!]]\n\
         \x20\x20\x20\x20nil\n\
         \x20\x20class demo -> Object => Registry serve: Registry spawn\n",
    );

    converse_over_open_stdin(
        project.path(),
        &["Registry", "demo"],
        &[("a\n", &["got a", "h aa"]), ("b\n", &["got b", "h bb"])],
    );
}

/// BT-6631: `Console linesDo:` on a pipe runs its block with each line as it
/// arrives (`tail -f log | program`), not once a chunk is full or the pipe closes.
#[test]
fn run_console_lines_do_on_an_open_pipe_answers_each_line_bt_6631() {
    let project = cli_common::fixture_project();
    write_run_fixture(
        project.path(),
        "LivePipeProbe",
        "Object subclass: LivePipeProbe\n\
         \x20\x20class demo -> Nil =>\n\
         \x20\x20\x20\x20Console linesDo: [:line | Console printLine: \"got {line}\"]\n",
    );
    converse_over_open_stdin(
        project.path(),
        &["LivePipeProbe", "demo"],
        &[("a\n", &["got a"]), ("b\n", &["got b"])],
    );
}

/// Run `beamtalk run args` and hold a conversation over its stdin, a pipe that
/// stays open: write each line, then wait for its outputs before the next line. A
/// program that waits for more input than that never answers.
fn converse_over_open_stdin(
    project: &std::path::Path,
    args: &[&str],
    exchanges: &[(&str, &[&str])],
) {
    use std::io::{BufRead as _, BufReader, Write as _};
    use std::process::Stdio;
    use std::sync::mpsc;
    use std::time::Duration;

    let mut child = cli_common::beamtalk_run_std()
        .current_dir(project)
        .args(args)
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::null())
        .spawn()
        .expect("spawn beamtalk run");
    let mut stdin = child.stdin.take().expect("piped stdin");
    let stdout = child.stdout.take().expect("piped stdout");
    let (tx, rx) = mpsc::channel();
    std::thread::spawn(move || {
        for line in BufReader::new(stdout).lines().map_while(Result::ok) {
            if tx.send(line).is_err() {
                return;
            }
        }
    });

    let mut seen = Vec::new();
    let mut expect = |want: &str, limit: Duration, child: &mut std::process::Child| match rx
        .recv_timeout(limit)
    {
        Ok(line) => {
            seen.push(line.clone());
            if line != want {
                let _ = child.kill();
                panic!("expected {want:?}, got {line:?}; saw {seen:?}");
            }
        }
        Err(e) => {
            let _ = child.kill();
            panic!("no {want:?} within {limit:?} ({e}) while stdin stays open; saw {seen:?}");
        }
    };

    // The first wait covers the build as well as the read.
    let mut limit = Duration::from_mins(1);
    for (line, outputs) in exchanges {
        stdin.write_all(line.as_bytes()).expect("write a line");
        stdin.flush().expect("flush a line");
        for want in *outputs {
            expect(want, limit, &mut child);
            limit = Duration::from_secs(15);
        }
    }
    drop(stdin);
    let status = child.wait().expect("wait for beamtalk run");
    assert!(status.success(), "beamtalk run exited with {status}");
}

/// A service whose root supervisor (`SmokeSup`) runs `$BOOT_MODE` while it starts. Its
/// `initialize` adds a line to `initialized.txt`.
pub(crate) fn startup_failure_fixture_project() -> tempfile::TempDir {
    let project = application_fixture_project();
    write_run_fixture(
        project.path(),
        "SmokeSup",
        r#"Supervisor subclass: SmokeSup

  childSpecs =>
    mode := (System getEnv: "BOOT_MODE") ifNil: ["start"]
    mode =:= "exit" ifTrue: [
      Logger error: "BOOT_SETTING is not set"
      Program exit: 3
    ]
    mode =:= "exit0" ifTrue: [Program exit: 0]
    mode =:= "crash" ifTrue: [self error: "BOOT_SETTING is broken"]
    mode =:= "halt" ifTrue: [Erlang erlang halt: 3]
    mode =:= "wait" ifTrue: [[File exists: "go"] whileFalse: [Timer sleep: 50]]
    mode =:= "child exit" ifTrue: [^#(BootFirst, BootQuitter)]
    mode =:= "initialize exit" ifTrue: [^#(BootFirst)]
    mode =:= "message exit" ifTrue: [^#(BootFirst)]
    mode =:= "nested exit" ifTrue: [^#(NestedSup)]
    mode =:= "step exit" ifTrue: [^#(BootStepper)]
    #()

  initialize =>
    mode := (System getEnv: "BOOT_MODE") ifNil: ["start"]
    mode =:= "initialize exit" ifTrue: [Program exit: 7]
    mode =:= "message exit" ifTrue: [BootSpawner spawn quitter]
    mode =:= "step exit" ifTrue: [[true] whileTrue: [Timer sleep: 50]]
    mode =:= "initialize crash" ifTrue: [self error: "BOOT_WIRING is broken"]
    (File appendAll: "initialized.txt" contents: "children: {self count}\n") unwrap
"#,
    );
    write_run_fixture(
        project.path(),
        "NestedSup",
        "Supervisor subclass: NestedSup\n\n  childSpecs => #(BootQuitter)\n",
    );
    write_run_fixture(
        project.path(),
        "BootFirst",
        r#"Actor subclass: BootFirst

  terminate: reason =>
    (File appendAll: "terminated.txt" contents: "terminated\n") unwrap
"#,
    );
    write_run_fixture(
        project.path(),
        "BootStepper",
        "Actor subclass: BootStepper\n\n  initialize => self continueWith: #go\n\n  go => BootQuitter spawn\n",
    );
    write_run_fixture(
        project.path(),
        "BootSpawner",
        "Actor subclass: BootSpawner\n\n  quitter => BootQuitter spawn\n",
    );
    write_run_fixture(
        project.path(),
        "BootQuitter",
        "Actor subclass: BootQuitter\n\n  initialize => Program exit: 6\n",
    );
    write_run_fixture(
        project.path(),
        "Quitter",
        "Actor subclass: Quitter\n\n  quit => Program exit: 5\n",
    );
    write_run_fixture(
        project.path(),
        "Poke",
        "Object subclass: Poke\n\n  class leave => Program exit: 4\n\n  class actor => Quitter spawn quit\n",
    );
    project
}

/// A child that ran when a `Program exit:` ended the start got its `terminate:` (BT-7406).
pub(crate) fn assert_boot_first_terminated(project: &std::path::Path, mode: &str) {
    let log = project.join("terminated.txt");
    let expected = if ["child exit", "initialize exit", "message exit"].contains(&mode) {
        "terminated\n"
    } else {
        ""
    };
    assert_eq!(
        std::fs::read_to_string(&log).unwrap_or_default(),
        expected,
        "`{mode}`"
    );
    let _ = std::fs::remove_file(&log);
}

/// BT-6761: `beamtalk run .` says why the node ended during startup and takes
/// over the status of a `Program exit:`; once the service runs, a
/// `Program exit:` does not end it.
#[test]
#[ignore = "requires beamtalk binary and erlang runtime (boots a live workspace, slow)"]
fn run_service_mode_reports_why_the_start_ended_bt_6761() {
    let project = startup_failure_fixture_project();
    let _guard = WorkspaceStopGuard {
        project_dir: project.path().to_path_buf(),
        name: None,
    };
    let run = |mode: &str| {
        cli_common::beamtalk_run()
            .current_dir(project.path())
            .env("BOOT_MODE", mode)
            .arg(".")
            .assert()
    };

    run("exit")
        .code(3)
        .stderr(contains("exited with status 3 during startup"))
        .stderr(contains("BOOT_SETTING is not set"))
        .stderr(contains("startup.log"))
        .stderr(contains("badmatch").not())
        .stderr(contains("To open the project without it: beamtalk repl"));
    run("exit0")
        .success()
        .stderr(contains("exited with status 0 during startup"))
        .stderr(contains("Started").not());
    run("crash")
        .code(1)
        .stderr(contains("crashed during startup"))
        .stderr(contains("BOOT_SETTING is broken"))
        // An earlier start's messages are not repeated.
        .stderr(contains("BOOT_SETTING is not set").not())
        .stderr(contains("erl_eval").not())
        .stderr(contains("supervisor").not());
    run("halt")
        .code(1)
        .stderr(contains("ended during startup"))
        .stderr(contains("startup.log"));

    // BT-7406: from an actor's `initialize`, and from the root's.
    for (mode, status) in [
        ("child exit", 6),
        ("nested exit", 6),
        ("initialize exit", 7),
        // An actor spawned by a message that the root's `initialize` waits for.
        ("message exit", 6),
    ] {
        run(mode).code(status).stderr(contains(format!(
            "exited with status {status} during startup"
        )));
        assert_boot_first_terminated(project.path(), mode);
    }
    run("initialize crash")
        .code(1)
        .stderr(contains("crashed during startup"))
        .stderr(contains("BOOT_WIRING is broken"));
    let initialized = project.path().join("initialized.txt");
    assert!(!initialized.exists(), "a start that failed ran on");

    run("start")
        .success()
        .stderr(contains("Started"))
        .stderr(contains("startup").not());
    assert_eq!(
        std::fs::read_to_string(&initialized).expect("the root's `initialize` ran"),
        "children: 0\n"
    );
    cli_common::beamtalk_run()
        .current_dir(project.path())
        .args(["Poke", "leave", "--connect"])
        .assert()
        .code(4);
    cli_common::beamtalk_run()
        .current_dir(project.path())
        .args(["Poke", "actor", "--connect"])
        .assert()
        .failure();
    run("start").success().stderr(contains("already running"));
}

/// BT-7373: `workspace start` opens the project when its application fails to start, or
/// ends the node, and says why. Its code works, the application can start later, and a
/// variable of the shell gets into the workspace only by name.
#[test]
#[ignore = "requires beamtalk binary and erlang runtime (boots a live workspace, slow)"]
fn a_project_opens_without_its_application_bt_7373() {
    let project = startup_failure_fixture_project();
    let _guard = WorkspaceStopGuard {
        project_dir: project.path().to_path_buf(),
        name: None,
    };
    let beamtalk = |mode: &str, args: &[&str]| {
        cli_common::beamtalk()
            .current_dir(project.path())
            .env("BOOT_MODE", mode)
            .args(args)
            .assert()
    };
    let start = ["workspace", "start", "--env", "BOOT_MODE"];

    beamtalk("crash", &start)
        .success()
        .stdout(contains("isn't running: BOOT_SETTING is broken"))
        .stdout(contains("startup.log"));
    beamtalk("", &["workspace", "status"])
        .success()
        .stdout(contains("not running: BOOT_SETTING is broken"));
    // An agent gets its tools, and hears of it once.
    let mut mcp = McpClient::start(project.path());
    mcp.initialize("bt-7373");
    let text = mcp.evaluate("1 + 1");
    assert!(
        text.starts_with('2') && text.contains("application isn't running: BOOT_SETTING is broken"),
        "{text}"
    );
    assert_eq!(mcp.evaluate("1 + 1").trim(), "2");
    mcp.close_and_expect_eof(std::time::Duration::from_secs(30));
    beamtalk("", &["run", "Poke", "leave", "--connect"]).code(4);
    // It fails here as in a workspace of its own, but the workspace goes on.
    beamtalk("", &["run", "."])
        .code(1)
        .stderr(contains("BOOT_SETTING is broken"));
    beamtalk("start", &start)
        .success()
        .stdout(contains("already running on port"))
        .stdout(contains("runs now."))
        .stdout(contains("isn't running").not());
    beamtalk("", &["run", "."])
        .success()
        .stderr(contains("already running"));
    beamtalk("", &["workspace", "stop"]).success();

    beamtalk("halt", &start)
        .success()
        .stdout(contains("It ended the whole workspace while it started."));
    beamtalk("", &["workspace", "stop"]).success();

    // Without `--env` the workspace doesn't get BOOT_MODE, so this one would start.
    beamtalk("crash", &["workspace", "start", "--no-application"])
        .success()
        .stdout(contains("isn't running, as you asked."));
}

/// BT-7373: while one start waits, another command says so and doesn't wait too.
#[test]
#[ignore = "requires beamtalk binary and erlang runtime (boots a live workspace, slow)"]
fn a_second_start_does_not_wait_for_the_first_bt_7373() {
    use std::time::{Duration, Instant};

    let project = startup_failure_fixture_project();
    let _guard = WorkspaceStopGuard {
        project_dir: project.path().to_path_buf(),
        name: None,
    };
    let beamtalk = |args: &[&str]| {
        let mut command = cli_common::beamtalk();
        command
            .current_dir(project.path())
            .env("BOOT_MODE", "wait")
            .args(args);
        command
    };
    let start = ["workspace", "start", "--env", "BOOT_MODE"];
    beamtalk(&["workspace", "start", "--no-application"])
        .assert()
        .success();

    std::thread::scope(|scope| {
        let first = scope.spawn(|| beamtalk(&start).output().expect("start it"));
        let deadline = Instant::now() + Duration::from_mins(1);
        let is_starting = || {
            let status = beamtalk(&["workspace", "status"]).output().expect("ask");
            String::from_utf8_lossy(&status.stdout).contains("App:       starting")
        };
        while !is_starting() {
            // Else the first one would wait for ever.
            if Instant::now() > deadline {
                std::fs::write(project.path().join("go"), "").unwrap();
                panic!("the application never began to start");
            }
        }
        let second = beamtalk(&start).output().expect("start it again");
        let run = beamtalk(&["run", "."]).output().expect("run it");
        std::fs::write(project.path().join("go"), "").unwrap();
        let said = String::from_utf8_lossy(&second.stdout).into_owned();
        assert!(said.contains("still starting"), "{said}");
        let said = String::from_utf8_lossy(&run.stderr).into_owned();
        assert!(said.contains("still starting"), "{said}");
        assert_eq!(run.status.code(), Some(1));
        let first = first.join().unwrap();
        let said = String::from_utf8_lossy(&first.stdout).into_owned();
        assert!(said.contains("runs now."), "{said}");
    });
}

/// BT-6929: output queued to a child program that stopped reading its input does not
/// hold up the end of a script, however it ends. The script exits with its own status,
/// and a reader of its result that is slow gets all of it.
#[cfg(unix)]
#[test]
fn run_ends_although_a_child_does_not_read_bt_6929() {
    use std::io::Read;

    let project = cli_common::fixture_project();
    std::fs::create_dir_all(project.path().join("native")).unwrap();
    std::fs::write(
        project.path().join("native/stuck_child.erl"),
        "%% Copyright 2026 James Casey\n\
         %% SPDX-License-Identifier: Apache-2.0\n\
         -module(stuck_child).\n\
         -export([start/0, terminate/0]).\n\
         terminate() ->\n\
         \x20   os:cmd(\"kill -TERM \" ++ os:getpid()),\n\
         \x20   receive after infinity -> ok end.\n\
         start() ->\n\
         \x20   Self = self(),\n\
         \x20   spawn(fun() ->\n\
         \x20       Port = open_port({spawn_executable, \"/bin/sh\"},\n\
         \x20           [{args, [\"-c\", \"exec sleep 100\"]}]),\n\
         \x20       {os_pid, Pid} = erlang:port_info(Port, os_pid),\n\
         \x20       true = port_command(Port, binary:copy(<<\"x\">>, 1000000)),\n\
         \x20       Self ! {started, Pid},\n\
         \x20       receive stop -> ok end\n\
         \x20   end),\n\
         \x20   receive {started, Pid} -> Pid end.\n",
    )
    .unwrap();
    write_run_fixture(
        project.path(),
        "Stuck",
        "Object subclass: Stuck\n\
         \n\
         \x20\x20class child => Console printLine: (Erlang stuck_child) start printString\n\
         \x20\x20class returns => self child\n\
         \x20\x20class exits => self child. Program exit: 3\n\
         \x20\x20class terminated => self child. Erlang stuck_child terminate\n\
         \x20\x20class halts =>\n\
         \x20\x20\x20\x20self child\n\
         \x20\x20\x20\x20line := \"0123456789\" repeat: 1000\n\
         \x20\x20\x20\x201 to: 1000 do: [:_i | Console print: line]\n\
         \x20\x20\x20\x20System halt: 4\n",
    );
    cli_common::beamtalk()
        .current_dir(project.path())
        .arg("build")
        .assert()
        .success();

    // At once, since each waits five seconds for its child. The last one's output is
    // read only after the others have ended.
    let runs = [
        ("returns", 0, 0),
        ("exits", 3, 0),
        ("terminated", 0, 0),
        ("halts", 4, 10_000_000),
    ]
    .map(|(selector, status, printed)| {
        let run = cli_common::beamtalk_run_std()
            .current_dir(project.path())
            .args(["Stuck", selector])
            .stdout(std::process::Stdio::piped())
            .spawn()
            .expect("start");
        (selector, status, printed, run)
    });
    for (selector, status, printed, mut run) in runs {
        let mut output = Vec::new();
        let mut stdout = run.stdout.take().expect("stdout");
        stdout.read_to_end(&mut output).expect("read");
        let ended = run.wait().expect("wait");
        let first = output.iter().position(|b| *b == b'\n').expect("a line");
        let child = String::from_utf8_lossy(&output[..first]).into_owned();
        let killed = std::process::Command::new("kill").arg(&child).status();
        assert!(
            killed.is_ok_and(|status| status.success()),
            "{selector} ended only after its child did"
        );
        assert_eq!(ended.code(), Some(status), "{selector}");
        assert_eq!(output.len() - first - 1, printed, "{selector}");
    }
}
