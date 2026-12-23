// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Program arguments, environment variables and file names are UTF-8 whatever
//! the locale (BT-6926): containers, cron and ssh commands often have none, and
//! Erlang then takes each byte for a Latin-1 character unless told otherwise.
//!
//! One probe program goes through each entry point, once with `LC_ALL=C` and
//! once with a UTF-8 locale, and must print the same bytes and create the same
//! file.
//!
//! Unix-only: `LC_ALL` decides nothing on Windows, where OTP takes these as
//! Unicode by default.

#![cfg(unix)]

use crate::cli_common;
use crate::cli_escript::erlang_bin;
use crate::cli_release;

use std::ffi::{OsStr, OsString};
use std::os::unix::ffi::{OsStrExt, OsStringExt};
use std::path::{Path, PathBuf};
use std::process::{Command, Output};
use std::time::Duration;

const LOCALES: [&str; 2] = ["C", "C.UTF-8"];
const LIMIT: Duration = Duration::from_secs(100);

/// `é` is a Latin-1 character too; the emoji is not.
const TEXT: &str = "é😀";

struct ProbeProject {
    root: PathBuf,
    _temp: tempfile::TempDir,
}

impl ProbeProject {
    fn path(&self) -> &Path {
        &self.root
    }
}

/// A project whose `Cli probe:` prints a text and its size, prints `$BT_TEXT`,
/// writes a file named after the text into `$BT_DIR` and prints that
/// directory's entries. `Cli report:` answers the same facts as a value.
///
/// The project's own directory has a non-ASCII name: nodes get its path in
/// their boot code and as their current directory.
fn probe_project() -> ProbeProject {
    let temp = tempfile::tempdir().expect("tempdir");
    let project = ProbeProject {
        root: temp.path().join("café-日本"),
        _temp: temp,
    };
    let files = [
        (
            "beamtalk.toml",
            "[package]\nname = \"probe\"\nversion = \"0.1.0\"\n\n\
             [application]\nsupervisor = \"ProbeSup\"\n",
        ),
        (
            "src/ProbeSup.bt",
            "Supervisor subclass: ProbeSup\n\n  childSpecs => #()\n",
        ),
        (
            "src/Cli.bt",
            "Object subclass: Cli\n\n  \
             class main: args => self probe: args first\n\n  \
             class probe: text =>\n    \
             Console printLine: text\n    \
             Console printLine: text size printString\n    \
             Console printLine: (System getEnv: \"BT_TEXT\")\n    \
             dir := System getEnv: \"BT_DIR\"\n    \
             (File writeAll: dir ++ \"/\" ++ text contents: \"x\") unwrap\n    \
             (File listDirectory: dir) unwrap do: [:name | Console printLine: name]\n\n  \
             class report: args =>\n    \
             dir := System getEnv: \"BT_DIR\"\n    \
             (File writeAll: dir ++ \"/\" ++ args first contents: \"x\") unwrap\n    \
             #(args first size, System getEnv: \"BT_TEXT\", (File listDirectory: dir) unwrap)\n",
        ),
        (
            "test/ProbeTest.bt",
            "TestCase subclass: ProbeTest\n\n  \
             testProbe =>\n    \
             Cli probe: \"é😀\"\n    \
             self assert: (System getEnv: \"BT_TEXT\") equals: \"é😀\"\n",
        ),
    ];
    for (path, content) in files {
        let path = project.path().join(path);
        std::fs::create_dir_all(path.parent().expect("parent")).expect("mkdir");
        std::fs::write(path, content).expect("write file");
    }
    project
}

fn beamtalk(project: &Path, args: &[&str]) -> Command {
    cli_common::require_built_stdlib();
    let mut cmd = cli_common::beamtalk_std();
    cmd.current_dir(project).args(args);
    cmd
}

fn output(cmd: Command, what: &str) -> Output {
    cli_common::output_within(cmd, LIMIT).unwrap_or_else(|e| panic!("{what}: {e}"))
}

fn build(project: &Path, args: &[&str]) {
    let out = output(beamtalk(project, args), "build");
    assert!(out.status.success(), "{args:?} failed: {out:?}");
}

/// The project's escript, run with `args`.
fn escript(project: &Path) -> PathBuf {
    build(
        project,
        &["build", "--escript", "--entry", "Cli main:", "-o", "out"],
    );
    project.join("out")
}

/// The launcher of the project's release.
fn release_launcher(project: &Path) -> PathBuf {
    let dist = project.join("dist");
    build(
        project,
        &[
            "release",
            "--no-include-erts",
            "--output",
            dist.to_str().expect("UTF-8"),
        ],
    );
    dist.join("bin/probe")
}

/// What the probe prints for [`TEXT`].
fn probe_output() -> String {
    format!("{TEXT}\n2\n{TEXT}\n{TEXT}\n")
}

/// What `Cli report:` answers for [`TEXT`].
fn report() -> String {
    format!("#(2, \"{TEXT}\", #(\"{TEXT}\"))")
}

/// Run what `command` makes under each locale, and check that it printed
/// `expected` and the name of the file it wrote, byte for byte.
fn assert_text_is_utf8(command: impl Fn() -> Command, expected: &str) {
    for locale in LOCALES {
        let dir = tempfile::tempdir().expect("tempdir");
        let mut cmd = command();
        cmd.env_remove("LANG")
            .env_remove("LC_CTYPE")
            .env("LC_ALL", locale)
            .env("BT_TEXT", TEXT)
            .env("BT_DIR", dir.path());
        let out = output(cmd, locale);
        assert!(out.status.success(), "LC_ALL={locale}: {out:?}");
        let stdout = String::from_utf8(out.stdout)
            .unwrap_or_else(|e| panic!("LC_ALL={locale}: stdout is not UTF-8: {e:?}"));
        assert!(
            stdout.contains(expected),
            "LC_ALL={locale}: expected {expected:?} in:\n{stdout}"
        );
        let names: Vec<OsString> = std::fs::read_dir(dir.path())
            .expect("read dir")
            .map(|e| e.expect("entry").file_name())
            .collect();
        assert_eq!(names, [OsStr::new(TEXT)], "LC_ALL={locale}: file name");
    }
}

/// An argument that is not UTF-8 cannot be a `String`: a clear error, not a
/// crash at boot, and exit 1. An environment variable that is not UTF-8 does
/// not stop the program.
fn assert_bytes_that_are_not_utf8_are_refused(command: impl Fn(&OsStr) -> Command) {
    for locale in LOCALES {
        let dir = tempfile::tempdir().expect("tempdir");
        // Erlang itself: a version manager's `erl` shim may crash on such bytes.
        let path = format!("{}:/usr/bin:/bin", erlang_bin().display());
        let run = |arg: &OsStr| {
            let mut cmd = command(arg);
            cmd.env("PATH", &path)
                .env("LC_ALL", locale)
                .env("BT_TEXT", OsStr::from_bytes(b"a\xffb"))
                .env("BT_DIR", dir.path());
            output(cmd, locale)
        };
        let bad = run(&OsString::from_vec(b"a\xffb".to_vec()));
        let stderr = String::from_utf8_lossy(&bad.stderr);
        assert_eq!(bad.status.code(), Some(1), "LC_ALL={locale}: {stderr}");
        assert!(
            stderr.contains("Program argument is not valid UTF-8"),
            "LC_ALL={locale}: {stderr}"
        );
        // OTP reads such a variable as Latin-1.
        let good = run(OsStr::new("ok"));
        assert!(good.status.success(), "LC_ALL={locale}: {good:?}");
        assert!(
            String::from_utf8_lossy(&good.stdout).contains("ok\n2\naÿb\n"),
            "LC_ALL={locale}: {good:?}"
        );
    }
}

#[test]
fn escript_text_is_utf8_in_any_locale_bt_6926() {
    let project = probe_project();
    let program = escript(project.path());
    let command = |arg: &OsStr| {
        let mut cmd = Command::new(&program);
        cmd.arg(arg);
        cmd
    };
    assert_text_is_utf8(|| command(OsStr::new(TEXT)), &probe_output());
    assert_bytes_that_are_not_utf8_are_refused(command);
}

#[test]
fn release_eval_text_is_utf8_in_any_locale_bt_6926() {
    let project = probe_project();
    let launcher = release_launcher(project.path());
    let command = |arg: &OsStr| {
        let mut entry = OsString::from("Cli main: ");
        entry.push(arg);
        let mut cmd = Command::new(&launcher);
        cmd.arg("eval").arg(entry);
        cmd
    };
    assert_text_is_utf8(|| command(OsStr::new(TEXT)), &probe_output());
    assert_bytes_that_are_not_utf8_are_refused(command);
}

/// The client decodes the argument; the `foreground` node reads the variable
/// and names the file.
#[test]
fn release_rpc_text_is_utf8_in_any_locale_bt_6926() {
    const NAME: &str = "probe";
    let project = probe_project();
    release_launcher(project.path());
    let release = project.path().join("dist");
    for locale in LOCALES {
        let dir = tempfile::tempdir().expect("tempdir");
        let id = std::process::id();
        let node = format!("bt6926_{}_{id}", locale.replace(['.', '-'], ""));
        let cookie = format!("bt6926_cookie_{id}");
        let env = [
            ("LC_ALL", OsStr::new(locale)),
            ("BT_TEXT", OsStr::new(TEXT)),
            ("BT_DIR", dir.path().as_os_str()),
        ];
        let mut foreground = cli_release::spawn_foreground_and_wait_for_ping_with_env(
            &release, NAME, &node, &cookie, &env,
        );
        let rpc = |entry: String| {
            let mut cmd = Command::new(release.join("bin").join(NAME));
            cmd.args(["rpc", &entry])
                .env("LC_ALL", locale)
                .env("RELEASE_NODE", &node)
                .env("RELEASE_COOKIE", &cookie);
            output(cmd, locale)
        };
        // `ping` answers before the release's own classes are loaded (BT-5406).
        let deadline = std::time::Instant::now() + Duration::from_secs(30);
        let out = loop {
            let out = rpc(format!("Cli report: {TEXT}"));
            if out.status.success() || std::time::Instant::now() > deadline {
                break out;
            }
            // sleep: poll interval while the release loads its own classes
            std::thread::sleep(Duration::from_millis(300));
        };
        cli_release::stop_and_wait_for_exit(&mut foreground, &release, NAME, &node, &cookie);
        assert_eq!(
            String::from_utf8_lossy(&out.stdout).trim_end(),
            report(),
            "LC_ALL={locale}: {out:?}"
        );
    }
}

#[test]
fn run_text_is_utf8_in_any_locale_bt_6926() {
    let project = probe_project();
    assert_text_is_utf8(
        || beamtalk(project.path(), &["run", "Cli", "main:", TEXT]),
        &probe_output(),
    );
}

#[test]
fn test_text_is_utf8_in_any_locale_bt_6926() {
    let project = probe_project();
    // `test` keeps a passing test's output; the test asserts the variable.
    assert_text_is_utf8(|| beamtalk(project.path(), &["test"]), "1 passed, 0 failed");
}

/// `repl --foreground`'s own node.
#[test]
fn repl_text_is_utf8_in_any_locale_bt_6926() {
    let project = probe_project();
    let input = project.path().join("input.txt");
    // A session shows values; what `Console` prints goes to the node.
    std::fs::write(&input, format!("Cli report: #(\"{TEXT}\")\n")).expect("write input");
    assert_text_is_utf8(
        || {
            // `output_within` closes stdin, so the shell opens it.
            let mut cmd = Command::new("sh");
            cmd.args(["-c", "exec \"$0\" repl --foreground < input.txt"])
                .arg(cli_common::beamtalk_binary())
                .envs(cli_common::test_env())
                .current_dir(project.path());
            cmd
        },
        &report(),
    );
}

/// A detached workspace: `run .` boots it and starts the project's application
/// in it, `repl` evaluates in it.
#[test]
fn workspace_text_is_utf8_in_any_locale_bt_6926() {
    let project = probe_project();
    for locale in LOCALES {
        let dir = tempfile::tempdir().expect("tempdir");
        let _stop = cli_common::WorkspaceStopGuard {
            project_dir: project.path().to_path_buf(),
            name: None,
        };
        let run = |script: &str| {
            let mut cmd = Command::new("sh");
            cmd.args(["-c", script])
                .arg(cli_common::beamtalk_binary())
                .envs(cli_common::test_env())
                .env("LC_ALL", locale)
                .current_dir(project.path());
            let out = output(cmd, locale);
            assert!(out.status.success(), "LC_ALL={locale}: {out:?}");
            String::from_utf8(out.stdout).expect("UTF-8 output")
        };
        run("exec \"$0\" run .");
        // A detached node gets only some of the caller's variables, so the
        // session sets the two the probe reads.
        let input = format!(
            "System setEnv: \"BT_TEXT\" value: \"{TEXT}\"\n\
             System setEnv: \"BT_DIR\" value: \"{}\"\n\
             Cli report: #(\"{TEXT}\")\n",
            dir.path().display()
        );
        std::fs::write(project.path().join("input.txt"), input).expect("write input");
        let stdout = run("exec \"$0\" repl < input.txt");
        assert!(
            stdout.contains(&report()),
            "LC_ALL={locale}: expected {} in:\n{stdout}",
            report()
        );
    }
}

/// The short-lived `erl` runs that print a path read it back as UTF-8. Here
/// Erlang's own root has a non-ASCII name: `release` copies the ERTS from it,
/// and `generate stubs` finds a module's `.beam` in it.
#[test]
fn erlang_root_with_a_non_ascii_name_in_any_locale_bt_6926() {
    let project = probe_project();
    let temp = tempfile::tempdir().expect("tempdir");
    let root = temp.path().join("érlang-日本");
    let bin = erlang_bin();
    std::os::unix::fs::symlink(bin.parent().expect("root"), &root).expect("link the root");
    for locale in LOCALES {
        for args in [
            &["release", "--force"][..],
            &["generate", "stubs", "queue"][..],
        ] {
            let mut cmd = beamtalk(project.path(), args);
            cmd.env("PATH", format!("{}:/usr/bin:/bin", bin.display()))
                .env("ERL_ROOTDIR", &root)
                .env("LC_ALL", locale);
            let out = output(cmd, locale);
            assert!(out.status.success(), "LC_ALL={locale} {args:?}: {out:?}");
        }
    }
}
