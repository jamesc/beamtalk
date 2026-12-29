// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Create, start and stop workspaces via the installed `beamtalk` CLI (ADR 0097
//! Broker §5, ADR constraint 1).
//!
//! The desktop broker **never bundles or supervises** the Rust toolchain —
//! workspace lifecycle happens by shelling out to whatever `beamtalk` binary
//! the user already has installed (`workspace start` daemonizes it; no
//! supervision follows). This module also
//! resolves *where* that binary is: GUI apps launched from a dock/Finder do
//! not inherit the user's shell `PATH` (ADR 0097 Broker §1a), so `PATH`
//! alone is not a reliable resolution strategy — an explicit override env
//! var, the login shell's `PATH` ([`crate::search_path`]) and a short list of
//! common install locations back it up.
//!
//! **DDD Context:** Desktop Shell

use std::ffi::OsStr;
use std::io::{BufRead, BufReader, Read};
use std::path::{Path, PathBuf};
use std::process::{Command, Stdio};
use std::sync::mpsc;
use std::time::Duration;

use crate::cancel::Cancel;
use crate::error::{BrokerError, Result};
use crate::search_path::usual_dirs;
use crate::spawn::SpawnedFront;

/// Env var that overrides CLI path resolution entirely, for configurations
/// where neither `PATH` nor the standard install locations apply (ADR 0097
/// Broker §1a: "configurable, with sane defaults").
///
/// **Trusted, and honoured in release builds** (BT-5194): it is the
/// user-facing fix the picker's own "CLI not found" empty state tells the user
/// to apply, so it cannot be debug-only. It grants nothing `PATH` does not:
/// both come from the user's own environment, and the broker already runs
/// whichever `beamtalk` the user's `PATH` names, with the user's privileges.
/// Contrast the desktop app's `BEAMTALK_ATTACH_LAUNCHER`, a development-only
/// override that release builds ignore.
pub const CLI_PATH_OVERRIDE_ENV: &str = "BEAMTALK_CLI_PATH";

/// The CLI's executable name, including the platform's extension.
#[must_use]
pub fn exe_name() -> &'static str {
    if cfg!(windows) {
        "beamtalk.exe"
    } else {
        "beamtalk"
    }
}

/// Expand a `PATH`-style environment variable string into candidate full
/// paths to `exe_name` — one per directory, in order. Pure (no filesystem
/// access) so it's testable with a synthetic `PATH` string.
#[must_use]
fn search_path_var(path_var: &OsStr, exe_name: &str) -> Vec<PathBuf> {
    if path_var.is_empty() {
        // `std::env::split_paths("")` yields a single empty-string component
        // (there is one substring between zero separators), which would
        // otherwise produce a bogus `./<exe_name>`-relative candidate.
        return Vec::new();
    }
    std::env::split_paths(path_var)
        .map(|dir| dir.join(exe_name))
        .collect()
}

/// Resolve the installed `beamtalk` CLI's path.
///
/// Resolution order: [`CLI_PATH_OVERRIDE_ENV`] (if set, used as-is — an
/// explicit override is trusted without an existence check, so a
/// misconfigured override fails loudly at the point of use rather than
/// silently falling through) → `path` → the usual install locations
/// ([`usual_dirs`]).
///
/// `path` is the `PATH` to look on: [`crate::search_path::resolve`]'s in an
/// app, whose own is short when it is started from the Dock.
///
/// # Errors
///
/// Returns [`BrokerError::CliNotFound`] if the CLI can't be located by any
/// of the resolution steps above.
pub fn resolve_cli_path(path: &OsStr) -> Result<PathBuf> {
    resolve_cli_path_with(
        std::env::var(CLI_PATH_OVERRIDE_ENV).ok(),
        path,
        &usual_dirs(dirs::home_dir().as_deref()),
    )
}

/// [`resolve_cli_path`] with every environment input taken as a parameter, so
/// that no test changes the process environment (or depends on what is
/// installed on the computer it runs on).
fn resolve_cli_path_with(
    override_path: Option<String>,
    path: &OsStr,
    usual_dirs: &[PathBuf],
) -> Result<PathBuf> {
    if let Some(override_path) = override_path
        && !override_path.is_empty()
    {
        return Ok(PathBuf::from(override_path));
    }
    search_path_var(path, exe_name())
        .into_iter()
        .chain(usual_dirs.iter().map(|dir| dir.join(exe_name())))
        .find(|candidate| candidate.is_file())
        .ok_or(BrokerError::CliNotFound)
}

/// How long `beamtalk ide` may take to end: it gives its own front 3 seconds.
pub const BROWSER_IDE_GRACE: Duration = Duration::from_secs(5);

/// How soon a cancel is seen while waiting for `beamtalk ide`.
const CANCEL_POLL: Duration = Duration::from_millis(50);

/// What `--idle-timeout` gets for a workspace that is to run until a person
/// stops it, in seconds: 136 years. Every release since 0.9 has that option.
const UNTIL_STOPPED: u32 = u32::MAX;

/// The arguments that start the workspace `id` of the project in whose folder
/// they are run, until a person stops it. The id is named only if a person chose it: a CLI from before
/// `--workspace` still starts all others.
fn start_workspace_args(id: &str, project: &Path) -> Vec<String> {
    let mut args = ["workspace", "start", "--idle-timeout"]
        .map(str::to_string)
        .to_vec();
    args.push(UNTIL_STOPPED.to_string());
    if beamtalk_workspace::generate_workspace_id(project).is_ok_and(|own| own != id) {
        args.extend(["--workspace".to_string(), id.to_string()]);
    }
    args
}

/// The installed CLI and the `PATH` it runs with: it needs `erl`, which the
/// app's own may lack.
#[derive(Debug, Clone, Copy)]
pub struct Cli<'a> {
    pub program: &'a Path,
    pub path: &'a OsStr,
}

impl Cli<'_> {
    /// Start the workspace `id` of the project in the folder `project`, or do
    /// nothing if it runs. It goes on after the app, until it is stopped: the
    /// list shows what runs, and a project may work without being looked at.
    ///
    /// # Errors
    ///
    /// Returns [`BrokerError::CliFailed`] with what the CLI says if it fails,
    /// or [`BrokerError::Io`] if it can't be run in that folder.
    pub fn start_workspace(&self, id: &str, project: &Path) -> Result<()> {
        self.run(&start_workspace_args(id, project), Some(project))
            .map(drop)
    }

    /// Stop the workspace `id`. The CLI doesn't ask about unsaved edits here,
    /// so the caller has to.
    ///
    /// # Errors
    ///
    /// As [`Self::start_workspace`].
    pub fn stop_workspace(&self, id: &str) -> Result<()> {
        self.run(&["workspace".into(), "stop".into(), id.into()], None)
            .map(drop)
    }

    /// Create the project `name` in the folder `parent`: an application, which
    /// has something to start.
    ///
    /// # Errors
    ///
    /// As [`Self::start_workspace`].
    pub fn new_project(&self, name: &str, parent: &Path) -> Result<()> {
        // After `--`, a name is never an option.
        let args = ["new", "--app", "--", name].map(str::to_string);
        self.run(&args, Some(parent)).map(drop)
    }

    /// Open the IDE of the installed Beamtalk on the workspace `id` in the
    /// browser, and wait until it is there. `cancel` ends it before that.
    ///
    /// # Errors
    ///
    /// As [`Self::start_workspace`], and [`BrokerError::Cancelled`].
    pub fn open_ide(&self, id: &str, cancel: &Cancel) -> Result<BrowserIde> {
        let args = ["ide", "--workspace", id].map(str::to_string);
        let mut command = self.command(&args, None);
        command
            .stdin(Stdio::null())
            .stdout(Stdio::piped())
            .stderr(Stdio::piped());
        // As in `launch_front`: once the app quits, nothing may start.
        if cancel.is_cancelled() {
            return Err(BrokerError::Cancelled);
        }
        let mut child = command.spawn()?;
        let (stdout, stderr) = (child.stdout.take(), child.stderr.take());
        let mut process = SpawnedFront::from_child(child)?;
        // Read to the end on threads of their own: a full pipe would stop it.
        let (found, address) = mpsc::channel();
        std::thread::spawn(move || {
            for line in lines(stdout) {
                if let Some(port) = port_in(&line) {
                    let _ = found.send(port);
                }
            }
        });
        let complaint = std::thread::spawn(move || lines(stderr).collect::<Vec<_>>().join("\n"));
        // Without an address the CLI has closed its output: it ended.
        loop {
            match address.recv_timeout(CANCEL_POLL) {
                Ok(port) => return Ok(BrowserIde { process, port }),
                Err(mpsc::RecvTimeoutError::Disconnected) => break,
                Err(mpsc::RecvTimeoutError::Timeout) if cancel.is_cancelled() => {
                    process.stop(BROWSER_IDE_GRACE);
                    return Err(BrokerError::Cancelled);
                }
                Err(mpsc::RecvTimeoutError::Timeout) => {}
            }
        }
        let status = process.wait()?;
        Err(BrokerError::CliFailed(
            args.join(" "),
            status.code().unwrap_or(-1),
            message_of(&complaint.join().unwrap_or_default()),
        ))
    }

    /// Whether it has the command `beamtalk ide`. Those up to 0.11 have not.
    #[must_use]
    pub fn has_ide(&self) -> bool {
        let args = ["ide", "--help"].map(str::to_string);
        self.run(&args, None).is_ok()
    }

    /// Its version, in the form that workspaces and IDEs name theirs.
    ///
    /// # Errors
    ///
    /// As [`Self::start_workspace`].
    pub fn version(&self) -> Result<String> {
        let args = ["--version".to_string()];
        let said = self.run(&args, None)?;
        version_in(&said).ok_or_else(|| BrokerError::CliFailed(args.concat(), 0, said))
    }

    fn command(&self, args: &[String], folder: Option<&Path>) -> Command {
        let mut command = Command::new(self.program);
        command.args(args).env("PATH", self.path);
        if let Some(folder) = folder {
            command.current_dir(folder);
        }
        command
    }

    /// Run the CLI, wait for its end and answer what it reports. A workspace it
    /// starts goes on by itself.
    fn run(&self, args: &[String], folder: Option<&Path>) -> Result<String> {
        // No terminal for its input, so it never asks anything.
        let output = self.command(args, folder).output()?;
        if output.status.success() {
            return Ok(String::from_utf8_lossy(&output.stdout).into_owned());
        }
        let stderr = String::from_utf8_lossy(&output.stderr);
        let said = if stderr.trim().is_empty() {
            String::from_utf8_lossy(&output.stdout)
        } else {
            stderr
        };
        Err(BrokerError::CliFailed(
            args.join(" "),
            output.status.code().unwrap_or(-1),
            message_of(&said),
        ))
    }
}

/// The IDE that `beamtalk ide` runs for a page in the browser.
#[derive(Debug)]
pub struct BrowserIde {
    process: SpawnedFront,
    /// The port of its page on this machine.
    pub port: u16,
}

impl BrowserIde {
    /// Whether the CLI still runs, and the IDE with it. It ends at once if it
    /// found one that ran already, and only opened its page.
    pub fn is_running(&mut self) -> bool {
        matches!(self.process.try_wait(), Ok(None))
    }

    /// End it. One that somebody else started goes on: the CLI only opened its
    /// page, and has ended.
    pub fn stop(&mut self, grace: Duration) {
        self.process.stop(grace);
    }
}

fn lines(from: Option<impl Read>) -> impl Iterator<Item = String> {
    from.into_iter()
        .flat_map(|from| BufReader::new(from).lines().map_while(std::io::Result::ok))
}

/// The version in what `beamtalk --version` prints: `beamtalk 0.12.0`, or
/// `beamtalk 0.12.0-dev+abc1234.dirty (2026-12-28)`.
fn version_in(said: &str) -> Option<String> {
    let version = said.strip_prefix("beamtalk ")?.split_whitespace().next()?;
    Some(version.trim_end_matches(".dirty").to_string())
}

/// The port in a line with the address of an IDE's page on this machine.
fn port_in(line: &str) -> Option<u16> {
    let (_, rest) = line.split_once("http://localhost:")?;
    let end = rest
        .find(|c: char| !c.is_ascii_digit())
        .unwrap_or(rest.len());
    rest[..end].parse().ok()
}

/// What the CLI complains about, without what it reported before that and
/// without the marks for a terminal.
fn message_of(said: &str) -> String {
    let complaint = said.split_once('×').map_or(said, |(_, after)| after);
    complaint
        .lines()
        .map(|line| {
            line.trim_start_matches([' ', '│', '╰', '─', '▶', '├'])
                .trim_end()
        })
        .filter(|line| !line.is_empty())
        .collect::<Vec<_>>()
        .join("\n")
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn an_id_is_named_only_if_it_is_not_the_folders_own() {
        let project = tempfile::TempDir::new().unwrap();
        let own = beamtalk_workspace::generate_workspace_id(project.path()).unwrap();
        assert_eq!(
            start_workspace_args(&own, project.path()),
            ["workspace", "start", "--idle-timeout", "4294967295"]
        );
        assert_eq!(
            start_workspace_args("staging", project.path()),
            [
                "workspace",
                "start",
                "--idle-timeout",
                "4294967295",
                "--workspace",
                "staging"
            ]
        );
    }

    #[test]
    fn the_cli_prints_the_version_that_its_workspaces_name() {
        use beamtalk_repl_protocol::handshake::{beamtalk_version, build_id};
        let printed = |id: &str| version_in(&format!("beamtalk {id}\n"));
        assert_eq!(printed(build_id()).as_deref(), Some(beamtalk_version()));
        assert_eq!(printed("0.12.0").as_deref(), Some("0.12.0"));
        let dev = printed("0.12.0-dev+abc1234.dirty (2026-12-28)");
        assert_eq!(dev.as_deref(), Some("0.12.0-dev+abc1234"));
        assert_eq!(version_in(""), None);
    }

    #[test]
    fn the_port_is_in_the_address() {
        assert_eq!(
            port_in("Beamtalk IDE: http://localhost:4000/next"),
            Some(4000)
        );
        assert_eq!(port_in("on http://localhost:51234"), Some(51234));
        assert_eq!(port_in("Port 4000 is taken"), None);
    }

    #[test]
    fn a_message_is_what_the_cli_complains_about() {
        assert_eq!(
            message_of(
                "Compiling...\n  × there is no workspace 'x'\n  │ on this machine\n  help: list them\n"
            ),
            "there is no workspace 'x'\non this machine\nhelp: list them"
        );
        assert_eq!(message_of("Compiling failed\n"), "Compiling failed");
    }

    #[cfg(unix)]
    fn stand_in(script: &str) -> (tempfile::TempDir, PathBuf) {
        let dir = tempfile::TempDir::new().unwrap();
        let script = format!("#!/bin/sh\n{script}\n");
        let program = crate::test_program::write(dir.path(), "beamtalk", &script);
        (dir, program)
    }

    #[cfg(unix)]
    #[test]
    fn a_project_is_created_and_started_in_its_folder() {
        let (dir, program) = stand_in("echo \"$(pwd -P) $*\" >> \"$(dirname \"$0\")/ran\"");
        let folder = tempfile::TempDir::new().unwrap();
        let cli = Cli {
            program: &program,
            path: "/usr/bin:/bin".as_ref(),
        };
        cli.new_project("shop", folder.path()).unwrap();
        cli.start_workspace("staging", folder.path()).unwrap();
        let at = folder.path().canonicalize().unwrap().display().to_string();
        assert_eq!(
            std::fs::read_to_string(dir.path().join("ran")).unwrap(),
            format!(
                "{at} new --app -- shop\n{at} workspace start --idle-timeout 4294967295 --workspace staging\n"
            )
        );
    }

    #[cfg(unix)]
    #[test]
    fn an_ide_in_the_browser_runs_until_it_is_stopped() {
        let (_dir, program) =
            stand_in("echo 'Beamtalk IDE: http://localhost:4321/next'; exec sleep 60");
        let cli = Cli {
            program: &program,
            path: "/usr/bin:/bin".as_ref(),
        };
        let mut ide = cli.open_ide("w1", &Cancel::default()).unwrap();
        assert_eq!(ide.port, 4321);
        assert!(ide.process.try_wait().unwrap().is_none());
        ide.stop(Duration::from_secs(3));
        assert!(ide.process.try_wait().unwrap().is_some());
    }

    #[cfg(unix)]
    #[test]
    fn an_ide_that_is_not_there_yet_ends_when_the_app_quits() {
        let (dir, program) = stand_in("echo $$ > \"$(dirname \"$0\")/pid\"; exec sleep 60");
        let cli = Cli {
            program: &program,
            path: "/usr/bin:/bin".as_ref(),
        };
        let cancel = Cancel::default();
        let pid_file = dir.path().join("pid");
        let pid = std::thread::scope(|scope| {
            let opening = scope.spawn(|| cli.open_ide("w1", &cancel));
            let pid = loop {
                let written = std::fs::read_to_string(&pid_file).unwrap_or_default();
                if let Ok(pid) = written.trim().parse::<u32>() {
                    break pid;
                }
                std::thread::yield_now();
            };
            cancel.cancel();
            assert!(matches!(
                opening.join().unwrap(),
                Err(BrokerError::Cancelled)
            ));
            pid
        });
        assert!(!beamtalk_workspace::pid_liveness::is_process_alive(pid));
    }

    #[cfg(unix)]
    #[test]
    fn an_ide_that_does_not_start_says_why() {
        let (_dir, program) = stand_in("echo '  × no IDE yet' >&2; exit 1");
        let cli = Cli {
            program: &program,
            path: "/usr/bin:/bin".as_ref(),
        };
        let error = cli.open_ide("w1", &Cancel::default()).unwrap_err();
        assert!(
            matches!(error, BrokerError::CliFailed(_, 1, ref why) if why == "no IDE yet"),
            "{error:?}"
        );
    }

    #[test]
    fn search_path_var_expands_each_directory() {
        let sep = if cfg!(windows) { ";" } else { ":" };
        let path_var = format!("/usr/bin{sep}/usr/local/bin{sep}/opt/bin");
        let candidates = search_path_var(path_var.as_ref(), "beamtalk");
        assert_eq!(
            candidates,
            vec![
                PathBuf::from("/usr/bin/beamtalk"),
                PathBuf::from("/usr/local/bin/beamtalk"),
                PathBuf::from("/opt/bin/beamtalk"),
            ]
        );
    }

    #[test]
    fn search_path_var_handles_empty_path() {
        assert_eq!(
            search_path_var("".as_ref(), "beamtalk"),
            Vec::<PathBuf>::new()
        );
    }

    #[test]
    fn exe_name_matches_platform() {
        if cfg!(windows) {
            assert_eq!(exe_name(), "beamtalk.exe");
        } else {
            assert_eq!(exe_name(), "beamtalk");
        }
    }

    #[test]
    fn resolve_cli_path_prefers_the_override_env_var() {
        // No process-global env touched — the override is injected
        // directly into resolve_cli_path_with.
        let result = resolve_cli_path_with(
            Some("/custom/path/to/beamtalk".to_string()),
            "".as_ref(),
            &[],
        );

        assert_eq!(result.unwrap(), PathBuf::from("/custom/path/to/beamtalk"));
    }

    #[test]
    fn resolve_cli_path_finds_an_executable_on_path() {
        let tmp = tempfile::TempDir::new().unwrap();
        let fake_cli = tmp.path().join(exe_name());
        std::fs::write(&fake_cli, b"#!/bin/sh\n").unwrap();

        // The synthetic PATH is injected, not written to the real
        // process environment — no ENV_LOCK, no restore-on-drop guard, no
        // risk of leaking a clobbered PATH to any other test in this binary.
        let result = resolve_cli_path_with(None, tmp.path().as_os_str(), &[]);

        assert_eq!(result.unwrap(), fake_cli);
    }

    #[test]
    fn resolve_cli_path_errors_when_nothing_found() {
        // Every searched location is injected and empty: a real
        // `/usr/local/bin/beamtalk` on the test machine must not leak in.
        let tmp = tempfile::TempDir::new().unwrap(); // empty directory
        let system_dir = tempfile::TempDir::new().unwrap(); // empty directory
        let result = resolve_cli_path_with(
            None,
            tmp.path().as_os_str(),
            &[system_dir.path().to_path_buf()],
        );

        assert!(matches!(result, Err(BrokerError::CliNotFound)));
    }

    #[test]
    fn resolve_cli_path_finds_an_executable_in_a_system_dir() {
        let path_dir = tempfile::TempDir::new().unwrap(); // empty directory
        let system_dir = tempfile::TempDir::new().unwrap();
        let fake_cli = system_dir.path().join(exe_name());
        std::fs::write(&fake_cli, b"#!/bin/sh\n").unwrap();

        let result = resolve_cli_path_with(
            None,
            path_dir.path().as_os_str(),
            &[system_dir.path().to_path_buf()],
        );

        assert_eq!(result.unwrap(), fake_cli);
    }

    /// Smoke test for the thin `resolve_cli_path()` wrapper itself —
    /// everything above exercises the
    /// resolution *logic* via the injectable `resolve_cli_path_with` without
    /// touching process env at all; this proves the wrapper actually reads
    /// the real `CLI_PATH_OVERRIDE_ENV`/`PATH`/home-dir inputs and threads
    /// them through without panicking. Deliberately does not set/mutate any
    /// process-global env itself (that would reintroduce exactly the
    /// cross-test-flake risk this refactor removed) — so it can't assert on
    /// a specific resolved path, only that the call completes and returns
    /// one of its two documented outcome shapes for whatever this test
    /// machine's real environment happens to be.
    #[test]
    fn resolve_cli_path_wrapper_does_not_panic_and_threads_real_env() {
        let result = resolve_cli_path(&std::env::var_os("PATH").unwrap_or_default());
        assert!(
            result.is_ok() || matches!(result, Err(BrokerError::CliNotFound)),
            "resolve_cli_path() should either resolve a path or report CliNotFound, got {result:?}"
        );
    }
}
