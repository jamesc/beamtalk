// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! `beamtalk ide` (BT-7276): the LiveView IDE on the current project.
//!
//! Starts the project's workspace or uses the running one, starts the IDE for
//! it on this machine only, opens the browser, and stops the IDE (not the
//! workspace) on Ctrl+C. The IDE is started, probed and cleaned up by
//! `beamtalk_desktop_broker`, the code the desktop app uses, so the same rules
//! hold: loopback only, no cookie in arguments or output, a protocol check.
//!
//! **DDD Context:** CLI

mod source;

use std::net::{Ipv4Addr, Ipv6Addr, SocketAddr, TcpListener, TcpStream};
use std::path::{Path, PathBuf};
use std::process::{Command, Stdio};
use std::sync::Arc;
use std::sync::atomic::{AtomicBool, Ordering};
use std::time::Duration;

use beamtalk_cli::env::{BeamtalkPaths, Env};
use beamtalk_core::ffi_type_specs::RuntimeLayout;
use beamtalk_desktop_broker::cli_ops::CLI_PATH_OVERRIDE_ENV;
use beamtalk_desktop_broker::error::BrokerError;
use beamtalk_desktop_broker::readiness::{
    self, FailureReason, ProbeOutcome, ProbeTimeouts, ReadinessState,
};
use beamtalk_desktop_broker::reap::{self, FrontOwner, FrontRecord};
use beamtalk_desktop_broker::spawn::{LaunchConfig, SpawnedFront, launch_front};
use beamtalk_desktop_broker::{oidc_guard, sname};
use beamtalk_process::{errln, outln};
use beamtalk_repl_protocol::handshake::beamtalk_version;
use miette::{IntoDiagnostic, Result, miette};

use super::OutputFormat;
use super::dir_lock::lock_file_announcing;
use super::workspace::{self, cli::start_project_workspace};
use crate::diagnostic::with_help;
use source::{Archive, Ide};

const DEFAULT_PORT: u16 = 4000;
const IDE_DIR_VAR: &str = "BEAMTALK_IDE_DIR";
/// How long a started IDE may take until it reaches the workspace.
const READY_TIMEOUT: Duration = Duration::from_secs(30);
const READY_POLL: Duration = Duration::from_millis(200);
/// How long an IDE that runs already may take to answer.
const RUNNING_TIMEOUT: Duration = Duration::from_secs(5);
const WATCH_POLL: Duration = Duration::from_millis(200);
/// How long the IDE may take to end its sessions before it is killed.
const STOP_GRACE: Duration = Duration::from_secs(3);

#[derive(Debug, clap::Args)]
pub struct IdeArgs {
    /// Open the IDE on this workspace (name or id) instead of the current
    /// project's; see `beamtalk workspace list`
    #[arg(long, value_name = "WORKSPACE")]
    workspace: Option<String>,

    /// Port of the IDE's page (default 4000). If it is taken, a free one is
    /// used; 0 always takes a free one
    #[arg(long)]
    port: Option<u16>,

    /// Print the address, but don't open the browser
    #[arg(long)]
    no_browser: bool,

    /// Folder of a built IDE to use, such as a `dist-liveview` (also:
    /// `BEAMTALK_IDE_DIR`)
    #[arg(long, value_name = "DIR")]
    ide_dir: Option<PathBuf>,

    /// Download the IDE for this version without asking, if there is none yet
    #[arg(long)]
    download: bool,
}

/// The workspace to open the IDE on.
struct Target {
    workspace_id: String,
    project_root: PathBuf,
    /// The name to start it by, if the person gave one.
    name: Option<String>,
}

/// Run `beamtalk ide` until it is interrupted.
///
/// # Errors
///
/// If the workspace or the IDE can't be started, or the IDE ends by itself.
pub fn run(env: &Env, paths: &BeamtalkPaths, args: &IdeArgs) -> Result<()> {
    if let Some(oidc) = oidc_guard::oidc_configured(&oidc_guard::default_ide_config_path()) {
        return Err(with_help(
            miette!(
                "`beamtalk ide` is for this machine only, but the IDE is set up for sign-in ({oidc})"
            ),
            "start a shared IDE with its own `bin/server <workspace-id>`; see \
             docs/deployment/remote-liveview-ide.md",
        ));
    }
    let target = resolve_target(paths, args.workspace.as_deref())?;
    let running_dir = source::ide_home(paths)?.join("running");
    std::fs::create_dir_all(&running_dir).into_diagnostic()?;
    // Held until this IDE answers, so that two calls at once start one IDE.
    let starting = lock_file_announcing(
        env,
        &running_dir.join(format!("{}.lock", target.workspace_id)),
        "IDE start",
        || errln!("Waiting for another `beamtalk ide` that starts the IDE of this workspace..."),
    )?;
    if let Err(e) = reap::sweep_unowned(&running_dir) {
        tracing::warn!(error = %e, "could not clean up after an earlier `beamtalk ide`");
    }

    let start_workspace = || {
        start_project_workspace(
            env,
            paths,
            &target.project_root,
            target.name.as_deref(),
            OutputFormat::Text,
            None,
        )
    };
    if let Some(front) = running_ide(&running_dir, &target.workspace_id)? {
        // The workspace may have been stopped since; the IDE connects again.
        start_workspace()?;
        return open_running(env, args, &front);
    }
    if let Some(front) = running_ide(&reap::state_dir().into_diagnostic()?, &target.workspace_id)?
        && answers(front.port).is_ok()
    {
        return open_running(env, args, &front);
    }

    // Before the workspace: without an IDE nothing gets started.
    let ide = find_or_download(env, paths, args)?;
    if let Some(warning) = ide.warning(beamtalk_version()) {
        errln!("⚠️  {warning}");
    }
    start_workspace()?;

    // From here on an interrupt must stop the IDE first.
    let interrupted = interrupt_flag();
    let port = args.port.unwrap_or(DEFAULT_PORT);
    let mut front = start_ide(
        paths,
        &running_dir,
        &target.workspace_id,
        &ide,
        port,
        installation(env),
    )?;
    let ready = front.wait_until_ready(paths, &interrupted)?;
    drop(starting);
    if ready {
        if port != 0 && front.port != port {
            outln!(
                "Port {port} is taken, so the IDE is on port {}.",
                front.port
            );
        }
        let address = address(front.port);
        outln!("Beamtalk IDE: {address}");
        outln!("Press Ctrl+C to stop the IDE. The workspace goes on.");
        if !args.no_browser {
            open_browser(env, &address);
        }
        front.watch(paths, &interrupted)?;
    }
    drop(front);
    outln!(
        "\nThe IDE has stopped. The workspace goes on; `beamtalk workspace stop {}` stops it.",
        target.workspace_id
    );
    Ok(())
}

/// The page to open. `localhost`, not `127.0.0.1`: the IDE accepts its page's
/// connection only from the host name it is set up with.
fn address(port: u16) -> String {
    format!("http://localhost:{port}/next")
}

fn resolve_target(paths: &BeamtalkPaths, name: Option<&str>) -> Result<Target> {
    let Some(name) = name else {
        let project_root = super::repl::startup_project_root()?;
        return Ok(Target {
            workspace_id: beamtalk_workspace::generate_workspace_id(&project_root)?,
            project_root,
            name: None,
        });
    };
    let workspace_id = workspace::lifecycle::resolve_workspace_id(name)?;
    if !workspace::workspace_exists(paths, &workspace_id)? {
        return Err(with_help(
            miette!("there is no workspace '{workspace_id}'"),
            "`beamtalk workspace list` shows the workspaces; without `--workspace`, \
             `beamtalk ide` uses the one of the current project",
        ));
    }
    Ok(Target {
        project_root: workspace::get_workspace_metadata(paths, &workspace_id)?.project_path,
        name: Some(workspace_id.clone()),
        workspace_id,
    })
}

/// The IDE to start, downloaded first if there is none and the person agrees.
fn find_or_download(env: &Env, paths: &BeamtalkPaths, args: &IdeArgs) -> Result<Ide> {
    let version = beamtalk_version();
    let source_tree = source_tree();
    let named = args.ide_dir.clone().or_else(|| path_from(env, IDE_DIR_VAR));
    if let Some(ide) = source::find(paths, named.as_deref(), source_tree.as_deref(), version)? {
        return Ok(ide);
    }
    let archive = Archive::published_for(version, &source::platform(), source_tree.as_deref())?;
    if !args.download {
        let url = archive.url();
        if !is_interactive() {
            return Err(with_help(
                miette!("the IDE for Beamtalk {version} isn't on this computer yet"),
                format!("`beamtalk ide --download` downloads it from {url} and starts it"),
            ));
        }
        if !super::repl::confirm(&format!(
            "The IDE for Beamtalk {version} isn't on this computer yet. Download it (up to 40 MB, \
             once) from {url}?"
        )) {
            miette::bail!("the IDE was not downloaded, and nothing was started");
        }
    }
    outln!("Downloading the IDE...");
    archive.install(env, paths, version, source::fetch)
}

/// The path in the variable `name`; an empty one counts as unset.
fn path_from(env: &Env, name: &str) -> Option<PathBuf> {
    env.var_os(name)
        .filter(|value| !value.is_empty())
        .map(PathBuf::from)
}

/// The `beamtalk` the IDE takes `beamtalk-mcp` and `beamtalk-exec` from: the
/// one the person names, else this one, whichever comes first in `PATH`.
fn installation(env: &Env) -> Option<PathBuf> {
    match path_from(env, CLI_PATH_OVERRIDE_ENV) {
        // The IDE runs in another folder. A bare name is looked up in `PATH`.
        Some(named) if named.components().count() > 1 => std::path::absolute(named).ok(),
        Some(named) => Some(named),
        None => std::env::current_exe().ok(),
    }
}

/// The source tree this command runs from, if it does.
fn source_tree() -> Option<PathBuf> {
    let runtime = beamtalk_cli::repl_startup::discover_beam_paths().ok()?;
    (runtime.layout == RuntimeLayout::Dev)
        .then(|| std::path::absolute(runtime.runtime_dir.parent()?).ok())
        .flatten()
}

fn is_interactive() -> bool {
    use std::io::IsTerminal;
    std::io::stdin().is_terminal() && std::io::stdout().is_terminal()
}

/// The IDE of `workspace_id` that `dir` records, if it still runs.
fn running_ide(dir: &Path, workspace_id: &str) -> Result<Option<FrontRecord>> {
    reap::running_front(dir, workspace_id).into_diagnostic()
}

/// Whether the IDE on `port` answers and reaches a workspace that speaks this
/// command's protocol; if not, why.
fn answers(port: u16) -> std::result::Result<(), String> {
    let state = readiness::wait_ready(
        ReadinessState::Spawning,
        RUNNING_TIMEOUT,
        READY_POLL,
        readiness::http_probe("127.0.0.1", port, ProbeTimeouts::default_local()),
    );
    readiness_result(readiness::require_matching_protocol(state))
}

fn readiness_result(state: ReadinessState) -> std::result::Result<(), String> {
    match state {
        ReadinessState::Ready(_) => Ok(()),
        ReadinessState::Failed(reason) => Err(reason.describe()),
        _ => Err("it did not answer in time".to_string()),
    }
}

/// Open the page of an IDE that runs already; that one is left to whoever
/// started it.
fn open_running(env: &Env, args: &IdeArgs, front: &FrontRecord) -> Result<()> {
    if let Err(reason) = answers(front.port) {
        return Err(with_help(
            miette!(
                "an IDE for this workspace runs on port {}, but it can't be used: {reason}",
                front.port
            ),
            "stop it with Ctrl+C where it was started, then run `beamtalk ide` again",
        ));
    }
    if let Some(owner) = &front.owner
        && !source::same_build(&owner.ide_version, beamtalk_version())
    {
        errln!(
            "⚠️  That IDE is version {}, but this command is {}.",
            owner.ide_version,
            beamtalk_version()
        );
    }
    let address = address(front.port);
    outln!("The IDE for this workspace runs already: {address}");
    let unused = unused_options(env, args, front.port);
    if !unused.is_empty() {
        errln!(
            "⚠️  {} had no effect on it. Stop that IDE first to start one with other options.",
            unused.join(" and ")
        );
    }
    if !args.no_browser {
        open_browser(env, &address);
    }
    Ok(())
}

/// The options that ask for another IDE than the one that runs on `port`.
fn unused_options(env: &Env, args: &IdeArgs, port: u16) -> Vec<&'static str> {
    let mut unused = Vec::new();
    if args.ide_dir.is_some() {
        unused.push("`--ide-dir`");
    } else if path_from(env, IDE_DIR_VAR).is_some() {
        unused.push("`BEAMTALK_IDE_DIR`");
    }
    if args
        .port
        .is_some_and(|wanted| wanted != 0 && wanted != port)
    {
        unused.push("`--port`");
    }
    unused
}

/// The IDE this command started. Dropping it stops the IDE and removes its
/// record, whatever way the command ends.
struct RunningIde {
    front: Option<SpawnedFront>,
    running_dir: PathBuf,
    workspace_id: String,
    port: u16,
}

impl Drop for RunningIde {
    fn drop(&mut self) {
        if let Some(mut front) = self.front.take() {
            front.stop(STOP_GRACE);
        }
        if let Err(e) = reap::remove_record(&self.running_dir, &self.workspace_id, self.port) {
            tracing::warn!(error = %e, "could not remove the record of the IDE");
        }
        reap::wait_for_release_tmp_cleanup();
    }
}

impl RunningIde {
    /// The exit status of an IDE that ended by itself.
    fn ended(&mut self) -> Option<String> {
        let status = self.front.as_mut()?.try_wait().ok()??;
        Some(status.to_string())
    }

    fn failure(&self, paths: &BeamtalkPaths, what: &str) -> miette::Report {
        failure(paths, &self.workspace_id, what)
    }

    /// Wait until the IDE reaches the workspace; `false` if `interrupted`.
    fn wait_until_ready(
        &mut self,
        paths: &BeamtalkPaths,
        interrupted: &AtomicBool,
    ) -> Result<bool> {
        let timeouts = ProbeTimeouts::default_local();
        let port = self.port;
        let mut ended = None;
        let mut probe = readiness::http_probe("127.0.0.1", port, timeouts);
        let state = readiness::wait_ready(
            ReadinessState::Spawning,
            READY_TIMEOUT,
            READY_POLL,
            |state| {
                if ended.is_none() {
                    ended = self.ended();
                }
                if ended.is_none() && !interrupted.load(Ordering::SeqCst) {
                    return probe(state);
                }
                // Give up: only the second stage takes a definite failure.
                if matches!(state, ReadinessState::WaitingReadiness) {
                    ProbeOutcome::ReadinessError(FailureReason::Unknown("given up".to_string()))
                } else {
                    ProbeOutcome::HttpUp
                }
            },
        );
        if interrupted.load(Ordering::SeqCst) {
            return Ok(false);
        }
        if let Some(status) = ended {
            return Err(self.failure(paths, &format!("the IDE ended while it started ({status})")));
        }
        readiness_result(readiness::require_matching_protocol(state))
            .map(|()| true)
            .map_err(|reason| self.failure(paths, &format!("the IDE can't be used: {reason}")))
    }

    /// Return when `interrupted`.
    ///
    /// # Errors
    ///
    /// If the IDE ends by itself before that.
    fn watch(&mut self, paths: &BeamtalkPaths, interrupted: &AtomicBool) -> Result<()> {
        while !interrupted.load(Ordering::SeqCst) {
            if let Some(status) = self.ended() {
                return Err(self.failure(paths, &format!("the IDE ended by itself ({status})")));
            }
            std::thread::sleep(WATCH_POLL);
        }
        Ok(())
    }
}

/// An error about the IDE that names its log. Only the path: the log is the
/// IDE's own and may hold what must not be on a screen.
fn failure(paths: &BeamtalkPaths, workspace_id: &str, what: &str) -> miette::Report {
    let report = miette!("{what}");
    match paths.workspace_dir(workspace_id) {
        Ok(dir) => with_help(
            report,
            format!("the IDE's log is {}", dir.join("attach.log").display()),
        ),
        Err(_) => report,
    }
}

/// Start `ide` on `wanted_port`, or on a free one if that is taken.
fn start_ide(
    paths: &BeamtalkPaths,
    running_dir: &Path,
    workspace_id: &str,
    ide: &Ide,
    wanted_port: u16,
    installation: Option<PathBuf>,
) -> Result<RunningIde> {
    let mut config = LaunchConfig::new(ide.launcher(), workspace_id.to_string());
    config.cli_path = installation;
    config.port = if is_free(wanted_port) { wanted_port } else { 0 };
    let launched = match launch_front(&config) {
        // Somebody took the port between the look and the start.
        Err(BrokerError::FrontExitedBeforeReportingPort { .. })
            if config.port != 0 && !is_free(config.port) =>
        {
            config.port = 0;
            launch_front(&config)
        }
        other => other,
    };
    let (front, port) = launched.map_err(|e| {
        let what = match e {
            BrokerError::FrontExitedBeforeReportingPort { exit_status } => {
                format!("the IDE ended while it started ({exit_status})")
            }
            BrokerError::PortReportTimedOut { timeout } => {
                format!("the IDE did not start within {} s", timeout.as_secs())
            }
            other => format!("cannot start the IDE: {other}"),
        };
        failure(paths, workspace_id, &what)
    })?;
    let pid = front.id();
    let record = FrontRecord {
        workspace_id: workspace_id.to_string(),
        port,
        pid,
        node_name: if cfg!(windows) {
            sname::pending_node_name(&sname::attach_node_suffix(workspace_id))
        } else {
            sname::predict_node_name(&sname::attach_node_suffix(workspace_id), pid)
        },
        start_time: reap::proc_start_time(pid),
        instance_id: front.instance_id().to_string(),
        owner: Some(FrontOwner::this_process(
            ide.version.as_deref().unwrap_or("unknown"),
        )),
    };
    let running = RunningIde {
        front: Some(front),
        running_dir: running_dir.to_path_buf(),
        workspace_id: workspace_id.to_string(),
        port,
    };
    reap::save_record(running_dir, &record).into_diagnostic()?;
    Ok(running)
}

/// Whether the IDE can have `port` for its page. Not only whether it can be
/// bound: next to a program that listens on every address, or on `::1` only,
/// macOS allows that, and the browser could then reach the other program.
fn is_free(port: u16) -> bool {
    let answers = |address: SocketAddr| {
        TcpStream::connect_timeout(&address, Duration::from_millis(200)).is_ok()
    };
    TcpListener::bind((Ipv4Addr::LOCALHOST, port)).is_ok()
        && (port == 0
            || !(answers((Ipv4Addr::LOCALHOST, port).into())
                || answers((Ipv6Addr::LOCALHOST, port).into())))
}

/// Set by Ctrl+C, and by a request to end this process or its terminal.
fn interrupt_flag() -> Arc<AtomicBool> {
    let flag = super::util::sigint_flag();
    let _ = signal_hook::flag::register(signal_hook::consts::SIGTERM, Arc::clone(&flag));
    #[cfg(unix)]
    let _ = signal_hook::flag::register(signal_hook::consts::SIGHUP, Arc::clone(&flag));
    flag
}

/// The program that opens an address in the browser of `os`, with the
/// arguments before the address; `None` where there is no screen to open it on.
fn browser_command(os: &str, env: &Env) -> Option<(&'static str, &'static [&'static str])> {
    let set = |name| env.var_os(name).is_some_and(|value| !value.is_empty());
    match os {
        "macos" => Some(("open", &[])),
        "windows" => Some(("rundll32", &["url.dll,FileProtocolHandler"])),
        _ => (set("DISPLAY") || set("WAYLAND_DISPLAY")).then_some(("xdg-open", &[])),
    }
}

/// Open `address` in the browser. If that doesn't work, the printed address
/// has to do.
fn open_browser(env: &Env, address: &str) {
    let Some((program, args)) = browser_command(std::env::consts::OS, env) else {
        return;
    };
    let mut command = Command::new(program);
    command
        .args(args)
        .arg(address)
        .stdin(Stdio::null())
        .stdout(Stdio::null())
        .stderr(Stdio::null());
    // A browser started here must not end with this command's Ctrl+C.
    #[cfg(unix)]
    std::os::unix::process::CommandExt::process_group(&mut command, 0);
    match command.spawn() {
        Ok(mut child) => {
            std::thread::spawn(move || child.wait());
        }
        Err(e) => errln!("Can't open the browser ({program}: {e}); open the address yourself."),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn the_browser_is_opened_only_where_there_is_a_screen() {
        let none = Env::default();
        let x11 = Env::from_pairs([("DISPLAY", ":0")]);
        let wayland = Env::from_pairs([("WAYLAND_DISPLAY", "wayland-0")]);
        assert_eq!(browser_command("linux", &none), None);
        assert_eq!(browser_command("linux", &x11).unwrap().0, "xdg-open");
        assert_eq!(browser_command("linux", &wayland).unwrap().0, "xdg-open");
        assert_eq!(browser_command("macos", &none).unwrap().0, "open");
        assert_eq!(browser_command("windows", &none).unwrap().0, "rundll32");
    }

    #[test]
    fn a_port_with_a_listener_is_not_free() {
        let listener = TcpListener::bind((Ipv4Addr::LOCALHOST, 0)).unwrap();
        let port = listener.local_addr().unwrap().port();
        assert!(!is_free(port));
        // On every address, as `python -m http.server` listens.
        let wide = TcpListener::bind((Ipv4Addr::UNSPECIFIED, 0)).unwrap();
        assert!(!is_free(wide.local_addr().unwrap().port()));
        assert!(is_free(0));
    }

    #[test]
    fn options_that_a_running_ide_does_not_follow_are_named() {
        let args = |port, ide_dir: Option<&str>| IdeArgs {
            workspace: None,
            port,
            no_browser: true,
            ide_dir: ide_dir.map(PathBuf::from),
            download: false,
        };
        let unset = Env::default();
        assert!(unused_options(&unset, &args(None, None), 5000).is_empty());
        assert!(unused_options(&unset, &args(Some(0), None), 5000).is_empty());
        assert!(unused_options(&unset, &args(Some(5000), None), 5000).is_empty());
        // Also the default port, when the person asks for it.
        assert_eq!(
            unused_options(&unset, &args(Some(DEFAULT_PORT), Some("ide")), 5000),
            ["`--ide-dir`", "`--port`"]
        );
        let named = Env::from_pairs([("BEAMTALK_IDE_DIR", "ide")]);
        assert_eq!(
            unused_options(&named, &args(None, None), 5000),
            ["`BEAMTALK_IDE_DIR`"]
        );
    }

    #[test]
    fn the_ide_is_told_which_installation_starts_it() {
        let this = std::env::current_exe().unwrap();
        assert_eq!(installation(&Env::default()), Some(this.clone()));
        let empty = Env::from_pairs([("BEAMTALK_CLI_PATH", "")]);
        assert_eq!(installation(&empty), Some(this));
        let named = |path| installation(&Env::from_pairs([("BEAMTALK_CLI_PATH", path)]));
        // The IDE doesn't run in this folder.
        for path in ["/opt/bt/beamtalk", "target/debug/beamtalk"] {
            assert_eq!(named(path), Some(std::path::absolute(path).unwrap()));
        }
        assert_eq!(named("beamtalk"), Some("beamtalk".into()));
    }

    #[test]
    fn a_workspace_that_does_not_exist_is_an_error() {
        let tmp = tempfile::TempDir::new().unwrap();
        let paths = BeamtalkPaths::for_root(tmp.path());
        let err = resolve_target(&paths, Some("nowhere")).err().unwrap();
        assert!(err.to_string().contains("no workspace 'nowhere'"), "{err}");
        assert!(resolve_target(&paths, Some("../x")).is_err());
    }
}
