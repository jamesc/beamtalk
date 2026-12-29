// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Beamtalk MCP server — agent interaction with live objects.
//!
//! **DDD Context:** Language Service / Interactive Development
//!
//! This binary starts an MCP server over stdio that connects to
//! a running beamtalk REPL and exposes its operations as MCP tools.
//!
//! ## Usage
//!
//! ```bash
//! # Connect to REPL on a specific port
//! beamtalk-mcp --port 9876
//!
//! # Auto-discover from workspace
//! beamtalk-mcp --workspace-id abc123def456
//!
//! # Auto-discover from current directory
//! beamtalk-mcp
//!
//! # Run beamtalk-mcp on another host over ssh (ADR 0165)
//! beamtalk-mcp --remote ssh://devbox/api --start
//! ```

// BT-6953: `println!` and `eprintln!` panic when the reader has gone away.
// Write through `beamtalk_process::console` instead.
#![warn(clippy::print_stdout, clippy::print_stderr)]

use beamtalk_process::{errln, outln};

/// Async TCP client for communicating with a running beamtalk REPL.
mod client;
/// MCP server implementation that exposes REPL operations as tools.
mod server;
/// Workspace discovery for locating a running REPL server's port.
mod workspace;

use std::sync::{Arc, Mutex};

use clap::{ArgAction, Parser};
use rmcp::{ServiceExt, transport::stdio};
use tokio::io::{AsyncBufReadExt, AsyncReadExt};
use tracing_subscriber::layer::SubscriberExt;
use tracing_subscriber::util::SubscriberInitExt;
use tracing_subscriber::{self, EnvFilter, reload};

/// An error that the task which starts the workspace can hand over.
type Error = Box<dyn std::error::Error + Send + Sync>;

/// Beamtalk MCP server — interact with live beamtalk objects.
#[derive(Parser, Debug, Clone)]
#[allow(clippy::struct_excessive_bools)] // Independent command-line switches.
#[command(
    name = "beamtalk-mcp",
    about = "MCP server for beamtalk REPL — agent interaction with live objects",
    version = beamtalk_repl_protocol::handshake::build_id()
)]
struct Args {
    /// Increase logging verbosity (-v: debug, -vv+: trace)
    #[arg(short, long, action = ArgAction::Count)]
    verbose: u8,

    /// Run as if started in this directory (like `git -C`); a leading `~` is
    /// expanded. Applied before the project-marker check, path confinement
    /// and `--start`.
    #[arg(short = 'C', value_name = "DIR", conflicts_with = "remote")]
    change_dir: Option<String>,

    /// Run `beamtalk-mcp -C <dir>` on another host over the system `ssh`,
    /// speaking MCP over its stdio: `ssh://[user@]host[:port]/<dir>` (ADR
    /// 0165). `<dir>` is relative to the remote home directory; `//<dir>` is
    /// absolute. The other options are passed on.
    #[arg(long, value_name = "SSH_ADDRESS")]
    remote: Option<String>,

    /// The remote `beamtalk-mcp` program for `--remote` (default:
    /// `beamtalk-mcp` on the remote PATH, or `BEAMTALK_REMOTE_COMMAND`)
    #[arg(long, value_name = "PATH", requires = "remote")]
    remote_command: Option<String>,

    /// REPL server port (overrides workspace discovery).
    #[arg(short, long)]
    port: Option<u16>,

    /// Workspace ID for port discovery.
    #[arg(short, long)]
    workspace_id: Option<String>,

    /// Auto-start the workspace if none is running.
    ///
    /// When set, if no running workspace is found for the current directory,
    /// `beamtalk workspace start` is run to start one. The workspace node keeps
    /// running detached, preserving REPL state between sessions. This is the
    /// behaviour used by `.mcp.json` entries created by `beamtalk new`.
    #[arg(long)]
    start: bool,

    /// Let path arguments (`lint`, `diagnostic_summary`, `load_file`,
    /// `load_project`, `test`, `export_traces`) name files outside the project
    /// root. By default they are confined to the project root (BT-5070).
    #[arg(long)]
    allow_outside_project: bool,

    /// What this server may do in the workspace, as a comma-separated list:
    /// `read`, `change` (run and edit code in memory), `save` (write files and
    /// Git), `admin` (stop actors or the workspace). `read` is always included.
    /// Without the option, everything. This says what the agent is meant to do;
    /// it does not contain it, as code it runs can write files itself.
    #[arg(long, value_name = "CLASSES", value_delimiter = ',', value_enum)]
    access: Vec<AccessClass>,

    /// Print the names of the tools that only read, one per line, and exit
    /// without connecting. A program that asks a person before an agent's call
    /// takes from here which calls need no question.
    #[arg(long, conflicts_with = "remote")]
    print_read_only_tools: bool,

    /// Stop what this server is still evaluating when it ends, even when it is
    /// killed. Without the option the workspace goes on with the evaluation.
    #[arg(long)]
    interrupt_on_disconnect: bool,

    /// For the IDE that starts this server for its agent: the key under which
    /// it tells the workspace which question the agent works on. The
    /// `ChangeLog` then records each edit made here with its question.
    #[arg(long, value_name = "KEY")]
    turns: Option<String>,
}

/// An access class of the REPL protocol (ADR 0169 Decision 3).
#[derive(clap::ValueEnum, Debug, Clone, Copy, PartialEq, Eq)]
enum AccessClass {
    Read,
    Change,
    Save,
    Admin,
}

impl AccessClass {
    fn wire_name(self) -> &'static str {
        match self {
            Self::Read => "read",
            Self::Change => "change",
            Self::Save => "save",
            Self::Admin => "admin",
        }
    }
}

/// The classes to ask the workspace for, or `None` (every class) when
/// `--access` was not given. `read` is added: without it the server cannot even
/// check the workspace's version.
fn requested_access(classes: &[AccessClass]) -> Option<Vec<String>> {
    if classes.is_empty() {
        return None;
    }
    let mut names = vec![AccessClass::Read.wire_name().to_string()];
    for class in classes {
        let name = class.wire_name();
        if !names.iter().any(|n| n == name) {
            names.push(name.to_string());
        }
    }
    Some(names)
}

/// Entry point: parse CLI args, connect to the REPL, and start the MCP server.
fn main() -> Result<(), Error> {
    // BT-5376: before the runtime's threads exist and before `--start` spawns
    // `beamtalk repl` — on Windows that child (and the workspace node it
    // detaches) would otherwise inherit copies of our stdio, i.e. the MCP
    // client's pipes, and hold them open after us.
    beamtalk_process::std_handles::disinherit_startup_handles();
    let args = Args::parse();
    if args.print_read_only_tools {
        for name in server::read_only_tools() {
            outln!("{name}");
        }
        return Ok(());
    }
    if let Some(address) = args.remote.as_deref() {
        // ADR 0165: hand stdio to ssh explicitly (the startup handles are no
        // longer inheritable) and exit with its status.
        let env = beamtalk_env::Env::from_process();
        std::process::exit(run_remote(&env, address, &args));
    }
    beamtalk_core::install_modules::set_toolchain_version(
        beamtalk_repl_protocol::handshake::beamtalk_version(),
    );
    run(&args)
}

/// The options `beamtalk-mcp --remote` passes on to the remote
/// `beamtalk-mcp`, after `-C '<dir>'`.
fn remote_passthrough_args(args: &Args) -> Vec<String> {
    let mut out = Vec::new();
    if args.verbose > 0 {
        out.push(format!("-{}", "v".repeat(usize::from(args.verbose))));
    }
    if let Some(port) = args.port {
        out.extend(["--port".to_string(), port.to_string()]);
    }
    if let Some(id) = &args.workspace_id {
        out.extend(["--workspace-id".to_string(), id.clone()]);
    }
    if args.start {
        out.push("--start".to_string());
    }
    if args.allow_outside_project {
        out.push("--allow-outside-project".to_string());
    }
    if let Some(names) = requested_access(&args.access) {
        out.extend(["--access".to_string(), names.join(",")]);
    }
    if args.interrupt_on_disconnect {
        out.push("--interrupt-on-disconnect".to_string());
    }
    if let Some(key) = &args.turns {
        out.extend(["--turns".to_string(), key.clone()]);
    }
    out
}

/// Run `beamtalk-mcp` at `address` in `Stdio` mode and return its status.
fn run_remote(env: &beamtalk_env::Env, address: &str, args: &Args) -> i32 {
    use beamtalk_process::ssh_run;
    ssh_run::run_remote(
        env,
        ssh_run::RemoteRun {
            address,
            remote_command: args.remote_command.as_deref(),
            default_program: "beamtalk-mcp",
            mode: beamtalk_process::ssh::SshMode::Stdio,
        },
        |a| {
            let mut remote = ssh_run::change_dir_args(a);
            remote.extend(remote_passthrough_args(args));
            Ok(remote)
        },
    )
}

#[tokio::main]
async fn run(args: &Args) -> Result<(), Error> {
    // Log to stderr (stdout is the MCP stdio transport).
    // Use a reloadable filter so the MCP debug signal file can upgrade
    // the level at runtime.
    let default_directive = directive_for_verbosity(args.verbose);
    let env_filter =
        EnvFilter::try_from_default_env().unwrap_or_else(|_| EnvFilter::new(default_directive));
    let (filter, reload_handle) = reload::Layer::new(env_filter);

    tracing_subscriber::registry()
        .with(filter)
        .with(
            tracing_subscriber::fmt::layer()
                .with_writer(std::io::stderr)
                // Its report of a failed write is an `eprintln!` (BT-6953).
                .log_internal_errors(false)
                .with_ansi(false),
        )
        .init();

    // `-C <dir>` (ADR 0165): before the project-marker check below, path
    // confinement and `--start`, so the home-directory refusal and the
    // confinement apply to the new directory.
    if let Some(Err(e)) = args.change_dir.as_deref().map(beamtalk_env::change_dir) {
        errln!("Error: {e}");
        std::process::exit(1);
    }

    // BT-5893: decide what the file tools are confined to *before* anything
    // else touches the machine. A directory with no project marker (the home
    // directory) is refused here, so `--start` never launches a workspace
    // there and leaves state behind in a directory we then refuse to serve.
    let path_policy = if args.allow_outside_project {
        server::PathPolicy::Unconfined
    } else {
        server::PathPolicy::project_root_of_cwd()?
    };

    let debug = DebugSignal {
        default_directive,
        reload_handle,
    };
    let args = args.clone();
    let mcp_server = if args.start {
        // The start compiles the project, maybe for minutes. The client gets its
        // answer to `initialize` before that (BT-7373), but not before others can see
        // the start: the client may leave at once and then stop the workspace.
        let visible = Arc::new(tokio::sync::Notify::new());
        let seen = Arc::clone(&visible);
        let server = server::StartingMcp::new(path_policy, move || {
            let (args, debug, visible) = (args.clone(), debug.clone(), Arc::clone(&visible));
            Box::pin(async move {
                let connected = connect(&args, debug, &visible).await;
                visible.notify_one();
                connected.map_err(|e| e.to_string())
            })
        });
        let _ = tokio::time::timeout(START_VISIBLE_WITHIN, seen.notified()).await;
        server
    } else {
        let client = connect(&args, debug, &tokio::sync::Notify::new()).await?;
        server::StartingMcp::new(path_policy, move || {
            Box::pin(std::future::ready(Ok(Arc::clone(&client))))
        })
    };
    tracing::info!("Starting MCP server on stdio");
    let service = mcp_server.clone().serve(stdio()).await.inspect_err(|e| {
        tracing::error!(error = ?e, "MCP server error");
    })?;

    let waited = service.waiting().await;
    // BT-5884: end this connection's session so it does not stay registered
    // in the workspace after the MCP client has gone.
    mcp_server.close_session().await;
    waited?;
    Ok(())
}

/// What the watcher of the debug signal file changes.
#[derive(Clone)]
struct DebugSignal {
    default_directive: &'static str,
    reload_handle: reload::Handle<EnvFilter, tracing_subscriber::Registry>,
}

/// How long the client waits at most for the start to be recorded. That takes some ten
/// milliseconds; a client gives `initialize` half a minute or more.
const START_VISIBLE_WITHIN: std::time::Duration = std::time::Duration::from_secs(10);

/// Find the workspace, or start it with `--start`, and connect to its REPL. Notifies
/// `visible` once `beamtalk workspace list` and `stop` know of the workspace or its start.
async fn connect(
    args: &Args,
    debug: DebugSignal,
    visible: &tokio::sync::Notify,
) -> Result<Arc<client::ReplClient>, Error> {
    let (port, cookie, workspace_id) = resolve_port_and_cookie(args, visible).await?;
    visible.notify_one();
    tracing::info!(port, workspace_id = ?workspace_id, "Connecting to beamtalk REPL");

    // Keep a copy of the workspace ID for the debug signal watcher.
    let workspace_id_for_signal = workspace_id.clone();

    let repl_client = client::ReplClient::connect_with_resume(
        port,
        &cookie,
        None,
        workspace_id,
        client::ConnectionTerms {
            access: requested_access(&args.access),
            interrupt_on_disconnect: args.interrupt_on_disconnect,
            turns: args.turns.clone(),
        },
    )
    .await
    .map_err(|e| {
        errln!("Error: {e}");
        errln!();
        errln!("Make sure a beamtalk REPL is running:");
        errln!("  beamtalk repl");
        errln!();
        errln!("Or specify a port directly:");
        errln!("  beamtalk-mcp --port 9876");
        e.clone()
    })?;
    tracing::info!("Connected to REPL");

    // Spawn background task to watch for MCP debug signal file.
    // The signal file is written by `Logger enableDebug: #mcp` on the
    // Erlang side and tells us to switch to debug-level tracing.
    if let Some(ref ws_id) = workspace_id_for_signal {
        let signal_path = mcp_debug_signal_path(ws_id);
        spawn_debug_signal_watcher(signal_path, debug.default_directive, debug.reload_handle);
    }
    Ok(Arc::new(repl_client))
}

/// Resolve the REPL port, cookie, and workspace ID from CLI args or workspace discovery.
///
/// The workspace ID is returned so the MCP client can re-read the port file
/// on reconnect when the workspace restarts on a different port.
async fn resolve_port_and_cookie(
    args: &Args,
    visible: &tokio::sync::Notify,
) -> Result<(u16, String, Option<String>), Error> {
    // Explicit port takes priority (cookie from env or default Erlang cookie).
    // No workspace_id — port re-discovery is not possible with explicit ports.
    if let Some(port) = args.port {
        let cookie = std::env::var("BEAMTALK_COOKIE").unwrap_or_default();
        if cookie.trim().is_empty() {
            return Err(
                "BEAMTALK_COOKIE is required when using --port (or use --workspace-id).".into(),
            );
        }
        return Ok((port, cookie, None));
    }

    // An explicit --workspace-id is used as given: it never falls back to a
    // different workspace (BT-5080), and its files are trusted without a
    // liveness probe (the caller named it).
    if let Some(id) = args.workspace_id.as_deref() {
        if let Some((port, cookie, ws_id)) = workspace::discover_port_cookie_and_id(Some(id)) {
            if cookie.trim().is_empty() {
                return Err(format!(
                    "Workspace cookie is empty for workspace {id:?}; restart with `beamtalk repl`"
                )
                .into());
            }
            return Ok((port, cookie, Some(ws_id)));
        }
        if args.start {
            return start_workspace(Some(id), visible).await;
        }
        return Err(format!(
            "Workspace {id:?} has no port/cookie files, so it is not running. \
             Start it with 'beamtalk repl' or use --start."
        )
        .into());
    }

    // No explicit workspace: look for a *live* workspace for the current
    // project (never another project's). BT-5132: the liveness probe runs
    // here, so a stale port file left by a dead workspace neither attaches to
    // nothing nor bypasses `--start`.
    match workspace::discover_any_port_cookie_and_id().await {
        Ok(Some((port, cookie, ws_id))) => {
            if cookie.trim().is_empty() {
                return Err(
                    "Auto-discovered workspace has empty cookie; restart with `beamtalk repl`"
                        .into(),
                );
            }
            tracing::info!(port, workspace_id = %ws_id, "Attached to the current project's running REPL");
            return Ok((port, cookie, Some(ws_id)));
        }
        Ok(None) => {}
        // Only other projects' workspaces are running: --start still starts
        // this project's own rather than attaching to one of those.
        Err(_) if args.start => {}
        Err(e) => return Err(e.into()),
    }
    if args.start {
        return start_workspace(None, visible).await;
    }

    Err("Could not find a running beamtalk REPL. \
         Start one with 'beamtalk repl', use --start to auto-start, or specify --port."
        .into())
}

/// The `beamtalk` that `--start` runs: the one beside this executable (the
/// same install) when there is one, else `beamtalk` from PATH (BT-5411).
fn beamtalk_launcher() -> std::path::PathBuf {
    beamtalk_env::sibling_binary("beamtalk").unwrap_or_else(|| "beamtalk".into())
}

/// Start (or reuse) the beamtalk workspace for the current directory by running
/// `beamtalk workspace start --format json` (BT-6040).
///
/// The command prints one JSON object, `{port, workspace_id}` (see
/// `docs/cli-json-output.md`), read through [`beamtalk_workspace::WorkspaceStart`] —
/// the same type the CLI renders it with — so nothing here depends on
/// `beamtalk repl`'s human-readable banner. The node continues running
/// detached. stdout is **streamed** line-by-line until the document appears,
/// rather than read to EOF: on Windows, Rust spawns children with
/// `bInheritHandles = TRUE` and there is no `CLOEXEC`, so a detached BEAM
/// grandchild could inherit the launcher's stdout pipe handle and keep its
/// write end open after the launcher exits. Both binaries clear the inherit
/// flag on their own stdio first thing in `main` (`beamtalk_process::std_handles`,
/// BT-5376), but reading only until the document keeps this independent of
/// that, and a bounded timeout makes a genuinely stuck boot fail loudly
/// instead of hanging. The cookie is then read from workspace storage.
async fn start_workspace(
    workspace_id: Option<&str>,
    visible: &tokio::sync::Notify,
) -> Result<(u16, String, Option<String>), Error> {
    let idle_timeout = beamtalk_workspace::idle_timeout_seconds_from_env();

    // Cap the wait for `beamtalk workspace start` to report. A stuck boot fails
    // with a clear error instead of hanging the MCP server indefinitely. It
    // compiles the project first, and nobody waits for it without an answer.
    let boot_timeout_secs: u64 = std::env::var("BEAMTALK_WORKSPACE_BOOT_TIMEOUT_SECS")
        .ok()
        .and_then(|s| s.parse().ok())
        .unwrap_or(600);

    errln!("No running workspace found — starting beamtalk workspace...");

    // The `beamtalk` of this install, beside this binary, not whichever comes
    // first on PATH: another install there would start a workspace of another
    // version (BT-5411). PATH is only the fallback for a lone `beamtalk-mcp`.
    let mut command = tokio::process::Command::new(beamtalk_launcher());
    command.args([
        "workspace",
        "start",
        "--format",
        "json",
        "--idle-timeout",
        &idle_timeout.to_string(),
    ]);
    let launched = launch_workspace(command, std::time::Duration::from_secs(boot_timeout_secs));
    let before = starters();
    let started = tokio::select! {
        started = launched => started?,
        never = notify_when_recorded(visible, &before) => match never {},
    };
    let (port, started_id) = (started.port, started.workspace_id);

    // An explicit workspace id is used as given, else the one the start reported.
    let ws_id = workspace_id.map_or(started_id, str::to_string);

    // Read cookie from workspace storage
    let cookie = workspace::read_cookie_file(&ws_id).ok_or_else(|| {
        format!(
            "Workspace started on port {port} but could not read cookie for workspace '{ws_id}' — \
             try running 'beamtalk workspace start' manually"
        )
    })?;

    // Wait for TCP readiness (up to 60s; configurable)
    let tcp_timeout_secs: u64 = std::env::var("BEAMTALK_WORKSPACE_TCP_TIMEOUT_SECS")
        .ok()
        .and_then(|s| s.parse().ok())
        .unwrap_or(60);
    wait_for_tcp_ready(port, std::time::Duration::from_secs(tcp_timeout_secs)).await?;

    tracing::info!(port, workspace_id = ws_id, "beamtalk workspace ready");
    errln!("Workspace ready on port {port}");

    Ok((port, cookie, Some(ws_id)))
}

/// The processes that start this project's workspace now.
fn starters() -> Vec<u32> {
    std::env::current_dir()
        .ok()
        .map(|cwd| beamtalk_project::discover_project_root(&cwd))
        .and_then(|root| beamtalk_workspace::generate_workspace_id(&root).ok())
        .and_then(|id| beamtalk_workspace::workspace_dir(&id).ok())
        .map(|dir| beamtalk_workspace::starts::under_way(&dir))
        .into_iter()
        .flatten()
        .map(|start| start.pid)
        .collect()
}

/// Notify `visible` once a start is recorded that isn't one of `before`. Not looked up
/// by the PID of our child: a wrapper script on PATH has another one than `beamtalk`.
/// Never returns.
async fn notify_when_recorded(
    visible: &tokio::sync::Notify,
    before: &[u32],
) -> std::convert::Infallible {
    while starters().iter().all(|pid| before.contains(pid)) {
        tokio::time::sleep(std::time::Duration::from_millis(10)).await;
    }
    visible.notify_one();
    std::future::pending().await
}

/// Run the `beamtalk workspace start --format json` command and return the
/// workspace it reports.
///
/// stderr goes to the MCP server's own, line by line, and its end is kept: with it
/// a failed start says why. Like stdout it is never read to its end without a
/// bound, as a detached grandchild could hold it open on Windows. The launcher is
/// reaped in the background; the workspace node is detached and independent of it.
async fn launch_workspace(
    mut command: tokio::process::Command,
    timeout: std::time::Duration,
) -> Result<beamtalk_workspace::WorkspaceStart, Error> {
    let program = command
        .as_std()
        .get_program()
        .to_string_lossy()
        .into_owned();
    let mut child = command
        .stdin(std::process::Stdio::null())
        .stdout(std::process::Stdio::piped())
        .stderr(std::process::Stdio::piped())
        .spawn()
        .map_err(|e| -> Error {
            if e.kind() == std::io::ErrorKind::NotFound {
                "beamtalk not found next to beamtalk-mcp or on PATH — install beamtalk or start \
                 the workspace manually with 'beamtalk workspace start'"
                    .into()
            } else {
                format!("Failed to run {program}: {e}").into()
            }
        })?;

    let stdout = child
        .stdout
        .take()
        .ok_or("failed to capture beamtalk workspace start stdout")?;

    let said = Arc::new(Mutex::new(String::new()));
    let relay = child
        .stderr
        .take()
        .map(|stderr| tokio::spawn(relay_stderr(stderr, Arc::clone(&said))));

    let started = match read_start_from_boot(stdout, timeout).await {
        Ok(started) => started,
        Err(e) => {
            // The launcher is best-effort cleaned up; the detached node (if any) is
            // independent and unaffected. Its exit status, when it already has one,
            // says why no workspace was reported.
            // stdout reaches EOF a moment before the exit is reaped, so wait
            // (briefly) rather than ask once: `try_wait` can still say "running".
            let status =
                match tokio::time::timeout(std::time::Duration::from_secs(2), child.wait()).await {
                    Ok(Ok(status)) => format!(" (exit status: {status})"),
                    _ => String::new(),
                };
            let _ = child.start_kill();
            if let Some(relay) = relay {
                let _ = tokio::time::timeout(std::time::Duration::from_secs(2), relay).await;
            }
            let said = said.lock().map(|said| said.clone()).unwrap_or_default();
            return Err(format!("{e}{status}\n{}", said.trim()).into());
        }
    };

    // Reap the launcher in the background so it doesn't linger as a zombie. We do
    // NOT block on it: on Windows the leaked stdout pipe means we can't rely on
    // the process being fully drainable, and the workspace node is already up.
    tokio::spawn(async move {
        let _ = child.wait().await;
    });
    Ok(started)
}

/// Copy the launcher's `stderr` to ours, and the last of it to `said`.
async fn relay_stderr(stderr: tokio::process::ChildStderr, said: Arc<Mutex<String>>) {
    /// Enough for an error and what led to it.
    const KEPT: usize = 4000;

    let mut stderr = tokio::io::BufReader::new(stderr);
    let mut line = Vec::new();
    // A line in another code page must not end it early, nor one that never ends.
    while let Ok(1..) = (&mut stderr)
        .take(KEPT as u64)
        .read_until(b'\n', &mut line)
        .await
    {
        let text = String::from_utf8_lossy(&line).trim_end().to_string();
        line.clear();
        errln!("{text}");
        if let Ok(mut said) = said.lock() {
            said.push_str(&text);
            said.push('\n');
            let surplus = said.floor_char_boundary(said.len().saturating_sub(KEPT));
            said.drain(..surplus);
        }
    }
}

/// Read `beamtalk workspace start --format json` stdout until its JSON document
/// arrives.
///
/// Streams stdout line-by-line, accumulating it, and returns as soon as a line
/// parses as a [`beamtalk_workspace::WorkspaceStart`] — without waiting for EOF
/// (see [`start_workspace`] for why). The whole read is bounded by `timeout`; on
/// expiry, or if stdout closes before the document is seen (the start failed;
/// its reason is on stderr), a clear error is returned.
async fn read_start_from_boot<R>(
    stdout: R,
    timeout: std::time::Duration,
) -> Result<beamtalk_workspace::WorkspaceStart, Error>
where
    R: tokio::io::AsyncRead + Unpin,
{
    let mut lines = tokio::io::BufReader::new(stdout).lines();
    let mut captured = String::new();
    let deadline = tokio::time::Instant::now() + timeout;

    loop {
        let remaining = deadline.saturating_duration_since(tokio::time::Instant::now());
        if remaining.is_zero() {
            return Err(boot_stalled(timeout, &captured).into());
        }

        match tokio::time::timeout(remaining, lines.next_line()).await {
            // A line arrived.
            Ok(Ok(Some(line))) => {
                if let Ok(started) = beamtalk_workspace::WorkspaceStart::parse(&line) {
                    return Ok(started);
                }
                captured.push_str(&line);
                captured.push('\n');
            }
            // stdout reached EOF before the document — the launcher exited early.
            Ok(Ok(None)) => {
                return Err(format!(
                    "`beamtalk workspace start` exited without reporting a workspace — \
                     workspace failed to start.\nCaptured output:\n{captured}"
                )
                .into());
            }
            // I/O error reading the pipe.
            Ok(Err(e)) => {
                return Err(format!("error reading beamtalk workspace start output: {e}").into());
            }
            // Overall deadline elapsed mid-read.
            Err(_) => return Err(boot_stalled(timeout, &captured).into()),
        }
    }
}

fn boot_stalled(timeout: std::time::Duration, captured: &str) -> String {
    format!(
        "`beamtalk workspace start` did not report a workspace within {timeout:?} — \
         workspace boot stalled.\nCaptured output:\n{captured}"
    )
}

/// Poll TCP until the server accepts connections or the timeout expires.
///
/// Each connection attempt is capped at 2s to prevent a single SYN timeout
/// (which can be 75-120s on Linux) from blowing past the overall deadline.
async fn wait_for_tcp_ready(port: u16, timeout: std::time::Duration) -> Result<(), Error> {
    let addr = format!("127.0.0.1:{port}");
    let deadline = tokio::time::Instant::now() + timeout;
    let per_attempt = std::time::Duration::from_secs(2);

    loop {
        // Cap each connect attempt so a SYN-timeout doesn't overshoot the deadline.
        if let Ok(Ok(_)) =
            tokio::time::timeout(per_attempt, tokio::net::TcpStream::connect(&addr)).await
        {
            return Ok(());
        }
        if tokio::time::Instant::now() >= deadline {
            return Err(format!(
                "Workspace port {port} not accepting connections after {}s — \
                 check 'beamtalk workspace status'",
                timeout.as_secs()
            )
            .into());
        }
        tokio::time::sleep(std::time::Duration::from_millis(200)).await;
    }
}

fn directive_for_verbosity(v: u8) -> &'static str {
    // Target must match the crate's Rust module path (`beamtalk_mcp`).
    // `beamtalk=…` only matches `beamtalk::*`, not `beamtalk_mcp`.
    match v {
        0 => "beamtalk_mcp=info",
        1 => "beamtalk_mcp=debug",
        _ => "beamtalk_mcp=trace",
    }
}

/// Return the path to the MCP debug signal file for a given workspace.
///
/// Mirrors the Erlang-side path: `~/.beamtalk/workspaces/{id}/mcp_debug_enabled`.
fn mcp_debug_signal_path(workspace_id: &str) -> std::path::PathBuf {
    // beamtalk_workspace::workspace_dir handles home-dir resolution and
    // path-traversal validation. Falls back to workspaces_base_dir if
    // workspace_dir fails (shouldn't happen for valid workspace IDs).
    beamtalk_workspace::workspace_dir(workspace_id).map_or_else(
        |e| {
            tracing::warn!(
                error = %e,
                workspace_id,
                "Failed to resolve workspace dir for MCP debug signal"
            );
            beamtalk_workspace::workspaces_base_dir().map_or_else(
                |_| {
                    // Non-existent path; signal watcher will simply never trigger
                    std::path::PathBuf::from("__nonexistent_mcp_signal__")
                },
                |base| base.join(workspace_id).join("mcp_debug_enabled"),
            )
        },
        |dir| dir.join("mcp_debug_enabled"),
    )
}

/// Spawn a background task that polls for the MCP debug signal file.
///
/// When the file appears, the tracing filter is reloaded to `beamtalk_mcp=debug`.
/// When it disappears, the filter reverts to the original directive.
fn spawn_debug_signal_watcher(
    signal_path: std::path::PathBuf,
    default_directive: &'static str,
    reload_handle: reload::Handle<EnvFilter, tracing_subscriber::Registry>,
) {
    tokio::spawn(async move {
        let mut debug_enabled = signal_path.exists();
        if debug_enabled {
            // Signal file already present at startup — activate debug immediately
            if let Ok(new_filter) = EnvFilter::try_new("beamtalk_mcp=debug")
                && reload_handle.reload(new_filter).is_ok()
            {
                tracing::info!("MCP debug enabled via signal file at startup");
            }
        }

        let poll_interval = std::time::Duration::from_secs(2);
        loop {
            tokio::time::sleep(poll_interval).await;
            let file_exists = signal_path.exists();

            if file_exists && !debug_enabled {
                // Signal file appeared — switch to debug level
                if let Ok(new_filter) = EnvFilter::try_new("beamtalk_mcp=debug") {
                    match reload_handle.reload(new_filter) {
                        Ok(()) => {
                            tracing::info!("MCP debug logging enabled via signal file");
                            debug_enabled = true;
                        }
                        Err(e) => {
                            tracing::warn!(error = %e, "Failed to reload tracing filter for debug");
                        }
                    }
                }
            } else if !file_exists && debug_enabled {
                // Signal file removed — revert to default level
                if let Ok(new_filter) = EnvFilter::try_new(default_directive) {
                    match reload_handle.reload(new_filter) {
                        Ok(()) => {
                            tracing::info!("MCP debug logging disabled, reverted to default");
                            debug_enabled = false;
                        }
                        Err(e) => {
                            tracing::warn!(
                                error = %e,
                                "Failed to reload tracing filter for default"
                            );
                        }
                    }
                }
            }
        }
    });
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn directive_defaults() {
        assert_eq!(directive_for_verbosity(0), "beamtalk_mcp=info");
        assert_eq!(directive_for_verbosity(1), "beamtalk_mcp=debug");
        assert_eq!(directive_for_verbosity(2), "beamtalk_mcp=trace");
    }

    #[test]
    fn mcp_signal_path_includes_workspace_id() {
        let path = mcp_debug_signal_path("abc123def456");
        assert!(
            path.ends_with("abc123def456/mcp_debug_enabled"),
            "Signal path should end with workspace_id/mcp_debug_enabled, got: {}",
            path.display()
        );
    }

    #[test]
    fn mcp_signal_path_contains_beamtalk_dir() {
        let path = mcp_debug_signal_path("abc123def456");
        let path_str = path.to_string_lossy();
        assert!(
            path_str.contains(".beamtalk") && path_str.contains("workspaces"),
            "Signal path should be under .beamtalk/workspaces/, got: {path_str}"
        );
    }

    #[tokio::test]
    async fn read_start_from_boot_returns_on_the_document() {
        // The document need not be the last line — the function must stop as
        // soon as it appears rather than reading on to EOF (depending on EOF is
        // the Windows hang). The genuine never-EOF case is covered by
        // read_start_from_boot_errors_on_timeout.
        let out = b"Compiled demo v0.1.0 (3 classes)\n\
                    {\"port\":9876,\"workspace_id\":\"abc123def456\"}\n\
                    trailing line after the document\n"
            .as_slice();
        let started = read_start_from_boot(out, std::time::Duration::from_secs(5))
            .await
            .expect("should parse the document");
        assert_eq!(started.port, 9876);
        assert_eq!(started.workspace_id, "abc123def456");
    }

    #[tokio::test]
    async fn read_start_from_boot_reads_what_the_cli_renders() {
        let rendered = beamtalk_workspace::WorkspaceStart {
            port: 5555,
            workspace_id: "deadbeef1234".to_string(),
        };
        let out = format!("{}\n", rendered.to_json());
        let started = read_start_from_boot(out.as_bytes(), std::time::Duration::from_secs(5))
            .await
            .expect("should parse what to_json renders");
        assert_eq!(started, rendered);
    }

    #[tokio::test]
    async fn read_start_from_boot_errors_on_eof_without_document() {
        // A failed start prints nothing (or non-JSON text) on stdout and exits.
        let out = b"Welcome to beamtalk REPL\nsome other output\n".as_slice();
        let err = read_start_from_boot(out, std::time::Duration::from_secs(5))
            .await
            .expect_err("should error when no workspace is reported");
        let msg = err.to_string();
        assert!(
            msg.contains("exited without reporting a workspace")
                && msg.contains("some other output"),
            "unexpected error: {msg}"
        );
    }

    #[tokio::test]
    async fn read_start_from_boot_errors_on_timeout() {
        // A stream that never closes and never emits the document should time out
        // and return the "boot stalled" error — not hang forever. This is the
        // Windows hazard: the detached BEAM grandchild holds the stdout
        // pipe open so EOF never arrives, so the deadline must bound the wait.
        use tokio::io::AsyncWriteExt;
        let (reader, mut writer) = tokio::io::duplex(256);
        writer
            .write_all(b"startup line with no document\n")
            .await
            .unwrap();
        // writer is intentionally kept open so the stream never reaches EOF.
        let err = read_start_from_boot(reader, std::time::Duration::from_millis(50))
            .await
            .expect_err("should time out");
        assert!(
            err.to_string().contains("boot stalled"),
            "unexpected error: {err}"
        );
        drop(writer);
    }

    // --- launch_workspace (MCP startup) ---

    /// A launcher that prints `stdout` and exits with `code`, the same on every
    /// platform: `cat`/`type` a file in `dir`, or print an error and exit. Arguments
    /// carry no spaces or quotes, so `cmd /C` needs no quoting.
    fn stub_launcher(
        dir: &std::path::Path,
        stdout: Option<&str>,
        code: i32,
    ) -> tokio::process::Command {
        let mut cmd = if cfg!(windows) {
            let mut c = tokio::process::Command::new("cmd");
            c.arg("/C");
            c
        } else {
            tokio::process::Command::new("sh")
        };
        cmd.current_dir(dir);
        match (stdout, cfg!(windows)) {
            (Some(text), windows) => {
                std::fs::write(dir.join("out.txt"), text).unwrap();
                if windows {
                    cmd.args(["type", "out.txt"]);
                } else {
                    cmd.args(["-c", "cat out.txt"]);
                }
            }
            (None, true) => {
                cmd.args(["echo", "SHOP_DB", ">&2&exit", &code.to_string()]);
            }
            (None, false) => {
                cmd.args(["-c", &format!("echo SHOP_DB >&2; exit {code}")]);
            }
        }
        cmd
    }

    #[tokio::test]
    async fn launch_workspace_reports_a_new_workspace() {
        // A new workspace: the package compile summary goes to stderr under
        // `--format json`, so stdout is just the document.
        let dir = tempfile::tempdir().unwrap();
        let doc = beamtalk_workspace::WorkspaceStart {
            port: 41234,
            workspace_id: "0123456789ab".to_string(),
        };
        let cmd = stub_launcher(dir.path(), Some(&format!("{}\n", doc.to_json())), 0);
        let started = launch_workspace(cmd, std::time::Duration::from_secs(30))
            .await
            .expect("a new workspace should be reported");
        assert_eq!(started, doc);
    }

    #[tokio::test]
    async fn launch_workspace_reports_an_existing_workspace_the_same_way() {
        // Reusing a running workspace prints the same document (the human
        // "already running" line is on stderr), so two starts agree.
        let dir = tempfile::tempdir().unwrap();
        let doc = beamtalk_workspace::WorkspaceStart {
            port: 41234,
            workspace_id: "0123456789ab".to_string(),
        };
        let first = launch_workspace(
            stub_launcher(dir.path(), Some(&doc.to_json()), 0),
            std::time::Duration::from_secs(30),
        )
        .await
        .unwrap();
        let second = launch_workspace(
            stub_launcher(dir.path(), Some(&doc.to_json()), 0),
            std::time::Duration::from_secs(30),
        )
        .await
        .unwrap();
        assert_eq!(first, second);
        assert_eq!(second, doc);
    }

    #[tokio::test]
    async fn launch_workspace_failure_names_the_exit_status() {
        // `workspace start` failed (its reason is on stderr): no document on
        // stdout, a non-zero exit.
        let dir = tempfile::tempdir().unwrap();
        let err = launch_workspace(
            stub_launcher(dir.path(), None, 3),
            std::time::Duration::from_secs(30),
        )
        .await
        .expect_err("a failed start must not report a workspace");
        let msg = err.to_string();
        assert!(
            msg.contains("exited without reporting a workspace")
                && msg.contains('3')
                && msg.contains("SHOP_DB"),
            "the error should say the start failed and how it exited: {msg}"
        );
    }

    #[tokio::test]
    async fn launch_workspace_rejects_the_repl_banner() {
        // The interactive banner is no longer a source of the port or id.
        let dir = tempfile::tempdir().unwrap();
        let banner = "  Workspace: abc123def456 (new)\nConnected to REPL backend on port 5555.\n";
        let err = launch_workspace(
            stub_launcher(dir.path(), Some(banner), 0),
            std::time::Duration::from_secs(30),
        )
        .await
        .expect_err("the banner must not be parsed");
        assert!(
            err.to_string().contains("without reporting a workspace"),
            "unexpected error: {err}"
        );
    }

    #[tokio::test]
    async fn launch_workspace_names_a_missing_beamtalk() {
        let cmd = tokio::process::Command::new("beamtalk-does-not-exist-bt-6040");
        let err = launch_workspace(cmd, std::time::Duration::from_secs(5))
            .await
            .expect_err("a missing launcher is an error");
        assert!(
            err.to_string().contains("beamtalk not found"),
            "unexpected error: {err}"
        );
    }

    // --- wait_for_tcp_ready ---

    #[tokio::test]
    async fn wait_for_tcp_ready_succeeds_once_a_listener_is_up() {
        let listener = tokio::net::TcpListener::bind("127.0.0.1:0")
            .await
            .expect("bind loopback");
        let port = listener.local_addr().unwrap().port();
        // Keep the listener alive for the duration of the wait.
        let _keep_alive = listener;
        wait_for_tcp_ready(port, std::time::Duration::from_secs(5))
            .await
            .expect("a listening port should be reported ready");
    }

    #[tokio::test]
    async fn wait_for_tcp_ready_errors_on_timeout() {
        let port = beamtalk_repl_protocol::test_ports::closed_port();

        let err = wait_for_tcp_ready(port, std::time::Duration::from_millis(300))
            .await
            .expect_err("no listener on this port should time out, not succeed");
        assert!(
            err.to_string().contains("not accepting connections"),
            "unexpected error: {err}"
        );
    }

    // --- resolve_port_and_cookie ---

    /// With `--port`, the cookie comes only from the ambient `BEAMTALK_COOKIE`
    /// env var — never mutated here, since `set_var` is process-global and
    /// unsound under a multi-threaded test runner (same approach
    /// `beamtalk-lsp`'s equivalent env-dependent test takes). The test instead
    /// reads whatever is ambiently set and asserts the branch that implies.
    #[tokio::test]
    async fn resolve_port_and_cookie_with_explicit_port_reflects_ambient_cookie() {
        let args = Args {
            verbose: 0,
            change_dir: None,
            remote: None,
            remote_command: None,
            port: Some(9999),
            workspace_id: None,
            start: false,
            allow_outside_project: false,
            access: Vec::new(),
            print_read_only_tools: false,
            interrupt_on_disconnect: false,
            turns: None,
        };
        let result = resolve_port_and_cookie(&args, &tokio::sync::Notify::new()).await;
        match std::env::var("BEAMTALK_COOKIE") {
            Ok(cookie) if !cookie.trim().is_empty() => {
                let (port, got_cookie, workspace_id) =
                    result.expect("ambient BEAMTALK_COOKIE is non-empty, so this should succeed");
                assert_eq!(port, 9999);
                assert_eq!(got_cookie, cookie);
                // Explicit --port never enables workspace port re-discovery.
                assert!(workspace_id.is_none());
            }
            _ => {
                let err = result
                    .expect_err("--port without a non-empty BEAMTALK_COOKIE must error, not hang");
                assert!(
                    err.to_string().contains("BEAMTALK_COOKIE"),
                    "unexpected error: {err}"
                );
            }
        }
    }

    #[test]
    fn remote_passes_the_other_options_on() {
        let args = Args::parse_from([
            "beamtalk-mcp",
            "--remote",
            "ssh://h/api",
            "-vv",
            "--start",
            "--allow-outside-project",
            "--workspace-id",
            "w1",
            "--access",
            "change",
            "--interrupt-on-disconnect",
            "--turns",
            "k1",
        ]);
        assert_eq!(
            remote_passthrough_args(&args),
            [
                "-vv",
                "--workspace-id",
                "w1",
                "--start",
                "--allow-outside-project",
                "--access",
                "read,change",
                "--interrupt-on-disconnect",
                "--turns",
                "k1"
            ]
        );
    }

    #[test]
    fn access_is_everything_unless_named_and_always_includes_read() {
        let access = |args: &[&str]| {
            requested_access(
                &Args::try_parse_from([&["beamtalk-mcp"], args].concat())
                    .unwrap()
                    .access,
            )
        };
        assert_eq!(access(&[]), None);
        assert_eq!(access(&["--access", "read"]).unwrap(), ["read"]);
        assert_eq!(
            access(&["--access", "change,save,read"]).unwrap(),
            ["read", "change", "save"]
        );
        assert!(Args::try_parse_from(["beamtalk-mcp", "--access", "root"]).is_err());
    }

    #[test]
    fn remote_conflicts_with_a_local_change_dir() {
        assert!(
            Args::try_parse_from(["beamtalk-mcp", "--remote", "ssh://h/a", "-C", "x"]).is_err()
        );
        assert!(Args::try_parse_from(["beamtalk-mcp", "--remote-command", "x"]).is_err());
    }
}
