// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! CLI interface for workspace management commands.
//!
//! **DDD Context:** Workspace Management
//!
//! Provides `beamtalk workspace {list,stop,status,attach,transcript,logs,create,start}` subcommands.

use beamtalk_cli::env::{BeamtalkPaths, Env};
use beamtalk_process::{errln, outln};
use clap::Subcommand;
use miette::Result;
use std::io::IsTerminal as _;

use super::{
    ProjectStart, create_workspace, get_or_start_workspace, list_workspaces, stop_workspace,
    workspace_status,
};
use crate::commands::{attach, logs, transcript};

/// Workspace management subcommands.
#[derive(Debug, Subcommand)]
pub enum WorkspaceCommand {
    /// List all workspaces
    List {
        /// Output format (`text` or `json` for machine-readable consumption)
        #[arg(long, default_value = "text")]
        format: crate::commands::OutputFormat,

        /// Only show workspaces with this status (`running`, `starting`, `stopped`,
        /// `stale` or `unresponsive`)
        #[arg(long, value_enum, ignore_case = true)]
        status: Option<super::lifecycle::WorkspaceStatus>,

        /// Only show workspaces whose project path or ID contains this substring
        /// (case-insensitive). A path to an existing directory, such as `.`,
        /// names the project that contains it: the nearest enclosing directory
        /// with a `beamtalk.toml` or `.beamtalk`, else the directory itself
        #[arg(long)]
        project: Option<String>,

        /// With a directory `--project`, also match every project at or below
        /// that directory, not only the project that contains it
        #[arg(long, requires = "project")]
        nested: bool,
    },

    /// Stop a running workspace
    ///
    /// Lists the edits that `Workspace flush` has not written to your files, and
    /// where their text is. In a terminal it then asks before it stops the
    /// workspace, unless `--force` is given.
    Stop {
        /// Workspace name or ID to stop (default: current project's workspace)
        name: Option<String>,

        /// Force stop without graceful shutdown
        #[arg(long)]
        force: bool,
    },

    /// Show detailed workspace status
    Status {
        /// Workspace name or ID (default: current project's workspace)
        name: Option<String>,
    },

    /// Attach a REPL to a running workspace (without starting one)
    #[command(after_help = attach::BINDING_SCOPE_NOTE)]
    Attach {
        /// Workspace name or ID (default: current project's workspace), or
        /// `ssh://[user@]host[:port]/<name-or-id>` to attach to a workspace
        /// on another host over the system `ssh` (ADR 0165)
        name: Option<String>,

        /// Connect to a workspace at an explicit localhost port
        #[arg(long, conflicts_with = "name")]
        port: Option<u16>,

        /// Erlang cookie for authentication (required with --port)
        #[arg(long, requires = "port")]
        cookie: Option<String>,

        /// Join an existing session instead of starting a new one: this shell
        /// shares the session's bindings and eval queue, and the session ends
        /// when its last shell disconnects. Session ids are listed by
        /// `beamtalk workspace status`.
        #[arg(long, value_name = "ID")]
        session: Option<String>,

        /// Disable colored output (also respects `NO_COLOR` environment variable)
        #[arg(long)]
        no_color: bool,

        /// The remote `beamtalk` program for an `ssh://` name (default:
        /// `beamtalk` on the remote PATH, or `BEAMTALK_REMOTE_COMMAND`)
        #[arg(long, value_name = "PATH")]
        remote_command: Option<String>,
    },

    /// Stream Transcript output from a running workspace
    Transcript {
        /// Workspace name or ID (default: current project's workspace)
        name: Option<String>,

        /// Display last N entries from ring buffer on connect
        #[arg(long)]
        recent: Option<usize>,
    },

    /// View workspace log files
    ///
    /// Shows the most recent workspace's log file. Defaults to the last 50 lines.
    /// Use `--follow` to stream new lines, `--level` to filter by severity,
    /// or `--path` to print the log file path.
    Logs {
        /// Workspace name or ID (default: the most recent workspace)
        name: Option<String>,

        /// Stream new log lines as they appear (like `tail -f`)
        #[arg(long, short)]
        follow: bool,

        /// Filter by minimum severity level (debug, info, notice, warning, error)
        #[arg(long, value_parser = logs::parse_level_arg)]
        level: Option<crate::commands::logs::LogLevel>,

        /// Format of the log file, used for level filtering
        #[arg(long, value_enum, ignore_case = true)]
        log_format: Option<crate::commands::logs::LogFormat>,

        /// Print the log file path and exit
        #[arg(long)]
        path: bool,
    },

    /// Start (or reuse) this project's workspace and report where it listens
    ///
    /// Starts the detached workspace node for the current project, or reuses
    /// the one already running, then prints its port and workspace id. With
    /// `--format json` stdout is exactly one `{"port": N, "workspace_id": "..."}`
    /// object (see docs/cli-json-output.md); it is what `beamtalk-mcp --start`
    /// reads. Unlike `beamtalk repl`, it opens no REPL.
    Start {
        /// Start this workspace (name or id) instead of the current project's;
        /// see `beamtalk workspace list`
        #[arg(long, value_name = "WORKSPACE")]
        workspace: Option<String>,

        /// Output format (`text` or `json` for machine-readable consumption)
        #[arg(long, default_value = "text")]
        format: crate::commands::OutputFormat,

        /// Max idle seconds before a newly started workspace auto-stops
        /// (default: 4 hours). Ignored when the workspace is already running
        #[arg(long)]
        idle_timeout: Option<u64>,

        #[command(flatten)]
        application: super::application::ApplicationArgs,
    },

    /// Create a new named workspace
    Create {
        /// Name for the workspace
        name: String,

        /// Start the workspace node in the background after creation
        #[arg(long)]
        background: bool,

        /// TCP port for the workspace WebSocket server (0 = OS-assigned)
        #[arg(long, default_value = "0")]
        port: u16,

        /// Network bind address (default: 127.0.0.1)
        #[arg(long)]
        bind: Option<String>,

        /// Keep workspace running indefinitely (no idle timeout)
        #[arg(long)]
        persistent: bool,

        /// Max idle seconds before auto-stop (default: 4 hours)
        #[arg(long)]
        idle_timeout: Option<u64>,

        /// Confirm binding to a non-loopback network address
        #[arg(long)]
        confirm_network: bool,
    },

    /// Delete on-disk state for stopped and stale workspaces
    ///
    /// `stop` leaves the workspace directory behind, so stopped entries
    /// accumulate in `workspace list`, as do stale ones (their node exited
    /// without `stop`). Prune removes them, including a stopped workspace
    /// whose `metadata.json` is corrupt. Running workspaces and releases are
    /// never touched. A workspace with edits that are in no file is kept too, as
    /// its directory has the only copy of their text, unless `--discard-edits`
    /// is given.
    Prune {
        /// Show what would be removed without deleting anything
        #[arg(long)]
        dry_run: bool,

        /// Only prune workspaces whose project path or ID contains this
        /// substring (case-insensitive). A path to an existing directory,
        /// such as `.`, names the project that contains it: the nearest
        /// enclosing directory with a `beamtalk.toml` or `.beamtalk`, else the
        /// directory itself. A path that does not exist is an error
        #[arg(long)]
        project: Option<String>,

        /// With a directory `--project`, also prune every project at or below
        /// that directory, not only the project that contains it
        #[arg(long, requires = "project")]
        nested: bool,

        /// Also prune workspaces with unsaved edits, and delete the text of
        /// those edits
        #[arg(long)]
        discard_edits: bool,
    },
}

/// Run a workspace subcommand.
pub fn run(paths: &BeamtalkPaths, env: &Env, command: WorkspaceCommand) -> Result<()> {
    match command {
        WorkspaceCommand::List {
            format,
            status,
            project,
            nested,
        } => run_list(
            paths,
            format == crate::commands::OutputFormat::Json,
            status,
            project.as_deref(),
            nested,
        ),
        WorkspaceCommand::Stop { name, force } => {
            let confirm = may_ask_before_stop(
                force,
                std::io::stdin().is_terminal(),
                std::io::stdout().is_terminal(),
            )
            .then_some(super::super::repl::confirm as fn(&str) -> bool);
            stop_workspace(env, paths, name.as_deref(), force, confirm)
        }
        WorkspaceCommand::Prune {
            dry_run,
            project,
            nested,
            discard_edits,
        } => run_prune(
            env,
            paths,
            dry_run,
            project.as_deref(),
            nested,
            discard_edits,
        ),
        WorkspaceCommand::Status { name } => run_status(paths, name.as_deref()),
        WorkspaceCommand::Attach {
            name,
            remote_command: _,
            port,
            cookie,
            session,
            no_color,
        } => attach::run(
            paths,
            env,
            name.as_deref(),
            port,
            cookie.as_deref(),
            session.as_deref(),
            no_color,
        ),
        WorkspaceCommand::Transcript { name, recent } => {
            transcript::run(paths, name.as_deref(), recent)
        }
        WorkspaceCommand::Logs {
            name,
            follow,
            level,
            log_format,
            path,
        } => logs::run(paths, name.as_deref(), follow, level, log_format, path),
        WorkspaceCommand::Start {
            workspace,
            format,
            idle_timeout,
            application,
        } => run_start(
            env,
            paths,
            workspace.as_deref(),
            format,
            idle_timeout,
            &application,
        ),
        WorkspaceCommand::Create {
            name,
            background,
            port,
            bind,
            persistent,
            idle_timeout,
            confirm_network,
        } => {
            if background {
                run_create_background(
                    env,
                    paths,
                    &name,
                    port,
                    bind.as_deref(),
                    persistent,
                    idle_timeout,
                    confirm_network,
                )
            } else {
                run_create(env, paths, &name)
            }
        }
    }
}

/// Whether `workspace stop` asks about unsaved edits. Only someone who sees the
/// question (it goes to stdout) can answer it; otherwise the edits are listed on
/// stderr. `--force` is an answer already.
fn may_ask_before_stop(force: bool, stdin_is_terminal: bool, stdout_is_terminal: bool) -> bool {
    !force && stdin_is_terminal && stdout_is_terminal
}

/// `beamtalk workspace start`: start or reuse the current project's workspace
/// and report its port and id (BT-6040).
///
/// Starts the node exactly as `beamtalk repl` does (same project root, package
/// auto-compile, hex deps and config) but opens no REPL and prints no banner.
/// All human text goes through [`human_line`], so under `--format json` stdout
/// carries only the JSON object.
fn run_start(
    env: &Env,
    paths: &BeamtalkPaths,
    workspace: Option<&str>,
    format: crate::commands::OutputFormat,
    idle_timeout: Option<u64>,
    application: &super::application::ApplicationArgs,
) -> Result<()> {
    use crate::commands::OutputFormat;

    let target = resolve_target(paths, workspace)?;
    let (node_info, workspace_id) = start_project_workspace(
        env,
        paths,
        &target.project_root,
        target.name.as_deref(),
        format,
        idle_timeout,
        application,
    )?;

    if format == OutputFormat::Json {
        let start = beamtalk_workspace::WorkspaceStart {
            port: node_info.port,
            workspace_id,
        };
        outln!("{}", start.to_json());
    }
    Ok(())
}

/// The workspace a command is about: the one a person named, or that of the
/// project in the current directory.
pub(crate) struct Target {
    pub(crate) workspace_id: String,
    pub(crate) project_root: std::path::PathBuf,
    /// The name to start it by, if the person gave one.
    pub(crate) name: Option<String>,
}

/// The [`Target`] for a command's `--workspace`.
pub(crate) fn resolve_target(paths: &BeamtalkPaths, name: Option<&str>) -> Result<Target> {
    let Some(name) = name else {
        let project_root = crate::commands::repl::startup_project_root()?;
        return Ok(Target {
            workspace_id: beamtalk_workspace::generate_workspace_id(&project_root)?,
            project_root,
            name: None,
        });
    };
    let workspace_id = super::lifecycle::resolve_workspace_id(name)?;
    if !super::workspace_exists(paths, &workspace_id)? {
        return Err(crate::diagnostic::with_help(
            miette::miette!("there is no workspace '{workspace_id}'"),
            "`beamtalk workspace list` shows the workspaces; without `--workspace`, the one \
             of the current project is used",
        ));
    }
    Ok(Target {
        project_root: super::get_workspace_metadata(paths, &workspace_id)?.project_path,
        name: Some(workspace_id.clone()),
        workspace_id,
    })
}

/// Start the workspace of the project at `project_root` (called `name` if it
/// was created with one), or reuse the one that runs, and say which. Returns its
/// node and id. `beamtalk workspace start` and `beamtalk ide` share it.
pub(crate) fn start_project_workspace(
    env: &Env,
    paths: &BeamtalkPaths,
    project_root: &std::path::Path,
    name: Option<&str>,
    format: crate::commands::OutputFormat,
    idle_timeout: Option<u64>,
    application: &super::application::ApplicationArgs,
) -> Result<(super::storage::NodeInfo, String)> {
    use crate::commands::human_line;
    use crate::commands::repl::{
        auto_compile_package, bind::resolve_bind_addr, collect_hex_dep_names_for_project,
        otp_app_name_for, root_package_for,
    };

    application.check(env)?;

    let beamtalk_cli::repl_startup::DiscoveredRuntime {
        paths: beam_paths, ..
    } = beamtalk_cli::repl_startup::discover_beam_paths()?;
    let otp_app_name = otp_app_name_for(project_root);
    let mut start = ProjectStart::begin(env, paths, project_root, name, &beam_paths)?;
    let mut note = None;
    let (node_info, is_new, workspace_id) = if let Some(other) = start.claim_project()? {
        drop(start);
        note = Some(other.note);
        (other.node_info, false, other.workspace_id)
    } else {
        let extra_code_paths = auto_compile_package(env, project_root, format);
        let hex_dep_names = collect_hex_dep_names_for_project(project_root)?;
        let root_package = root_package_for(project_root);
        let config = super::WorkspaceConfig {
            port: 0,
            bind_addr: Some(resolve_bind_addr(None)?),
            auto_cleanup: true,
            max_idle_seconds: idle_timeout,
            log_level: "info",
            otp_app_name: otp_app_name.as_deref(),
            root_package: root_package.as_deref(),
            hex_dep_names: &hex_dep_names,
            application: application.start(),
            caller_env: false,
            pass_env: &application.pass_env,
        };
        get_or_start_workspace(start, &beam_paths, &extra_code_paths, &config)?
    };

    human_line(
        format,
        &format!(
            "Workspace {workspace_id} {} on port {}",
            if is_new { "started" } else { "already running" },
            node_info.port
        ),
    );
    if let Some(note) = note {
        human_line(format, &note);
    }
    let opened = super::application::Opened {
        env,
        paths,
        beam_paths: &beam_paths,
        project_root,
        workspace_id: &workspace_id,
        node_name: &node_info.node_name,
        name,
        app: otp_app_name.as_deref(),
    };
    for line in opened.lines(application, is_new)? {
        human_line(format, &line);
    }
    Ok((node_info, workspace_id))
}

/// Replace a leading home directory with `~` for compact display.
///
/// Uses [`Path::strip_prefix`](std::path::Path::strip_prefix), not string
/// prefix matching, so a sibling like `/Users/james2/…` never abbreviates
/// to `~2/…` when `$HOME` is `/Users/james`.
fn abbreviate_home(paths: &BeamtalkPaths, path: &std::path::Path) -> String {
    match paths.home() {
        Some(home) => match path.strip_prefix(home) {
            Ok(rest) => format!("~/{}", rest.display()),
            Err(_) => path.to_string_lossy().into_owned(),
        },
        None => path.to_string_lossy().into_owned(),
    }
}

/// Abbreviate a project path for the `workspace list` table.
///
/// Applies [`abbreviate_home`], then — if still wider than `max_width` —
/// truncates from the LEFT, keeping the distinguishing tail. Truncating the
/// head is what matters: sibling checkouts share long prefixes
/// (`~/source/beamtalk`, `~/source/beamtalk-b`, …) and differ only in the
/// suffix, so keeping the first N chars (as this table used to do) renders
/// every row identical.
fn display_project_path(paths: &BeamtalkPaths, path: &std::path::Path, max_width: usize) -> String {
    let s = abbreviate_home(paths, path);
    let len = s.chars().count();
    if len > max_width && max_width > 1 {
        let tail: String = s.chars().skip(len - max_width + 1).collect();
        format!("…{tail}")
    } else {
        s
    }
}

/// Apply the `--status`/`--project` filters to a workspace listing.
///
/// The project filter is parsed by
/// [`ProjectFilter::parse`](super::lifecycle::ProjectFilter::parse).
/// Returns the matching rows, and how many more a single-project directory
/// filter would match with `--nested` (BT-5731).
fn apply_list_filters(
    workspaces: Vec<super::lifecycle::WorkspaceSummary>,
    status_filter: Option<super::lifecycle::WorkspaceStatus>,
    project_filter: Option<&str>,
    nested: bool,
) -> Result<(Vec<super::lifecycle::WorkspaceSummary>, usize)> {
    let project_filter = project_filter
        .map(|raw| super::lifecycle::ProjectFilter::parse(raw, nested, false))
        .transpose()?;
    let widened = project_filter
        .as_ref()
        .and_then(super::lifecycle::ProjectFilter::widened);
    let (shown, hidden): (Vec<_>, Vec<_>) = workspaces
        .into_iter()
        .filter(|ws| status_filter.is_none_or(|wanted| ws.status == wanted))
        .partition(|ws| {
            project_filter
                .as_ref()
                .is_none_or(|filter| ws.matches_project_filter(filter))
        });
    let only_with_nested = widened.map_or(0, |w| {
        hidden
            .iter()
            .filter(|ws| ws.matches_project_filter(&w))
            .count()
    });
    Ok((shown, only_with_nested))
}

/// The hint printed when a directory `--project` matched nothing but
/// `--nested` would have matched `count` workspaces.
fn nested_hint(count: usize) -> Option<String> {
    (count > 0).then(|| {
        format!("{count} workspace(s) of projects below that directory match with --nested.")
    })
}

/// One rendered row of the `workspace list` table.
struct ListRow {
    marker: &'static str,
    id: String,
    project: String,
    kind: String,
    status: super::lifecycle::WorkspaceStatus,
    port: String,
    sort_key: String,
}

/// Build table rows sorted by project path, so sibling checkouts land next
/// to each other (the listing itself is sorted by opaque hash ID).
fn build_list_rows(
    paths: &BeamtalkPaths,
    workspaces: &[super::lifecycle::WorkspaceSummary],
    current_project_root: Option<&std::path::Path>,
) -> Vec<ListRow> {
    let mut rows: Vec<ListRow> = workspaces
        .iter()
        .map(|ws| {
            let is_current = ws.project_path.as_deref().is_some_and(|ws_path| {
                current_project_root.is_some_and(|root| {
                    // Compare canonicalized paths to handle symlinks/relative paths
                    let root_canon = beamtalk_core::paths::canonicalize(root).ok();
                    let ws_canon = beamtalk_core::paths::canonicalize(ws_path).ok();
                    match (root_canon, ws_canon) {
                        (Some(a), Some(b)) => a == b,
                        _ => root == ws_path,
                    }
                })
            });

            // `-` for a release node (`ws.project_path` is `None` — see
            // `WorkspaceKind::Release`), not the original build-time path.
            let full_project = ws
                .project_path
                .as_ref()
                .map_or_else(|| "-".to_string(), |p| abbreviate_home(paths, p));

            ListRow {
                marker: if is_current { "▸" } else { "" },
                id: ws.workspace_id.clone(),
                project: full_project.clone(),
                kind: ws.kind.to_string(),
                status: ws.status,
                port: ws.port.map_or_else(|| "-".to_string(), |p| p.to_string()),
                sort_key: full_project,
            }
        })
        .collect();
    rows.sort_by(|a, b| a.sort_key.cmp(&b.sort_key).then_with(|| a.id.cmp(&b.id)));
    rows
}

/// Print the `workspace list` table and summary line.
fn print_list_table(paths: &BeamtalkPaths, mut rows: Vec<ListRow>, total: usize) {
    use super::lifecycle::WorkspaceStatus;
    use std::fmt::Write as _;

    // The KIND column carries no information when every visible row is the
    // same kind (the common case: all dev workspaces), so hide it then and
    // only show it when releases and workspaces are mixed.
    let show_kind = rows
        .first()
        .is_some_and(|first| rows.iter().any(|r| r.kind != first.kind));

    // Size the PROJECT column to the longest visible path, capped by the
    // actual terminal width so the table never wraps: every other column has
    // a fixed width, PROJECT gets what's left (at least enough for `~/…x`).
    // Piped output has no terminal size — fall back to the classic 80.
    let term_width = terminal_size::terminal_size().map_or(80, |(w, _)| w.0 as usize);
    // Field widths plus the single spaces between them.
    let fixed_width = if show_kind {
        36 + 10 // marker, workspace, kind, status, port
    } else {
        36 // marker, workspace, status, port
    };
    let max_project_width = term_width.saturating_sub(fixed_width).clamp(10, 60);
    let project_width = rows
        .iter()
        .map(|r| r.project.chars().count())
        .max()
        .unwrap_or(7)
        .min(max_project_width);
    for r in &mut rows {
        r.project = display_project_path(paths, std::path::Path::new(&r.project), project_width);
    }

    if show_kind {
        outln!(
            "{:<2} {:<14} {:<width$} {:<9} {:<10} {:<6}",
            "",
            "WORKSPACE",
            "PROJECT",
            "KIND",
            "STATUS",
            "PORT",
            width = project_width
        );
        for r in &rows {
            outln!(
                "{:<2} {:<14} {:<width$} {:<9} {:<10} {:<6}",
                r.marker,
                r.id,
                r.project,
                r.kind,
                r.status,
                r.port,
                width = project_width
            );
        }
    } else {
        outln!(
            "{:<2} {:<14} {:<width$} {:<10} {:<6}",
            "",
            "WORKSPACE",
            "PROJECT",
            "STATUS",
            "PORT",
            width = project_width
        );
        for r in &rows {
            outln!(
                "{:<2} {:<14} {:<width$} {:<10} {:<6}",
                r.marker,
                r.id,
                r.project,
                r.status,
                r.port,
                width = project_width
            );
        }
    }

    let count = |status| rows.iter().filter(|r| r.status == status).count();
    let running = count(WorkspaceStatus::Running);
    let starting = count(WorkspaceStatus::Starting);
    let stale = count(WorkspaceStatus::Stale);
    let unresponsive = count(WorkspaceStatus::Unresponsive);
    let stopped = count(WorkspaceStatus::Stopped);
    // Mention starting/stale/unresponsive workspaces only when there are some, so the
    // common line is unchanged.
    let mut counts = format!("{running} running, {stopped} stopped");
    if starting > 0 {
        let _ = write!(counts, ", {starting} starting");
    }
    if stale > 0 {
        let _ = write!(counts, ", {stale} stale");
    }
    if unresponsive > 0 {
        let _ = write!(counts, ", {unresponsive} unresponsive");
    }
    if rows.len() == total {
        outln!("\n{total} workspace(s) total ({counts})");
    } else {
        outln!(
            "\n{} workspace(s) shown ({counts}) — filtered from {total} total",
            rows.len(),
        );
    }
    if stale > 0 {
        outln!(
            "Stale workspaces' nodes exited without `workspace stop`; `beamtalk workspace prune` removes them."
        );
    }
}

/// List all workspaces with formatted output.
///
/// `status_filter` is validated by clap (a [`WorkspaceStatus`](super::lifecycle::WorkspaceStatus),
/// case-insensitive); `project_filter` (with `nested`) is parsed by
/// [`ProjectFilter::parse`](super::lifecycle::ProjectFilter::parse). Both
/// filters also apply to `--format json` output so scripts can use them too.
fn run_list(
    paths: &BeamtalkPaths,
    json: bool,
    status_filter: Option<super::lifecycle::WorkspaceStatus>,
    project_filter: Option<&str>,
    nested: bool,
) -> Result<()> {
    let listing = list_workspaces(paths)?;
    let total = listing.workspaces.len();
    let (workspaces, only_with_nested) =
        apply_list_filters(listing.workspaces, status_filter, project_filter, nested)?;
    // A workspace whose metadata.json cannot be read is never skipped
    // silently (BT-5787): warn on stderr, naming the file, with the hint
    // `workspace status` gives, and keep listing the rest. `--project`
    // narrows the warnings as it narrows the rows; `--status` cannot (an
    // unreadable workspace's status is not shown).
    let filter = project_filter
        .map(|raw| super::lifecycle::ProjectFilter::parse(raw, nested, false))
        .transpose()?;
    let unreadable: Vec<_> = listing
        .unreadable
        .iter()
        .filter(|ws| filter.as_ref().is_none_or(|f| ws.matches_project_filter(f)))
        .collect();
    for ws in &unreadable {
        errln!("{}", ws.warning());
    }
    let unreadable = unreadable.len();

    if json {
        let output = serde_json::to_string_pretty(&workspaces)
            .map_err(|e| miette::miette!("Failed to serialize workspaces: {e}"))?;
        outln!("{output}");
        return Ok(());
    }

    if workspaces.is_empty() {
        if total == 0 && unreadable > 0 {
            // A workspace exists; it just cannot be read (warned above).
            outln!("No readable workspaces ({unreadable} unreadable, see the warning above).");
        } else if total == 0 {
            outln!("No workspaces found.");
            outln!("Start a REPL to create one: beamtalk repl");
        } else {
            outln!("No workspaces match the given filters ({total} total).");
            if let Some(hint) = nested_hint(only_with_nested) {
                outln!("{hint}");
            }
        }
        return Ok(());
    }

    // Detect current project root to mark the matching workspace
    let current_project_root = std::env::current_dir()
        .ok()
        .map(|cwd| beamtalk_project::discover_project_root(&cwd));

    print_list_table(
        paths,
        build_list_rows(paths, &workspaces, current_project_root.as_deref()),
        total,
    );

    Ok(())
}

/// Delete on-disk state for stopped workspaces.
fn run_prune(
    env: &Env,
    paths: &BeamtalkPaths,
    dry_run: bool,
    project_filter: Option<&str>,
    nested: bool,
    discard_edits: bool,
) -> Result<()> {
    let report =
        super::prune_workspaces(env, paths, dry_run, project_filter, nested, discard_edits)?;

    if report.removed.is_empty() && report.failed.is_empty() {
        outln!("Nothing to prune.");
        if let Some(hint) = nested_hint(report.only_with_nested) {
            outln!("{hint}");
        }
    } else {
        for id in &report.removed {
            let note = if report.removed_unreadable.contains(id) {
                " (its metadata.json was unreadable)"
            } else {
                ""
            };
            outln!(
                "{} {id}{note}",
                if dry_run { "would remove" } else { "removed" }
            );
        }
    }
    for kept in &report.kept_edits {
        outln!("kept {}: {}", kept.workspace_id, kept.reason);
    }
    if !report.kept_edits.is_empty() {
        outln!("`--discard-edits` removes them too, with the text of their edits.");
    }
    // An unreadable workspace prune left in place is never dropped
    // silently (BT-5787).
    for unreadable in &report.kept_unreadable {
        errln!("{}", unreadable.warning());
    }

    if dry_run {
        outln!(
            "\n{} workspace(s) would be removed ({} running and {} release(s) skipped)",
            report.removed.len(),
            report.skipped_running,
            report.skipped_releases
        );
    } else {
        outln!(
            "\n{} workspace(s) pruned ({} running and {} release(s) skipped)",
            report.removed.len(),
            report.skipped_running,
            report.skipped_releases
        );
    }

    // Report every removal above before failing, so a mid-run error never
    // hides what was already deleted.
    for failure in &report.failed {
        errln!(
            "failed to remove {}: {}",
            failure.workspace_id,
            failure.error
        );
    }
    if !report.failed.is_empty() {
        return Err(miette::miette!(
            "{} workspace(s) could not be pruned",
            report.failed.len()
        ));
    }

    Ok(())
}

/// Show detailed workspace status.
fn run_status(paths: &BeamtalkPaths, name: Option<&str>) -> Result<()> {
    let detail = workspace_status(paths, name)?;

    outln!("Workspace: {}", detail.workspace_id);
    outln!("Project:   {}", detail.project_path.display());
    outln!("Status:    {}", detail.status);
    match detail.status {
        super::lifecycle::WorkspaceStatus::Stale => outln!(
            "           (its node exited without `workspace stop`; \
             `beamtalk workspace prune` removes it)"
        ),
        super::lifecycle::WorkspaceStatus::Unresponsive => outln!(
            "           (its node is alive but not answering; \
             `beamtalk workspace stop --force` kills it)"
        ),
        _ => {}
    }

    if let Some(ref node_name) = detail.node_name {
        outln!("Node:      {node_name}");
    }
    if let Some(port) = detail.port {
        outln!("Port:      {port}");
    }
    if let Some(pid) = detail.pid {
        outln!("PID:       {pid}");
    }

    // Show workspace age (creation time, not node start time)
    let now = std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .map_or(0, |d| d.as_secs());
    let age_secs = now.saturating_sub(detail.created_at);
    let hours = age_secs / 3600;
    let minutes = (age_secs % 3600) / 60;
    outln!("Age:       {hours}h {minutes}m");

    // BT-5768: one row per session with its id and connection count, so a second
    // shell can `workspace attach --session <id>`. Only a running node can answer.
    if detail.status == super::lifecycle::WorkspaceStatus::Running
        && let Some(port) = detail.port
    {
        match ask_node(paths, &detail.workspace_id, port) {
            Ok((sessions, application)) => {
                if let Some(application) = application {
                    outln!("App:       {}", super::application::in_words(&application));
                }
                print_sessions(&sessions);
            }
            Err(e) => outln!("Sessions:  (unavailable: {e})"),
        }
    }

    Ok(())
}

/// Ask a running workspace which sessions it has (BT-5768), and how the
/// project's application is (BT-7373).
///
/// Connects like any shell, which gives the probe a session of its own; that
/// session is closed before returning and left out of the answer.
fn ask_node(
    paths: &BeamtalkPaths,
    workspace_id: &str,
    port: u16,
) -> Result<(
    Vec<beamtalk_repl_protocol::SessionInfo>,
    Option<beamtalk_workspace::application::Application>,
)> {
    use crate::commands::repl::client::ReplClient;
    use beamtalk_repl_protocol::RequestBuilder;

    let node_info = super::get_node_info(paths, workspace_id)?
        .ok_or_else(|| miette::miette!("no node info for workspace '{workspace_id}'"))?;
    let cookie = super::read_workspace_cookie(paths, workspace_id)?;
    let mut client = ReplClient::connect(
        &paths.workspaces_base_dir()?,
        node_info.connect_host(),
        port,
        &cookie,
    )?;
    let own = client.session_id().map(String::from);
    let response = client.send_request(&RequestBuilder::sessions());
    let info = client.send_request(&RequestBuilder::info());
    client.close_session();
    let sessions = response?.sessions.unwrap_or_default();
    let application = info?.value.and_then(|info| {
        beamtalk_workspace::application::Application::from_json(info.get("application")?)
    });
    Ok((
        sessions
            .into_iter()
            .filter(|s| Some(&s.id) != own.as_ref())
            .collect(),
        application,
    ))
}

/// The `Sessions:` block of `workspace status`: one row per session with its id
/// and connection count (BT-5768). There is no owner column: no shell owns a session.
fn session_rows(sessions: &[beamtalk_repl_protocol::SessionInfo]) -> Vec<String> {
    sessions
        .iter()
        .map(|s| match s.connections {
            Some(1) => format!("  {}  1 connection", s.id),
            Some(n) => format!("  {}  {n} connections", s.id),
            None => format!("  {}", s.id),
        })
        .collect()
}

fn print_sessions(sessions: &[beamtalk_repl_protocol::SessionInfo]) {
    if sessions.is_empty() {
        outln!("Sessions:  none");
        return;
    }
    outln!("Sessions:  {}", sessions.len());
    for row in session_rows(sessions) {
        outln!("{row}");
    }
    outln!("           (join one with `beamtalk workspace attach <name> --session <id>`)");
}

/// Create a new workspace.
fn run_create(env: &Env, paths: &BeamtalkPaths, name: &str) -> Result<()> {
    let cwd = std::env::current_dir()
        .map_err(|e| miette::miette!("Could not determine current directory: {e}"))?;
    let project_root = beamtalk_project::discover_project_root(&cwd);

    let metadata = create_workspace(env, paths, &project_root, Some(name))?;

    outln!("Workspace '{}' created", metadata.workspace_id);
    outln!("Project:   {}", metadata.project_path.display());
    outln!(
        "\nStart a REPL session: beamtalk repl --workspace {}",
        metadata.workspace_id
    );

    Ok(())
}

/// Create a workspace and start it in the background.
///
/// Loads runtime beam paths, starts a detached BEAM node, and outputs
/// workspace ID, port, and node name for scripting/CI use.
#[expect(
    clippy::too_many_arguments,
    reason = "the resolved Env and BeamtalkPaths travel as two explicit arguments (BT-6056)"
)]
fn run_create_background(
    env: &Env,
    paths: &BeamtalkPaths,
    name: &str,
    port: u16,
    bind: Option<&str>,
    persistent: bool,
    idle_timeout: Option<u64>,
    confirm_network: bool,
) -> Result<()> {
    use crate::commands::repl::bind::{resolve_bind_addr, validate_network_binding};

    let cwd = std::env::current_dir()
        .map_err(|e| miette::miette!("Could not determine current directory: {e}"))?;
    let project_root = beamtalk_project::discover_project_root(&cwd);

    // Check if workspace already exists and is running before validating
    // startup-only flags. This avoids spurious errors when the user just
    // wants to check that a workspace is running.
    let workspace_id = super::workspace_id_for_project(&project_root, Some(name))?;
    if let Ok(true) = super::storage::workspace_exists(paths, &workspace_id)
        && let Ok(Some(info)) = super::storage::get_node_info(paths, &workspace_id)
        && super::is_node_running(paths, &info, Some(&workspace_id))
    {
        outln!("Workspace '{workspace_id}' already running");
        let has_startup_flags = bind.is_some() || port != 0 || persistent || idle_timeout.is_some();
        if has_startup_flags {
            errln!(
                "  ⚠️  Startup flags (--port, --bind, --persistent, \
                         --idle-timeout) have no effect on an already-running workspace.\n  \
                         Stop it first with `beamtalk workspace stop {name}` to restart with new settings."
            );
        }
        outln!("Node:      {}", info.node_name);
        outln!("Port:      {}", info.port);
        outln!("\nAttach a REPL: beamtalk repl --workspace {workspace_id}");
        return Ok(());
    }

    // Validate startup-only flags (only reached when we're actually starting a new node)
    let bind_addr = resolve_bind_addr(bind)?;
    validate_network_binding(bind_addr, confirm_network)?;

    // Load runtime beam paths
    let beamtalk_cli::repl_startup::DiscoveredRuntime {
        paths: beam_paths, ..
    } = beamtalk_cli::repl_startup::discover_beam_paths()?;

    // BT-3651: record the project's root package from the Rust-parsed manifest.
    let root_package: Option<String> = camino::Utf8Path::from_path(&project_root)
        .and_then(|root| {
            beamtalk_package::manifest::find_manifest(root)
                .ok()
                .flatten()
        })
        .map(|m| m.name);

    let config = super::WorkspaceConfig {
        port,
        bind_addr: Some(bind_addr),
        auto_cleanup: !persistent,
        max_idle_seconds: idle_timeout,
        log_level: "info",
        otp_app_name: None,
        root_package: root_package.as_deref(),
        hex_dep_names: &[], // No hex deps for standalone workspace CLI
        application: beamtalk_cli::repl_startup::ApplicationStart::Optional,
        caller_env: false,
        pass_env: &[],
    };

    let start = ProjectStart::begin(env, paths, &project_root, Some(name), &beam_paths)?;
    let (node_info, _is_new, workspace_id) =
        get_or_start_workspace(start, &beam_paths, &[], &config)?;

    outln!("Workspace '{workspace_id}' started");
    outln!("Node:      {}", node_info.node_name);
    outln!("Port:      {}", node_info.port);
    outln!("\nAttach a REPL: beamtalk repl --workspace {workspace_id}");

    Ok(())
}

/// `run_create`'s and `run_list`/`run_status`'s success paths now run
/// against a `BeamtalkPaths` rooted in a hermetic tempdir: each test owns its
/// home, so none can race another through a shared `~/.beamtalk`.
///
/// `run_create_background`'s "already running" short-circuit is reachable
/// today because `workspace_id_for_project(_, Some(name))` (see
/// `storage::workspace_id_for`) ignores `project_path` entirely when a name
/// is given — it just validates and returns the name — so a uniquely-named
/// on-disk fixture guarantees a workspace ID collision with nothing else.
/// Its "start a new node" path is untested here: unlike the three cases
/// above, it needs a live BEAM node (`get_or_start_workspace` shells out to a
/// real `start_detached_node`), the same live-runtime dependency as
/// `workspace/process.rs`'s live-node paths.
///
/// This function's coverage is not duplicated by a dedicated integration test
/// in this file. `get_or_start_workspace` already has its own real-BEAM `#[ignore]`d
/// coverage (`workspace/mod.rs`'s `test_get_or_start_workspace_lifecycle_integration`
/// and friends); everything this function adds on top of that call is three
/// `println!`s with no BEAM-node-dependent branching of its own, so a second
/// live-node test here would just re-pay the same real-node startup cost for
/// no new coverage.
#[cfg(test)]
mod tests {
    use super::super::lifecycle::WorkspaceStatus as ListStatus;
    use super::*;

    #[test]
    fn stop_asks_only_someone_who_sees_the_question() {
        assert!(may_ask_before_stop(false, true, true));
        // `workspace stop > log`
        assert!(!may_ask_before_stop(false, true, false));
        assert!(!may_ask_before_stop(false, false, true));
        assert!(!may_ask_before_stop(true, true, true));
    }

    fn session(id: &str, connections: Option<u64>) -> beamtalk_repl_protocol::SessionInfo {
        beamtalk_repl_protocol::SessionInfo {
            id: id.to_string(),
            connections,
        }
    }

    #[test]
    fn session_rows_show_id_and_connection_count_but_no_owner() {
        let rows = session_rows(&[
            session("session_1_aa", Some(2)),
            session("session_2_bb", Some(1)),
            session("session_3_cc", None),
        ]);
        assert_eq!(
            rows,
            vec![
                "  session_1_aa  2 connections",
                "  session_2_bb  1 connection",
                "  session_3_cc",
            ]
        );
        assert!(rows.iter().all(|r| !r.contains("owner")), "{rows:?}");
    }

    #[test]
    fn attach_accepts_a_session_flag() {
        use clap::Parser as _;
        #[derive(clap::Parser)]
        struct Cli {
            #[command(subcommand)]
            command: WorkspaceCommand,
        }
        let cli = Cli::try_parse_from(["t", "attach", "ws", "--session", "session_1_ab"])
            .expect("--session parses");
        let WorkspaceCommand::Attach { session, name, .. } = cli.command else {
            panic!("expected attach");
        };
        assert_eq!(session.as_deref(), Some("session_1_ab"));
        assert_eq!(name.as_deref(), Some("ws"));
        // Without the flag nothing changes: no session means a session of its own.
        let plain = Cli::try_parse_from(["t", "attach", "ws"]).unwrap();
        let WorkspaceCommand::Attach { session, .. } = plain.command else {
            panic!("expected attach");
        };
        assert_eq!(session, None);
    }
    use crate::commands::test_support::WorkspaceFixture;
    use crate::commands::workspace::workspace_exists;

    /// `run_create`'s foreground success path: creates a real
    /// workspace under an overridden `BEAMTALK_HOME` hermetic tempdir and
    /// confirms both the returned success and the on-disk result, exercising
    /// `run_create`'s own wrapper body (project-root discovery, the
    /// `create_workspace` call, and its println! summary) rather than just
    /// `create_workspace` itself (already covered at the `workspace::mod`
    /// level against the real directory).
    #[test]
    fn run_create_creates_workspace_under_overridden_home() {
        let env = &beamtalk_cli::env::Env::from_process();
        let tmp = tempfile::TempDir::new().expect("tempdir");
        let home_paths = BeamtalkPaths::for_root(tmp.path());
        let paths = &home_paths;

        let name = format!("run-create-test-{}", std::process::id());
        run_create(env, paths, &name).expect("run_create should succeed");

        assert!(
            workspace_exists(paths, &name).unwrap(),
            "run_create should have created the workspace on disk"
        );
    }

    /// `run_list`'s success path, both table and `--format json` output:
    /// with at least one real workspace present, exercises the non-empty
    /// table-printing loop (current-project marker detection, path
    /// abbreviation, port formatting) and the JSON-serialization branch —
    /// previously only the underlying `list_workspaces()` was covered
    /// (`workspace::mod`'s tests), not this wrapper's own body.
    #[test]
    fn run_list_succeeds_with_a_workspace_present() {
        let env = &beamtalk_cli::env::Env::from_process();
        let tmp = tempfile::TempDir::new().expect("tempdir");
        let home_paths = BeamtalkPaths::for_root(tmp.path());
        let paths = &home_paths;

        let name = format!("run-list-test-{}", std::process::id());
        run_create(env, paths, &name).expect("seed workspace should be created");

        run_list(paths, false, None, None, false).expect("table output should succeed");
        run_list(paths, true, None, None, false).expect("json output should succeed");
        // Filters that match / don't match the seeded workspace.
        run_list(paths, false, Some(ListStatus::Stopped), None, false)
            .expect("status filter should succeed");
        run_list(paths, false, None, Some(&name), false).expect("project filter should succeed");
        run_list(paths, false, None, Some("no-such-project-xyz"), false)
            .expect("non-matching filter should succeed with empty table");
        run_list(paths, true, Some(ListStatus::Running), None, false)
            .expect("json with filter should succeed");
    }

    /// The KIND column only renders when workspace and release rows are
    /// mixed. Fabricate that mix directly (a live release node can't be
    /// staged hermetically) and smoke-print it: asserts the mixed-kind
    /// branch runs without panicking, on empty and narrow inputs too.
    #[test]
    fn print_list_table_with_mixed_kinds() {
        use super::super::lifecycle::{WorkspaceKind, WorkspaceStatus, WorkspaceSummary};
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();

        let summaries = vec![
            WorkspaceSummary {
                workspace_id: "abc123def456".to_string(),
                project_path: Some(std::path::PathBuf::from("/tmp/some-project")),
                kind: WorkspaceKind::Workspace,
                status: WorkspaceStatus::Stopped,
                port: None,
                pid: None,
                created_at: Some(1_000_000),
            },
            WorkspaceSummary {
                workspace_id: "my-release".to_string(),
                project_path: None,
                kind: WorkspaceKind::Release,
                status: WorkspaceStatus::Running,
                port: Some(1234),
                pid: None,
                created_at: None,
            },
        ];
        let rows = build_list_rows(paths, &summaries, None);
        assert_eq!(rows.len(), 2);
        // Release row (sort key "-") sorts before the absolute path.
        assert_eq!(rows[0].id, "my-release");
        print_list_table(paths, rows, 2);
    }

    /// `prune` deletes stopped workspaces but never a running one: seed
    /// one of each, dry-run first (deletes nothing), then prune for real.
    #[test]
    fn run_prune_removes_stopped_and_spares_running() {
        let env = &beamtalk_cli::env::Env::from_process();
        let tmp = tempfile::TempDir::new().expect("tempdir");
        let home_paths = BeamtalkPaths::for_root(tmp.path());
        let paths = &home_paths;

        // Stopped workspace: created, never started, so no live node.
        let stopped = format!("prune-stopped-{}", std::process::id());
        run_create(env, paths, &stopped).expect("seed stopped workspace should be created");

        // Running workspace: created the same way, then given a `node.info`
        // pointing at a live listener, so it probes as running (`nonce` stays
        // `None`, so `is_node_running` trusts the TCP probe alone). This must
        // NOT use `WorkspaceFixture`: it would seed a second workspace under
        // the same home; this test writes the running workspace's files itself.
        let listener = std::net::TcpListener::bind("127.0.0.1:0").expect("bind");
        let port = listener.local_addr().expect("local_addr").port();
        let running = format!("prune-running-{}", std::process::id());
        run_create(env, paths, &running).expect("seed running workspace should be created");
        super::super::storage::save_node_info(
            paths,
            &running,
            &super::super::storage::NodeInfo {
                node_name: format!("{running}@localhost"),
                port,
                pid: std::process::id(),
                start_time: None,
                nonce: None,
                bind_addr: None,
            },
        )
        .expect("seed running node.info");
        // `listener` is held to end of scope: keeps the port accepting.

        // Dry run reports but deletes nothing.
        run_prune(env, paths, true, None, false, false).expect("dry run should succeed");
        assert!(
            workspace_exists(paths, &stopped).unwrap(),
            "dry run must not delete the stopped workspace"
        );

        // Scoped to the stopped one by --project: running is out of scope.
        run_prune(env, paths, false, Some("prune-stopped"), false, false)
            .expect("scoped prune should succeed");
        assert!(
            !workspace_exists(paths, &stopped).unwrap(),
            "stopped workspace should be pruned"
        );
        assert!(
            workspace_exists(paths, &running).unwrap(),
            "running workspace must survive prune"
        );

        // Nothing left to prune now except the running workspace.
        run_prune(env, paths, false, None, false, false).expect("second prune should succeed");
        assert!(
            workspace_exists(paths, &running).unwrap(),
            "running workspace must survive an unscoped prune too"
        );
    }

    /// BT-7095: the text of an edit that is in no file is only in the workspace's
    /// directory, so prune keeps it until it is told to delete it.
    #[test]
    fn prune_keeps_a_workspace_with_unsaved_edits_unless_told_to_discard_them() {
        let env = &beamtalk_cli::env::Env::from_process();
        let tmp = tempfile::TempDir::new().expect("tempdir");
        let paths = &BeamtalkPaths::for_root(tmp.path());
        let id = format!("prune-edits-{}", std::process::id());
        run_create(env, paths, &id).expect("create");
        let changes = super::super::storage::workspace_dir(paths, &id)
            .unwrap()
            .join("changes");
        std::fs::create_dir_all(&changes).unwrap();
        let log = |flushed: bool| {
            let line = format!(
                r#"{{"epoch":1,"intent":"durable","flushed":{flushed},"class":"Cart","selector":"total"}}"#
            );
            std::fs::write(changes.join("changes.jsonl"), line).unwrap();
        };
        let prune = |dry_run, discard| {
            super::super::prune_workspaces(env, paths, dry_run, None, false, discard).unwrap()
        };

        log(false);
        let report = prune(false, false);
        assert!(report.removed.is_empty(), "{report:?}");
        assert!(report.kept_edits[0].reason.contains("1 unsaved edit"));
        assert!(workspace_exists(paths, &id).unwrap());
        assert_eq!(prune(true, true).removed, [id.as_str()]);

        // Saved edits don't keep it.
        log(true);
        assert_eq!(prune(true, false).removed, [id.as_str()]);

        log(false);
        assert_eq!(prune(false, true).removed, [id.as_str()]);
        assert!(!workspace_exists(paths, &id).unwrap());
    }

    /// BT-5401: a workspace whose node died without `workspace stop` (its
    /// `node.info` is left, nothing listens, the PID is gone) is `stale` in
    /// `list` and `status`, every time it is asked (the first probe used to
    /// delete `node.info` and report `stopped`), and `prune` removes it.
    #[test]
    fn killed_workspace_is_stale_until_pruned() {
        use super::super::lifecycle::{WorkspaceStatus, list_workspaces, workspace_status};
        use super::super::storage::{NodeInfo, save_node_info};

        let env = &beamtalk_cli::env::Env::from_process();

        let tmp = tempfile::TempDir::new().expect("tempdir");
        let home_paths = BeamtalkPaths::for_root(tmp.path());
        let paths = &home_paths;

        let stopped = format!("stale-stopped-{}", std::process::id());
        run_create(env, paths, &stopped).expect("seed stopped workspace");
        let stale = format!("stale-killed-{}", std::process::id());
        run_create(env, paths, &stale).expect("seed stale workspace");

        // A process that has exited, identified by its start time so a
        // reused PID cannot pass for it.
        let mut child = std::process::Command::new(if cfg!(windows) { "cmd" } else { "sleep" })
            .args(if cfg!(windows) {
                &["/C", "pause"][..]
            } else {
                &["30"][..]
            })
            .stdin(std::process::Stdio::piped())
            .spawn()
            .expect("spawn child");
        let dead_pid = child.id();
        let start_time = beamtalk_workspace::pid_liveness::proc_start_time(dead_pid);
        child.kill().expect("kill child");
        child.wait().expect("reap child");
        // A port nothing listens on (BT-4058).
        let port = crate::commands::test_support::closed_port();
        save_node_info(
            paths,
            &stale,
            &NodeInfo {
                node_name: format!("{stale}@localhost"),
                port,
                pid: dead_pid,
                start_time,
                nonce: None,
                bind_addr: None,
            },
        )
        .expect("seed node.info of the killed node");

        let status_of = |id: &str| {
            list_workspaces(paths)
                .unwrap()
                .workspaces
                .into_iter()
                .find(|w| w.workspace_id == id)
                .map(|w| w.status)
        };
        assert_eq!(status_of(&stopped), Some(WorkspaceStatus::Stopped));
        assert_eq!(status_of(&stale), Some(WorkspaceStatus::Stale));
        assert_eq!(
            status_of(&stale),
            Some(WorkspaceStatus::Stale),
            "listing must not turn a crash into `stopped`"
        );
        assert_eq!(
            workspace_status(paths, Some(&stale)).unwrap().status,
            WorkspaceStatus::Stale
        );
        assert_eq!(WorkspaceStatus::Stale.to_string(), "stale");
        run_list(paths, false, Some(WorkspaceStatus::Stale), None, false)
            .expect("--status stale filters");
        // `--status` is a clap value enum: the new values parse, any case.
        assert_eq!(
            <WorkspaceStatus as clap::ValueEnum>::from_str("STALE", true),
            Ok(WorkspaceStatus::Stale)
        );
        assert_eq!(
            <WorkspaceStatus as clap::ValueEnum>::from_str("unresponsive", true),
            Ok(WorkspaceStatus::Unresponsive)
        );
        run_list(paths, false, None, None, false).expect("table with a stale row prints");

        run_prune(env, paths, false, Some("stale-killed"), false, false).expect("prune");
        assert!(
            !workspace_exists(paths, &stale).unwrap(),
            "prune removes a stale workspace"
        );
        assert!(
            workspace_exists(paths, &stopped).unwrap(),
            "scoped prune leaves the other"
        );
    }

    /// BT-6202: a node killed with `kill -9` that its parent has not reaped is
    /// a zombie. `list --format json` and `status` must say `stale` with no
    /// pid and no port, never `unresponsive` with the dead pid.
    #[cfg(any(target_os = "linux", target_os = "macos"))]
    #[test]
    fn killed_unreaped_workspace_node_is_stale_with_no_pid() {
        use super::super::lifecycle::{WorkspaceStatus, list_workspaces, workspace_status};
        use super::super::storage::{NodeInfo, save_node_info};

        let env = &beamtalk_cli::env::Env::from_process();
        let tmp = tempfile::TempDir::new().expect("tempdir");
        let home_paths = BeamtalkPaths::for_root(tmp.path());
        let paths = &home_paths;
        let name = format!("zombie-killed-{}", std::process::id());
        run_create(env, paths, &name).expect("seed workspace");

        let mut child = std::process::Command::new("sleep")
            .arg("30")
            .spawn()
            .expect("spawn stand-in node");
        let pid = child.id();
        save_node_info(
            paths,
            &name,
            &NodeInfo {
                node_name: format!("{name}@localhost"),
                port: crate::commands::test_support::closed_port(),
                pid,
                start_time: beamtalk_workspace::pid_liveness::proc_start_time(pid),
                nonce: None,
                bind_addr: None,
            },
        )
        .expect("seed node.info");
        assert_eq!(
            workspace_status(paths, Some(&name)).unwrap().status,
            WorkspaceStatus::Unresponsive,
            "alive but silent before the kill"
        );

        // SIGKILL and do NOT wait: the child stays a zombie until reaped.
        // SAFETY: kill(2) on a child this test spawned.
        assert_eq!(unsafe { libc::kill(pid.cast_signed(), libc::SIGKILL) }, 0);
        let deadline = std::time::Instant::now() + std::time::Duration::from_secs(10);
        while beamtalk_workspace::pid_liveness::is_process_alive(pid) {
            assert!(std::time::Instant::now() < deadline, "child never died");
            std::thread::yield_now();
        }

        let row = list_workspaces(paths)
            .unwrap()
            .workspaces
            .into_iter()
            .find(|w| w.workspace_id == name)
            .expect("listed");
        assert_eq!(row.status, WorkspaceStatus::Stale);
        assert_eq!(row.pid, None, "a killed node has no pid");
        assert_eq!(row.port, None);
        let detail = workspace_status(paths, Some(&name)).unwrap();
        assert_eq!(detail.status, WorkspaceStatus::Stale);
        assert_eq!(detail.pid, None);
        child.wait().expect("reap");
    }

    /// BT-5401 review: a node whose process is alive but whose port does not
    /// answer is `unresponsive`, not `stale`. Prune spares it (its directory
    /// is in use), plain `stop` explains, and `stop --force` kills it.
    #[cfg(unix)]
    #[test]
    fn hung_workspace_is_unresponsive_and_survives_prune() {
        use super::super::lifecycle::{WorkspaceStatus, workspace_status};
        use super::super::shutdown::stop_workspace;
        use super::super::storage::{NodeInfo, get_node_info, save_node_info};

        let env = &beamtalk_cli::env::Env::from_process();

        let tmp = tempfile::TempDir::new().expect("tempdir");
        let home_paths = BeamtalkPaths::for_root(tmp.path());
        let paths = &home_paths;
        let hung = format!("hung-{}", std::process::id());
        run_create(env, paths, &hung).expect("seed workspace");

        let mut child = std::process::Command::new("sleep")
            .arg("30")
            .spawn()
            .expect("spawn stand-in node");
        let pid = child.id();
        save_node_info(
            paths,
            &hung,
            &NodeInfo {
                node_name: format!("{hung}@localhost"),
                port: crate::commands::test_support::closed_port(),
                pid,
                start_time: beamtalk_workspace::pid_liveness::proc_start_time(pid),
                nonce: None,
                bind_addr: None,
            },
        )
        .expect("seed node.info");

        assert_eq!(
            workspace_status(paths, Some(&hung)).unwrap().status,
            WorkspaceStatus::Unresponsive
        );
        run_prune(env, paths, false, Some("hung-"), false, false).expect("prune");
        assert!(
            workspace_exists(paths, &hung).unwrap(),
            "prune spares a hung node's workspace"
        );

        let err = stop_workspace(env, paths, Some(&hung), false, None)
            .unwrap_err()
            .to_string();
        assert!(err.contains("not responding"), "got: {err}");
        stop_workspace(env, paths, Some(&hung), true, None)
            .expect("stop --force kills a hung node");
        // BT-6246: force-stop returns once the process is dead to
        // `is_process_alive` (a zombie with a released address space counts
        // as dead), which can be just before the parent can reap it. Wait for
        // the exit with a bound rather than sampling `try_wait` once.
        let deadline = std::time::Instant::now() + std::time::Duration::from_secs(10);
        let status = loop {
            if let Some(status) = child.try_wait().unwrap() {
                break Some(status);
            }
            if std::time::Instant::now() >= deadline {
                break None;
            }
            std::thread::sleep(std::time::Duration::from_millis(10));
        };
        let status = status.expect("the hung process was killed");
        {
            use std::os::unix::process::ExitStatusExt;
            assert_eq!(status.signal(), Some(9), "killed by SIGKILL: {status:?}");
        }
        assert!(
            get_node_info(paths, &hung).unwrap().is_none(),
            "node.info cleaned up"
        );
        let _ = child.wait();
    }

    /// BT-5423, BT-5731: a directory `--project` names the project that
    /// contains it — the same walk up to `beamtalk.toml` a workspace records
    /// its project with — and matches that project only, from its root or a
    /// subdirectory. A parent of several projects matches none of them
    /// unless `--nested` is given. `list` and `prune` share this filter.
    #[test]
    fn project_filter_names_the_enclosing_project() {
        use super::super::lifecycle::{
            ProjectFilter, WorkspaceKind, WorkspaceStatus, WorkspaceSummary,
        };

        let tmp = tempfile::TempDir::new().expect("tempdir");
        let parent = beamtalk_core::paths::canonicalize(tmp.path()).expect("canonical");
        let project = |name: &str| {
            let root = parent.join(name);
            std::fs::create_dir_all(root.join("src").join("deep")).expect("dirs");
            std::fs::write(
                root.join("beamtalk.toml"),
                format!("[package]\nname = \"{name}\"\nversion = \"0.1.0\"\n"),
            )
            .expect("manifest");
            root
        };
        let app = project("app");
        let other = project("other");
        // `/u/app` vs `/u/app2`: a string prefix, a different project.
        let app2 = project("app2");
        // A project nested inside `app`'s tree is its own project.
        let inner = app.join("examples").join("inner");
        std::fs::create_dir_all(&inner).expect("inner");
        std::fs::write(
            inner.join("beamtalk.toml"),
            "[package]\nname = \"inner\"\nversion = \"0.1.0\"\n",
        )
        .expect("manifest");

        let row = |id: &str, path: &std::path::Path| WorkspaceSummary {
            workspace_id: id.to_string(),
            project_path: Some(path.to_path_buf()),
            kind: WorkspaceKind::Workspace,
            status: WorkspaceStatus::Stopped,
            port: None,
            pid: None,
            created_at: Some(0),
        };
        let rows = vec![
            row("app", &app),
            row("app2", &app2),
            row("other", &other),
            row("inner", &inner),
        ];
        let matched = |dir: &std::path::Path, nested: bool| {
            let (shown, _) =
                apply_list_filters(rows.clone(), None, Some(dir.to_str().unwrap()), nested)
                    .expect("filter");
            let mut ids: Vec<String> = shown.into_iter().map(|w| w.workspace_id).collect();
            ids.sort();
            ids
        };

        assert_eq!(matched(&app, false), ["app"], "from the project root");
        assert_eq!(
            matched(&app.join("src").join("deep"), false),
            ["app"],
            "from a subdirectory: the enclosing project"
        );
        assert_eq!(
            matched(&parent, false),
            Vec::<String>::new(),
            "a parent of several projects is not one of them"
        );
        assert_eq!(
            matched(&parent, true),
            ["app", "app2", "inner", "other"],
            "--nested matches every project below the directory"
        );
        assert_eq!(
            matched(&app, true),
            ["app", "inner"],
            "--nested from a root includes projects nested in it, not a string-prefix sibling"
        );

        assert_eq!(
            matched(&app.join("src").join("deep"), true),
            ["app"],
            "--nested from a subdirectory still includes the enclosing project"
        );
        let (_, only_with_nested) =
            apply_list_filters(rows.clone(), None, Some(parent.to_str().unwrap()), false)
                .expect("filter");
        assert_eq!(
            only_with_nested, 4,
            "the --nested hint counts what it would add"
        );

        // `.` resolves against the cwd like "$PWD" does.
        let cwd = std::env::current_dir().unwrap();
        assert_eq!(
            ProjectFilter::parse(".", false, false).unwrap(),
            ProjectFilter::parse(cwd.to_str().unwrap(), false, false).unwrap()
        );
        // A bare word stays a plain case-insensitive substring.
        assert_eq!(
            ProjectFilter::parse("MyApp", false, true).unwrap(),
            ProjectFilter::Substring("myapp".to_string())
        );
        // A path that does not exist stays as typed for `list`, but is an
        // error for `prune` (strict) and with `--nested`.
        assert_eq!(
            ProjectFilter::parse("./no-such-dir-xyz", false, false).unwrap(),
            ProjectFilter::Substring("./no-such-dir-xyz".to_string())
        );
        assert!(ProjectFilter::parse("./no-such-dir-xyz", false, true).is_err());
        assert!(ProjectFilter::parse("./no-such-dir-xyz", true, false).is_err());
        assert!(ProjectFilter::parse("myapp", true, false).is_err());
    }

    /// Sibling checkouts must stay distinguishable: the table keeps the
    /// path TAIL (`…/source/beamtalk-b`), never the shared head.
    #[test]
    fn display_project_path_keeps_distinguishing_tail() {
        use std::path::PathBuf;

        // The home directory is a value in the paths now, so the assertions
        // below always run, wherever the test does.
        let home = PathBuf::from("/Users/james");
        let paths = BeamtalkPaths::resolve(&beamtalk_cli::env::Env::from_pairs([(
            "HOME",
            home.as_os_str(),
        )]));

        // `~`-abbreviation applies when under $HOME.
        let p: PathBuf = home.join("source/beamtalk-b");
        assert_eq!(
            display_project_path(&paths, &p, 60),
            "~/source/beamtalk-b",
            "short paths keep the full abbreviated form"
        );
        // Narrow width cuts the head, keeps the tail.
        let shown = display_project_path(&paths, &p, 10);
        assert!(
            shown.starts_with('…') && shown.ends_with("eamtalk-b"),
            "narrow width must keep the tail, got: {shown}"
        );

        // A sibling directory that merely shares a string prefix with
        // $HOME (`/Users/james2/…` vs `/Users/james`) must NOT abbreviate.
        let home_str = home.to_str().unwrap();
        let sibling = PathBuf::from(format!("{home_str}2/some-project"));
        assert!(
            !display_project_path(&paths, &sibling, 60).starts_with('~'),
            "sibling prefix must not abbreviate, got: {}",
            display_project_path(&paths, &sibling, 60)
        );

        // Non-home paths are never `~`-prefixed, but still tail-truncated.
        let p = PathBuf::from("/private/tmp/beamtalk-parity-cwd-12345");
        let shown = display_project_path(&paths, &p, 20);
        assert!(
            shown.starts_with('…'),
            "long non-home path must truncate from the left, got: {shown}"
        );
        assert!(
            !display_project_path(&paths, &p, 60).starts_with('~'),
            "non-home path must not gain a ~ prefix"
        );
    }

    /// `run_status`'s success path: with a real workspace present,
    /// exercises this wrapper's own body (age calculation, conditional
    /// node/port/pid lines) rather than just the underlying
    /// `workspace_status()` (already covered in `workspace::mod`'s tests).
    #[test]
    fn run_status_succeeds_for_an_existing_workspace() {
        let env = &beamtalk_cli::env::Env::from_process();
        let tmp = tempfile::TempDir::new().expect("tempdir");
        let home_paths = BeamtalkPaths::for_root(tmp.path());
        let paths = &home_paths;

        let name = format!("run-status-test-{}", std::process::id());
        run_create(env, paths, &name).expect("seed workspace should be created");

        run_status(paths, Some(&name)).expect("status should succeed for an existing workspace");
    }

    #[test]
    fn run_create_background_already_running_short_circuits() {
        let env = &beamtalk_cli::env::Env::from_process();
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let listener = std::net::TcpListener::bind("127.0.0.1:0").expect("bind");
        let port = listener.local_addr().expect("local_addr").port();
        let fixture = WorkspaceFixture::new(paths, "cli-already-running", port, std::process::id());

        // `port: 0` / no startup flags: the "already running" branch returns
        // before any of them would matter.
        run_create_background(env, paths, &fixture.id, 0, None, false, None, false)
            .expect("already-running workspace should short-circuit to Ok");
    }

    #[test]
    fn run_create_background_already_running_warns_on_ignored_startup_flags() {
        let env = &beamtalk_cli::env::Env::from_process();
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let listener = std::net::TcpListener::bind("127.0.0.1:0").expect("bind");
        let port = listener.local_addr().expect("local_addr").port();
        let fixture =
            WorkspaceFixture::new(paths, "cli-already-running-flags", port, std::process::id());

        // Passing --persistent against an already-running workspace hits the
        // "startup flags have no effect" warning branch, but still succeeds.
        run_create_background(env, paths, &fixture.id, 0, None, true, None, false)
            .expect("already-running workspace should short-circuit to Ok even with flags set");
    }
}
