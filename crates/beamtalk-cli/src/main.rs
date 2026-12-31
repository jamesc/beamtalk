// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Beamtalk compiler command-line interface.
//!
//! This is the main entry point for the `beamtalk` command.

// BT-6953: `println!` and `eprintln!` panic when the reader has gone away.
// Write through `beamtalk_process::console` instead.
#![warn(clippy::print_stdout, clippy::print_stderr)]

use beamtalk_process::{errln, outln};
use clap::{ArgAction, Parser, Subcommand};
use miette::Result;
use std::path::PathBuf;

/// BEAM bytecode compiler integration (Core Erlang → `.beam`).
pub mod beam_compiler;
/// CLI subcommand implementations (build, repl, test, etc.).
mod commands;
/// Diagnostic formatting for compiler errors and warnings.
mod diagnostic;
/// Shared path utilities (`~/.beamtalk/` and workspace directories).
mod paths;

/// Beamtalk: A Smalltalk-inspired language for the BEAM VM
#[derive(Debug, Parser)]
#[command(name = "beamtalk")]
#[command(version = beamtalk_repl_protocol::handshake::build_id(), about, long_about = None)]
struct Cli {
    /// Increase logging verbosity (-v: debug, -vv+: trace)
    #[arg(short, long, action = ArgAction::Count, global = true)]
    verbose: u8,

    /// Run as if started in this directory (like `git -C`); a leading `~` is
    /// expanded. Applied before anything reads the current directory.
    #[arg(short = 'C', value_name = "DIR")]
    change_dir: Option<String>,

    /// Print the installation prefix (sysroot) and exit
    #[arg(long)]
    print_sysroot: bool,

    #[command(subcommand)]
    command: Option<Command>,
}

/// `beamtalk repl --log-level`'s default; not sent to a remote REPL.
const REPL_DEFAULT_LOG_LEVEL: &str = "info";

/// Available CLI subcommands.
#[derive(Debug, Subcommand)]
enum Command {
    /// Compile Beamtalk source files to BEAM bytecode
    Build {
        /// Source file or directory to compile
        #[arg(default_value = ".")]
        path: String,

        /// Allow @primitive pragmas in non-stdlib code (advanced FFI use)
        #[arg(long)]
        allow_primitives: bool,

        /// Compile in stdlib mode (enables @primitive without warnings)
        #[arg(long)]
        stdlib_mode: bool,

        #[command(flatten)]
        warnings: commands::WarningFlags,

        /// Force recompilation of all files, bypassing change detection
        #[arg(long)]
        force: bool,

        #[command(flatten)]
        optimize: commands::OptimizeFlag,

        /// Package the project and its dependencies as a single-file executable
        /// escript (ADR 0099)
        #[arg(long)]
        escript: bool,

        /// Entry point for `--escript`, as `"ClassName selector"`
        /// (e.g. `"Greeter main:"`)
        #[arg(long, value_name = "ClassName selector")]
        entry: Option<String>,

        /// Output format: `json` prints one JSON document (diagnostics and a
        /// summary) on stdout; human output stays on stderr
        #[arg(long, default_value = "text")]
        format: commands::OutputFormat,

        /// Output filename for `--escript` (defaults to the package name)
        #[arg(short = 'o', long)]
        output: Option<String>,
    },

    /// Assemble a standard OTP release, bootable with `erl -boot` (ADR 0125)
    Release {
        /// Project directory to release
        #[arg(default_value = ".")]
        path: String,

        /// Override the release output directory (defaults to
        /// `_build/release/<name>-<vsn>/`)
        #[arg(long)]
        output: Option<String>,

        /// Force recompilation of all files, bypassing change detection
        #[arg(long)]
        force: bool,

        /// Replace a pre-existing --output directory that lacks the
        /// `.beamtalk-release` marker, provided it is release-shaped (a
        /// `releases/` directory and only bin/, lib/, releases/, erts-*/ at
        /// the top level); any other non-empty directory is still refused
        #[arg(long)]
        force_output: bool,

        /// Skip bundling this machine's ERTS (slim image; requires a host
        /// OTP install within the artifact's `required_otp` range)
        #[arg(long)]
        no_include_erts: bool,

        /// Run the shape-compatibility preflight (ADR 0125 §2.3) against a
        /// previously built release directory or `.tar.gz`/`.tgz` tarball,
        /// after this build finishes. Exits non-zero if it finds an
        /// unmigrated shape change.
        #[arg(long, value_name = "PREV_RELEASE_DIR_OR_TARBALL")]
        upgrade_from: Option<String>,
    },

    /// Compile the standard library (`stdlib/src/*.bt` → `runtime/apps/beamtalk_stdlib/ebin/`)
    #[command(hide = true)]
    BuildStdlib {
        /// Suppress per-file compilation output
        #[arg(long, short)]
        quiet: bool,

        #[command(flatten)]
        warnings: commands::WarningFlags,
    },

    /// Compile and run a Beamtalk program
    ///
    /// Script mode: `beamtalk run ClassName selector` — starts a workspace in run mode
    /// (no REPL server), calls ClassName>>selector, exits when it returns.
    ///
    /// Service mode: `beamtalk run .` — starts a persistent workspace with the
    /// package's `[application]` supervisor and returns the shell (service keeps running).
    Run {
        /// Class name for script mode (e.g. `Main`), or `.` for service mode
        #[arg(default_value = ".")]
        class_or_dot: String,

        /// Selector to call in script mode — unary (`run`) or a single
        /// arity-1 keyword (`main:`) that receives the program arguments
        selector: Option<String>,

        /// Arguments for a `main:`-style entry, delivered as a `List(String)`
        /// (ADR 0099). Bare words need no `--`; use `--` to shield flag-shaped
        /// tokens (e.g. `beamtalk run Greeter main: -- --verbose`).
        #[arg(trailing_var_arg = true, allow_hyphen_values = true)]
        args: Vec<String>,

        /// Dispatch the entry into the project's live shared workspace over the
        /// REPL protocol instead of starting a fresh run-mode node.
        /// The workspace must already be running (`beamtalk repl` / `beamtalk run .`).
        #[arg(long)]
        connect: bool,

        /// Connect to a specific workspace by name (implies `--connect`);
        /// disambiguates when a project has more than one running workspace.
        #[arg(long)]
        workspace: Option<String>,

        /// On an uncaught error, list every stack frame (hidden ones included)
        /// with the raw `module:function/arity` beside each display name.
        /// Put it before the program arguments: after the first one it is
        /// passed to the program.
        #[arg(long)]
        raw_mfa: bool,

        /// Build as a release does. Script and service modes default to a
        /// development build, as `build` does.
        #[command(flatten)]
        optimize: commands::OptimizeFlag,
    },

    /// Create a new Beamtalk project (library by default, --app for application)
    New {
        /// Name of the project to create
        name: String,

        /// Create an application project with supervisor and Main entry point
        #[arg(long)]
        app: bool,
    },

    /// Remove generated build artifacts (never source)
    ///
    /// By default removes the project's `_build/<profile>/` output (compiled
    /// BEAM, generated `beamtalk_classes.hrl`, native `ebin`/`include`) and the
    /// type cache. Paths are resolved through the build layout, so source,
    /// `native/` source, and `beamtalk.toml` are never touched.
    Clean {
        /// Also remove fetched/compiled dependency artifacts (`_build/deps/`)
        #[arg(long)]
        deps: bool,

        /// Remove everything, including shared caches (the whole `_build/`)
        #[arg(long)]
        all: bool,

        /// List what would be removed without deleting anything
        #[arg(long)]
        dry_run: bool,
    },

    /// Start an interactive REPL
    ///
    /// With an `ssh://[user@]host[:port]/<dir>` address, runs
    /// `beamtalk -C <dir> repl` on that host over the system `ssh` instead
    /// (ADR 0165), passing on the options given here.
    Repl {
        /// Run the REPL on a remote host: `ssh://[user@]host[:port]/<dir>`.
        /// `<dir>` is relative to the remote home directory; `//<dir>` is
        /// absolute
        #[arg(value_name = "SSH_ADDRESS")]
        address: Option<String>,

        /// The remote `beamtalk` program for an `ssh://` address (default:
        /// `beamtalk` on the remote PATH, or `BEAMTALK_REMOTE_COMMAND`)
        #[arg(long, value_name = "PATH", requires = "address")]
        remote_command: Option<String>,

        /// Port for the REPL backend (default: 0 = OS-assigned, or `BEAMTALK_REPL_PORT` env var)
        #[arg(long)]
        port: Option<u16>,

        /// Node name for Erlang distribution (default: `BEAMTALK_NODE_NAME` env var)
        #[arg(long)]
        node: Option<String>,

        /// Start node in foreground instead of detached workspace (for debugging).
        /// Auto-compiles the package like the workspace path, but has no
        /// workspace to name, persist or time out, so it conflicts with
        /// `--workspace`, `--persistent`, `--ephemeral` and `--idle-timeout`.
        #[arg(
            long,
            conflicts_with_all = ["workspace", "persistent", "ephemeral", "idle_timeout", "pass_env"]
        )]
        foreground: bool,

        /// Explicit workspace name (default: auto-detect from current directory)
        #[arg(long)]
        workspace: Option<String>,

        /// Disable auto-cleanup (workspace persists even when idle)
        #[arg(long, conflicts_with = "ephemeral")]
        persistent: bool,

        /// Request automatic cleanup of detached workspace on REPL exit (ephemeral mode).
        /// In detached workspace mode (default, without --foreground), attempts to stop the associated BEAM node when the REPL session ends; failures are logged to stderr.
        #[arg(long, short = 'e')]
        ephemeral: bool,

        /// Maximum idle timeout in seconds before auto-cleanup (default: 14400 = 4 hours)
        /// Can also be set via `BEAMTALK_WORKSPACE_TIMEOUT` environment variable
        #[arg(long)]
        idle_timeout: Option<u64>,

        /// Disable colored output (also respects `NO_COLOR` environment variable)
        #[arg(long)]
        no_color: bool,

        /// Bind address for the REPL WebSocket server.
        /// Use "tailscale" to auto-detect Tailscale interface,
        /// or an IP address like "192.168.1.5" or "0.0.0.0".
        /// Default: 127.0.0.1 (localhost only)
        #[arg(long)]
        bind: Option<String>,

        /// Suppress the safety warning when binding to a non-loopback address
        #[arg(long)]
        confirm_network: bool,

        /// Set the OTP logger level for the workspace node
        /// (emergency|alert|critical|error|warning|notice|info|debug)
        #[arg(long, default_value = REPL_DEFAULT_LOG_LEVEL)]
        log_level: String,

        #[command(flatten)]
        application: commands::workspace::application::ApplicationArgs,
    },

    /// Check source files for errors without compiling
    ///
    /// Runs lexing, parsing, and the full semantic checker — type inference,
    /// annotation and `@expect` handling, cross-file alias/protocol
    /// resolution, and visibility checks — and then lowers the code of each
    /// file in memory, for the mistakes that only code generation refuses. It
    /// fails on the same errors `beamtalk build` reports for those phases,
    /// and it checks files at the same time, on every core.
    ///
    /// Runs build's setup (environment, dependency resolution, analysis).
    /// Does not emit bytecode: no `.core`/`.beam` files are written for
    /// Beamtalk sources, the post-codegen verifier does not run, and no OTP
    /// packaging (`.app` file, corpus) is produced. The package's own
    /// `native/*.erl` is compiled first so its `-spec`s type FFI calls the
    /// same on a clean tree as after a build; a passing check still does not
    /// guarantee `beamtalk build` succeeds.
    Check {
        /// Source file or directory to check
        #[arg(default_value = ".")]
        path: String,

        #[command(flatten)]
        warnings: commands::WarningFlags,

        /// Output format: `json` prints one JSON document (diagnostics and a
        /// summary) on stdout; human output stays on stderr
        #[arg(long, default_value = "text")]
        format: commands::OutputFormat,
    },

    /// Format Beamtalk source files in-place
    Fmt {
        /// Source files or directories to format
        #[arg(default_value = ".")]
        paths: Vec<String>,
    },

    /// Check Beamtalk source formatting without modifying files
    ///
    /// Prints a unified diff for every file that would change and exits
    /// non-zero if any files need reformatting.
    FmtCheck {
        /// Source files or directories to check
        #[arg(default_value = ".")]
        paths: Vec<String>,
    },

    /// Run style/redundancy lint checks on source files
    Lint {
        /// Source file or directory to lint
        #[arg(default_value = ".")]
        path: String,

        /// Output format for lint diagnostics
        #[arg(long, default_value = "text")]
        format: commands::OutputFormat,

        /// Treat type/DNU warnings and hints as errors — fail on the same
        /// live-recheck diagnostics a REPL `load-project` rejects (BT-4334).
        /// Without it, lint only fails on lint-severity diagnostics. Unlike
        /// the compile commands' flag of the same name, this covers lint
        /// findings and live-recheck diagnostics, not compiler warnings.
        #[arg(long)]
        warnings_as_errors: bool,
    },

    /// Manage workspaces (list, stop, status, attach, transcript, logs, create, prune)
    Workspace {
        #[command(subcommand)]
        action: commands::workspace::cli::WorkspaceCommand,
    },

    /// Open the IDE on the current project in the browser
    ///
    /// Starts the project's workspace, or uses the running one, and the IDE for
    /// it on this machine only. Ctrl+C stops the IDE; the workspace goes on. If
    /// the IDE runs already, its page is opened.
    ///
    /// The IDE is taken from `--ide-dir`, from `dist-liveview` in Beamtalk's own
    /// source tree, or from the download of this version, which is offered the
    /// first time.
    Ide(commands::ide::IdeArgs),

    /// Run `.btscript` expression tests (assertions via `// =>`)
    #[command(name = "test-script", alias = "test-stdlib", hide = true)]
    TestScript {
        /// File or directory containing .btscript test files
        #[arg(default_value = "bootstrap-test")]
        path: String,

        #[command(flatten)]
        flags: commands::TestCommandFlags,
    },

    /// Run the metamorphic testing harness: apply semantics-preserving AST
    /// transforms to `.btscript` `// =>` expressions and assert the
    /// transformed variant still evaluates to the same expected result
    #[command(hide = true)]
    TestMetamorphic {
        /// File or directory containing .btscript test files
        #[arg(default_value = "bootstrap-test")]
        path: String,

        #[command(flatten)]
        flags: commands::TestCommandFlags,
    },

    /// Run the examples of Markdown pages, or with `--doc-comments` of `///` comments
    /// (` ```beamtalk ` blocks with `// =>` assertions)
    #[command(hide = true)]
    TestDocs {
        /// Markdown files or directories of them; with `--doc-comments`, `.bt`
        /// files or directories, walked recursively, whose package is built
        /// and loaded
        #[arg(default_value = ".")]
        paths: Vec<String>,

        /// File of `<page path><TAB><count>` budgets for `btskip`-marked (not run) blocks;
        /// a page whose count differs from its line fails
        #[arg(long)]
        skip_budget: Option<String>,

        /// Judge every line of the skip budget, not only those under the given paths: for the
        /// full run that owns the budget file, so a line for a page no longer run fails
        #[arg(long, requires = "skip_budget")]
        full_budget: bool,

        /// Read the `///` doc comments of `.bt` files instead of Markdown pages (BT-6176):
        /// only blocks with a `// =>` line are examples, each in a session of its own
        #[arg(long)]
        doc_comments: bool,

        /// Directory of `.bt` fixture files (named receivers such as `Counter`) loaded
        /// into every `--doc-comments` session
        #[arg(long, requires = "doc_comments")]
        fixtures: Option<String>,

        #[command(flatten)]
        flags: commands::TestCommandFlags,
    },

    /// Run `BUnit` tests — discover and run `TestCase` subclasses
    Test {
        /// Test file or directory containing .bt test files.
        ///
        /// A directory covers everything below it, except a folder that holds
        /// another project (its own `beamtalk.toml`) when the directory lies in
        /// a project. Name that folder to test it.
        #[arg(default_value = "test")]
        path: String,

        #[command(flatten)]
        warnings: commands::WarningFlags,

        #[command(flatten)]
        optimize: commands::OptimizeFlag,

        /// Max concurrent test classes. 0 = auto (scheduler count), 1 = sequential.
        #[arg(long, short = 'j', default_value = "0")]
        jobs: usize,

        #[command(flatten)]
        shown: commands::test::ShownFlags,

        /// Profile the run and report the methods that cost the most (the
        /// slowest by total time, with call counts and times). Counts actor
        /// sends of the `BUnit` run; native `EUnit` modules are not profiled. In
        /// `--format json` the report is the document's `profile`.
        #[arg(long)]
        profile: bool,

        /// Also write the `BUnit` run to this file as `JUnit` XML (one suite per
        /// class, one case per test with its time), for CI's slowest-test summary
        #[arg(long, value_name = "PATH")]
        junit: Option<camino::Utf8PathBuf>,

        /// Output format: `json` prints one JSON document (per-test results
        /// and a summary) on stdout; the human report moves to stderr
        #[arg(long, default_value = "text")]
        format: commands::OutputFormat,

        #[command(flatten)]
        property: commands::test::PropertyFlags,
    },

    /// Check environment setup (Erlang, runtime, stdlib)
    Doctor {
        /// Include developer toolchain checks (rebar3, just, rustc)
        #[arg(long)]
        dev: bool,
    },

    /// Refresh or check the generated part of AGENTS.md and copilot-instructions.md
    Agents {
        #[command(subcommand)]
        action: commands::agents::AgentsCommand,
    },

    /// Manage package dependencies (add, list, update)
    Deps {
        #[command(subcommand)]
        action: commands::deps::cli::DepsCommand,
    },

    /// Show, set, or bump the package version in beamtalk.toml
    ///
    /// No arguments prints the current version. `beamtalk version X.Y.Z`
    /// sets it exactly (must be greater than the current version).
    /// `beamtalk version bump patch|minor|major` increments the
    /// corresponding segment. Distinct from clap's own `--version`/`-V` flag.
    Version {
        /// `X.Y.Z`, or `bump patch|minor|major`. Omit to print the current version.
        #[arg(trailing_var_arg = true)]
        args: Vec<String>,
    },

    /// Tag and publish a release to the package registry
    ///
    /// Tags the current `beamtalk.toml` version, pushes the tag to `origin`,
    /// and records the release in the package registry index.
    Publish {
        /// Print the tag name and registry index diff without tagging or pushing anything
        #[arg(long)]
        dry_run: bool,

        /// Record a release whose tag is already on `origin`: make no tag, only
        /// write the registry index entry, from the `beamtalk.toml` of the tagged commit
        #[arg(long)]
        resume: bool,
    },

    /// Render the package registry index as a static site
    ///
    /// A read-only view of the registry index — no server, mirroring
    /// `beamtalk doc --site`. Distinct from `beamtalk deps`, which consumes
    /// registry dependencies rather than rendering the index itself.
    Registry {
        #[command(subcommand)]
        action: commands::registry::cli::RegistryCommand,
    },

    /// Generate code from Beamtalk sources (native Erlang stubs, FFI stubs)
    Generate {
        #[command(subcommand)]
        action: commands::generate::cli::GenerateCommand,
    },

    /// Generate HTML API documentation from source files
    Doc {
        /// Source file or directory containing .bt files.
        ///
        /// A directory covers everything below it, except a folder that holds
        /// another project (its own `beamtalk.toml`) when the directory lies in
        /// a project. Name that folder to document it.
        #[arg(default_value = "src")]
        path: String,

        /// Output directory for generated HTML (default: `docs/api`, for both
        /// API-only mode and `--site`)
        #[arg(long, default_value = "docs/api")]
        output: String,

        /// Build full documentation site (landing page + API docs + prose docs)
        #[arg(long)]
        site: bool,

        /// Directory containing prose documentation markdown files (only
        /// used with `--site`)
        #[arg(long, default_value = "docs", requires = "site")]
        docs_path: String,
    },

    /// Report type coverage statistics per class and per file
    ///
    /// Walks the `TypeMap` produced by type inference and reports what percentage of
    /// expressions have non-Dynamic types. Useful for tracking type adoption progress
    /// and gating CI on coverage regressions.
    TypeCoverage {
        /// Source file or directory to analyse
        #[arg(default_value = ".")]
        path: String,

        /// Show each Dynamic expression with `file:line:col` and reason
        #[arg(long)]
        detail: bool,

        /// Output format (text or json)
        #[arg(long, default_value = "text")]
        format: commands::OutputFormat,

        /// Exit non-zero if total coverage < N% (CI ratchet)
        #[arg(long)]
        at_least: Option<f64>,

        /// Filter to a specific class
        #[arg(long = "class")]
        class_filter: Option<String>,
    },

    /// Warm the shared OTP type-spec cache, without a project
    ///
    /// Extracts Erlang FFI type specs for the running OTP installation into
    /// the shared, OTP-version-keyed cache `beamtalk build`/`beamtalk lint`
    /// read from (ADR 0075) — a no-op when it's already warm for
    /// the current OTP/ERTS version. Intended for background warming (see
    /// `.claude/hooks/worktree-init.sh` in remote sessions), not interactive
    /// use — exits 0 for every extraction outcome, even if the runtime
    /// isn't built yet (see `run()`'s doc comment for the one exception).
    #[command(hide = true)]
    WarmOtpCache,

    /// Print the declared OTP support window (ADR 0125 §3.1) as a JSON
    /// array of majors, e.g. `["28","29"]`
    ///
    /// The single consumer of `otp-support.toml` for CI: `just otp-matrix`
    /// runs this and feeds the result to `ci.yml`'s `matrix.otp`, so the
    /// workflow never hardcodes the window itself.
    #[command(hide = true)]
    OtpMatrix,

    /// Start a program and return without waiting, leaving it with no live parent
    ///
    /// Internal: how `beamtalk repl` starts a workspace node on Windows so a
    /// kill of the REPL's process tree does not reach it (BT-5966).
    #[command(hide = true)]
    SpawnOrphan {
        /// The program and its arguments
        #[arg(trailing_var_arg = true, allow_hyphen_values = true, num_args = 1..)]
        argv: Vec<std::ffi::OsString>,
    },
}

/// The default stack size (1 MiB on Windows) is too small for deep AST recursion
/// when compiling large stdlib test suites. Spawn a thread with 8 MiB and run
/// everything there so every platform gets the same headroom.
const STACK_SIZE: usize = 8 * 1024 * 1024;

/// The `tracing` targets that `-v` turns on: this binary's own modules and
/// every in-process Beamtalk library that emits events. A target is a Rust
/// module path, and the filter matches it by its first characters:
/// `beamtalk::` is this binary alone, `beamtalk` would be every library too.
const VERBOSE_TRACING_TARGETS: &[&str] = &[
    "beamtalk::",
    "beamtalk_cli",
    "beamtalk_core",
    "beamtalk_codegen",
    "beamtalk_desktop_broker",
    "beamtalk_language_service",
    "beamtalk_lint",
    "beamtalk_package",
    "beamtalk_project",
    "beamtalk_repl",
    "beamtalk_repl_protocol",
    "beamtalk_workspace",
];

/// Options for the top-level error report handler.
///
/// `wrap_lines` is whether stderr is a terminal. When it is not (a pipe, a
/// log file, CI, a test harness), messages are not wrapped: miette's default
/// 80-column wrap splits long paths mid-word and breaks phrases across `│`
/// gutters, so a caller matching the message (`Invalid package name '<name>'`,
/// `refusing to use it`, the full `--output <path>`) could not
/// (BT-5472, BT-5493, BT-5494). On a terminal the output is unchanged.
fn error_handler_opts(wrap_lines: bool) -> miette::MietteHandlerOpts {
    miette::MietteHandlerOpts::new()
        .terminal_links(true)
        .unicode(true)
        .context_lines(3)
        .wrap_lines(wrap_lines)
}

/// Renders an error report in colour, or without if a message, a label or the source in
/// it has control characters: the colours of a report can't be told from those.
struct ReportHandler {
    styled: miette::MietteHandler,
    plain: miette::MietteHandler,
}

impl ReportHandler {
    fn new(wrap_lines: bool) -> Self {
        Self {
            styled: error_handler_opts(wrap_lines).build(),
            plain: error_handler_opts(wrap_lines)
                .terminal_links(false)
                .color(false)
                .build(),
        }
    }
}

impl miette::ReportHandler for ReportHandler {
    fn debug(
        &self,
        error: &dyn miette::Diagnostic,
        f: &mut std::fmt::Formatter<'_>,
    ) -> std::fmt::Result {
        if f.alternate() {
            return self.plain.debug(error, f);
        }
        let rendered = |handler| Rendered { handler, error }.to_string();
        let plain = rendered(&self.plain);
        if beamtalk_process::styled::visible(format_args!("{plain}")) == plain {
            let styled = rendered(&self.styled);
            write!(f, "{}", beamtalk_process::styled::AsIs(&styled))
        } else {
            f.write_str(&plain)
        }
    }
}

struct Rendered<'a> {
    handler: &'a miette::MietteHandler,
    error: &'a dyn miette::Diagnostic,
}

impl std::fmt::Display for Rendered<'_> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        miette::ReportHandler::debug(self.handler, self.error, f)
    }
}

/// The `EnvFilter` directive for `-v` (`debug`) and `-vv` (`trace`).
fn verbose_filter_directive(verbose: u8) -> String {
    let level = if verbose == 1 { "debug" } else { "trace" };
    VERBOSE_TRACING_TARGETS
        .iter()
        .map(|target| format!("{target}={level}"))
        .collect::<Vec<_>>()
        .join(",")
}

fn main() {
    // BT-5376: before anything can spawn a child — on Windows a detached
    // workspace node would otherwise inherit a caller's stdout/stderr pipes
    // and keep them open after we exit, so the caller never sees EOF.
    beamtalk_process::std_handles::disinherit_startup_handles();

    let result = std::thread::Builder::new()
        .stack_size(STACK_SIZE)
        .spawn(run)
        .expect("failed to spawn main thread")
        .join()
        .expect("main thread panicked");

    match result {
        Ok(code) => beamtalk_process::console::exit(code),
        Err(e) => {
            errln!("{e:?}");
            std::process::exit(1);
        }
    }
}

/// Returns the installation prefix by walking up from the running binary:
/// `{sysroot}/bin/beamtalk` → `{sysroot}`.
///
/// Emits a warning to stderr if the sysroot cannot be derived from the
/// running binary, falling back to `/usr/local`.
fn compute_sysroot() -> PathBuf {
    match std::env::current_exe() {
        Ok(exe) => sysroot_from_exe_path_or_fallback(&exe),
        Err(err) => {
            errln!("warning: failed to read executable path: {err}; falling back to /usr/local");
            PathBuf::from("/usr/local")
        }
    }
}

/// Wraps the shared [`beamtalk_env::sysroot_from_exe_path`] derivation
/// with this binary's own fallback behavior — a warning to stderr and
/// `/usr/local` when the sysroot can't be derived. Split out from
/// [`compute_sysroot`] so the fallback branch is testable without depending
/// on `std::env::current_exe()`'s actual value.
fn sysroot_from_exe_path_or_fallback(exe: &std::path::Path) -> PathBuf {
    beamtalk_env::sysroot_from_exe_path(exe).unwrap_or_else(|| {
        errln!(
            "warning: unable to determine sysroot from '{}'; falling back to /usr/local",
            exe.display()
        );
        PathBuf::from("/usr/local")
    })
}

/// CLI entry point: parse arguments and dispatch to the appropriate subcommand.
/// Returns the status to exit with: 0, or the remote command's own status
/// for an `ssh://` address (ADR 0165).
fn run() -> Result<i32> {
    let stderr_is_tty = std::io::IsTerminal::is_terminal(&std::io::stderr());
    // Install miette's fancy error handler before the first fallible return,
    // so every error this function reports is rendered by it.
    miette::set_hook(Box::new(move |_| {
        Box::new(ReportHandler::new(stderr_is_tty))
    }))?;

    beamtalk_core::install_modules::set_toolchain_version(env!("BEAMTALK_VERSION"));

    let cli = Cli::parse();

    // `-C <dir>` (ADR 0165): before anything reads the current directory,
    // including the environment and paths resolved just below.
    if let Some(dir) = &cli.change_dir {
        beamtalk_env::change_dir(dir).map_err(|e| miette::miette!("{e}"))?;
    }

    if cli.print_sysroot {
        outln!("{}", compute_sysroot().display());
        return Ok(0);
    }

    // A dependency manifest's ignored keys are a user-visible warning on a
    // default run, not only a `-v` trace (BT-5785, docs/beamtalk-packages.md).
    beamtalk_package::manifest::set_manifest_warning_sink(|message| {
        errln!("warning: {message}");
    });

    // The one place the process environment and the home directory are read
    // (BT-6056): every command below gets these values as arguments.
    let env = beamtalk_cli::env::Env::from_process();
    let paths = beamtalk_cli::env::BeamtalkPaths::resolve(&env);

    let Some(command) = cli.command else {
        miette::bail!("no subcommand provided. Run `beamtalk --help` for usage.");
    };

    // Initialize tracing when explicitly requested.
    // Default is still no logs to avoid stderr interference with E2E tests.
    let has_rust_log = env.is_set("RUST_LOG");
    if has_rust_log || cli.verbose > 0 {
        let env_filter = if has_rust_log {
            tracing_subscriber::EnvFilter::try_from_default_env()
                .unwrap_or_else(|_| tracing_subscriber::EnvFilter::new("warn"))
        } else {
            let directive = verbose_filter_directive(cli.verbose);
            tracing_subscriber::EnvFilter::new(directive)
        };

        let _ = tracing_subscriber::fmt()
            .with_env_filter(env_filter)
            // Diagnostics go to stderr; stdout is program output and machine
            // formats only (ADR 0154 § 5, BT-5371).
            .with_writer(std::io::stderr)
            // Its report of a failed write is an `eprintln!`, which panics
            // on the closed stderr that failed it (BT-6953).
            .log_internal_errors(false)
            .with_ansi(stderr_is_tty)
            .try_init();
    }

    if let Some(code) = run_remote(&command, &env)? {
        return Ok(code);
    }
    let for_workspace = built_for_workspace(&command, &env);
    if let Some(version) = for_workspace
        && let Some(why) = refused_for_version(version)
    {
        errln!("{why}");
        return Ok(REFUSED_FOR_WORKSPACE);
    }
    if let Some((dir, build)) = compiles_for_itself(&command) {
        // Absolute, as the project of `test/` is the folder above it. A path that is
        // not there is for the command to report.
        if let Ok(dir) = beamtalk_core::paths::canonicalize(std::path::Path::new(dir)) {
            let project = beamtalk_project::discover_project_root(&dir);
            // A workspace loads only what is in `_build` itself.
            if for_workspace.is_some() {
                if let Some(why) = commands::workspace::other_build_beside(&env, &paths, &project) {
                    errln!("{why}");
                    return Ok(REFUSED_FOR_WORKSPACE);
                }
            } else {
                commands::workspace::compile_beside_other_builds(&env, &paths, &project, build);
            }
        }
    }
    dispatch_command(command, &env, &paths).map(|()| 0)
}

/// The exit status of a `deps build` that can't serve the workspace that runs it.
/// `beamtalk_workspace_dependency_build` tells it from a failed build; the fixture
/// `dependency_build_refused.json` has it for both.
const REFUSED_FOR_WORKSPACE: i32 = 78;

/// The version of the workspace that runs this command, if one does: it runs
/// `beamtalk deps build` for a `:sync` and then loads the result (BT-7416).
fn built_for_workspace<'a>(command: &Command, env: &'a beamtalk_cli::env::Env) -> Option<&'a str> {
    use commands::deps::cli::DepsCommand;
    let builds = matches!(
        command,
        Command::Deps {
            action: DepsCommand::Build
        }
    );
    builds.then(|| env.var("BEAMTALK_BUILD_FOR_VERSION"))?
}

/// Why this command can't build for a workspace of `version`: it was replaced while the
/// workspace runs, which doesn't load what another version compiled.
fn refused_for_version(version: &str) -> Option<String> {
    let own = beamtalk_repl_protocol::handshake::beamtalk_version();
    (version != own).then(|| {
        format!(
            "This workspace runs Beamtalk {version}, and the `beamtalk` command is now {own}. To \
             load the changed dependencies, stop the workspace and start it again."
        )
    })
}

/// The path of a command that compiles a project, but not to start or use its
/// workspace. (`repl`, `run .`, `ide` and `workspace start` claim the project.)
fn compiles_for_itself(command: &Command) -> Option<(&str, commands::workspace::OwnBuild)> {
    use commands::deps::cli::DepsCommand;
    use commands::workspace::OwnBuild;
    match command {
        Command::Check { path, .. }
        | Command::Lint { path, .. }
        | Command::Test { path, .. }
        | Command::TypeCoverage { path, .. } => Some((path, OwnBuild::Folder)),
        Command::Build { path, .. } | Command::Release { path, .. } => {
            Some((path, OwnBuild::Project))
        }
        Command::Run {
            class_or_dot,
            connect: false,
            workspace: None,
            ..
        } if class_or_dot != "." => Some((".", OwnBuild::Project)),
        Command::Deps {
            action: DepsCommand::List { .. } | DepsCommand::Outdated { .. },
        } => Some((".", OwnBuild::Read)),
        Command::Publish { .. } | Command::Deps { .. } => Some((".", OwnBuild::Project)),
        _ => None,
    }
}

/// Runs `beamtalk repl ssh://…` or `beamtalk workspace attach ssh://…` on the
/// remote host and returns the status to exit with, or `None` for a local
/// command (ADR 0165, Decision §2).
fn run_remote(command: &Command, env: &beamtalk_cli::env::Env) -> Result<Option<i32>> {
    use commands::workspace::cli::WorkspaceCommand;
    match command {
        Command::Repl {
            address: Some(address),
            remote_command,
            port,
            node,
            foreground,
            workspace,
            persistent,
            ephemeral,
            idle_timeout,
            no_color,
            bind,
            confirm_network,
            log_level,
            application,
        } => {
            let options = commands::remote::ReplOptions {
                port: *port,
                node: node.clone(),
                foreground: *foreground,
                workspace: workspace.clone(),
                persistent: *persistent,
                ephemeral: *ephemeral,
                idle_timeout: *idle_timeout,
                no_color: *no_color,
                bind: bind.clone(),
                confirm_network: *confirm_network,
                log_level: (log_level != REPL_DEFAULT_LOG_LEVEL).then(|| log_level.clone()),
                application: application.clone(),
            };
            Ok(Some(commands::remote::run_repl(
                env,
                address,
                remote_command.as_deref(),
                &options,
            )))
        }
        Command::Workspace {
            action:
                WorkspaceCommand::Attach {
                    name,
                    remote_command,
                    session,
                    no_color,
                    ..
                },
        } => match name.as_deref() {
            Some(name) if commands::remote::is_ssh_address(name) => {
                Ok(Some(commands::remote::run_attach(
                    env,
                    name,
                    remote_command.as_deref(),
                    session.as_deref(),
                    *no_color,
                )))
            }
            _ if remote_command.is_some() => {
                miette::bail!("`--remote-command` only applies to an ssh:// workspace address")
            }
            _ => Ok(None),
        },
        _ => Ok(None),
    }
}

/// Dispatches a parsed [`Command`] to its subcommand implementation.
///
/// Split out from [`run`] so the argument-validation branches that
/// don't touch the filesystem or spawn subprocesses (e.g. `--entry`/`-o`
/// without `--escript`) are unit-testable without going
/// through `Cli::parse()`/tracing/miette setup.
#[expect(
    clippy::too_many_lines,
    reason = "top-level dispatch — each arm is a one-liner"
)]
fn dispatch_command(
    command: Command,
    env: &beamtalk_cli::env::Env,
    paths: &beamtalk_cli::env::BeamtalkPaths,
) -> Result<()> {
    match command {
        Command::Build {
            path,
            allow_primitives,
            stdlib_mode,
            warnings,
            force,
            optimize,
            escript,
            entry,
            format,
            output,
        } => {
            let options = optimize.apply(beamtalk_core::CompilerOptions {
                stdlib_mode,
                allow_primitives,
                ..warnings.compiler_options()
            });
            if escript && format == commands::OutputFormat::Json {
                miette::bail!("`--format json` is not supported with `--escript`");
            }
            if escript {
                let project_root = camino::Utf8PathBuf::from(&path);
                // An escript is a deliverable: no development checks.
                let options = beamtalk_core::CompilerOptions {
                    optimize_beam: true,
                    ..options
                };
                commands::escript::build_escript(
                    env,
                    &project_root,
                    entry.as_deref(),
                    output.as_deref(),
                    &options,
                    force,
                )
            } else {
                if entry.is_some() || output.is_some() {
                    miette::bail!(
                        "`--entry` and `-o`/`--output` only apply to `--escript`.\n\
                         Did you mean: beamtalk build --escript --entry \"ClassName selector\" -o <name>?"
                    );
                }
                match format {
                    commands::OutputFormat::Text => {
                        commands::build::build(env, &path, &options, force)
                    }
                    commands::OutputFormat::Json => {
                        commands::build::build_json(env, &path, &options, force)
                    }
                }
            }
        }
        Command::Release {
            path,
            output,
            force,
            force_output,
            no_include_erts,
            upgrade_from,
        } => {
            // A release is a deliverable: no development checks.
            let options = beamtalk_core::CompilerOptions {
                optimize_beam: true,
                ..Default::default()
            };
            let project_root = camino::Utf8PathBuf::from(&path);
            commands::release::build_release(
                paths,
                env,
                &project_root,
                output.as_deref(),
                &options,
                force,
                force_output,
                no_include_erts,
                upgrade_from.as_deref(),
            )
        }
        Command::BuildStdlib { quiet, warnings } => {
            commands::build_stdlib::build_stdlib(env, quiet, warnings)
        }
        Command::Run {
            class_or_dot,
            selector,
            args,
            connect,
            workspace,
            raw_mfa,
            optimize,
        } => commands::run::run(
            paths,
            env,
            &class_or_dot,
            selector.as_deref(),
            &args,
            connect,
            workspace.as_deref(),
            raw_mfa,
            optimize,
        ),
        Command::New { name, app } => commands::new::new_project(&name, app),
        Command::Clean { deps, all, dry_run } => commands::clean::run(env, deps, all, dry_run),
        Command::Repl {
            address: _,
            remote_command: _,
            port,
            node,
            foreground,
            workspace,
            persistent,
            ephemeral,
            idle_timeout,
            no_color,
            bind,
            confirm_network,
            log_level,
            application,
        } => commands::repl::run(
            paths,
            env,
            port,
            node,
            foreground,
            workspace.as_deref(),
            persistent,
            ephemeral,
            idle_timeout,
            no_color,
            bind.as_deref(),
            confirm_network,
            &log_level,
            &application,
        ),
        Command::Check {
            path,
            warnings,
            format,
        } => match format {
            commands::OutputFormat::Text => {
                commands::check::run_check(env, &path, &warnings.compiler_options())
            }
            commands::OutputFormat::Json => {
                commands::check::run_check_json(env, &path, &warnings.compiler_options())
            }
        },
        Command::Fmt { paths } => commands::fmt::run_fmt(env, &paths, false),
        Command::FmtCheck { paths } => commands::fmt::run_fmt(env, &paths, true),
        Command::Lint {
            path,
            format,
            warnings_as_errors,
        } => commands::lint::run_lint(env, &path, format, warnings_as_errors),
        Command::Workspace { action } => commands::workspace::cli::run(paths, env, action),
        Command::Ide(args) => commands::ide::run(env, paths, &args),
        Command::TestScript { path, flags } => {
            commands::test_stdlib::run_tests(env, &path, &flags.into())
        }
        Command::TestDocs {
            paths,
            skip_budget,
            full_budget,
            doc_comments,
            fixtures,
            flags,
        } => commands::test_docs::run_tests(
            env,
            &paths,
            skip_budget.as_deref(),
            full_budget,
            doc_comments,
            fixtures.as_deref(),
            &flags.into(),
        ),
        Command::TestMetamorphic { path, flags } => {
            commands::test_metamorphic::run_tests(env, &path, &flags.into())
        }
        Command::Test {
            path,
            warnings,
            optimize,
            jobs,
            shown,
            profile,
            junit,
            format,
            property,
        } => commands::test::run_tests(
            env, &path, warnings, optimize, jobs, shown, profile, junit, format, &property,
        ),
        Command::Generate { action } => commands::generate::cli::run(env, action),
        Command::Deps { action } => commands::deps::cli::run(env, action),
        Command::Version { args } => commands::version::run(env, &args),
        Command::Publish {
            dry_run,
            resume: false,
        } => commands::publish::run(env, dry_run),
        Command::Publish {
            dry_run,
            resume: true,
        } => commands::publish::resume(env, dry_run),
        Command::Registry { action } => commands::registry::cli::run(env, action),
        Command::Doctor { dev } => commands::doctor::run(env, dev),
        Command::Agents { action } => commands::agents::run(&action),
        Command::Doc {
            path,
            output,
            site,
            docs_path,
        } => {
            if site {
                commands::doc::run_site(&path, &docs_path, &output)
            } else {
                commands::doc::run(&path, &output)
            }
        }
        Command::TypeCoverage {
            path,
            detail,
            format,
            at_least,
            class_filter,
        } => commands::type_coverage::run(
            env,
            &path,
            detail,
            format,
            at_least,
            class_filter.as_deref(),
        ),
        Command::WarmOtpCache => commands::warm_otp_cache::run(),
        Command::SpawnOrphan { argv } => commands::workspace::run_spawn_orphan(&argv),
        Command::OtpMatrix => {
            outln!("{}", beamtalk_cli::otp_support::majors_as_json_array());
            Ok(())
        }
    }
}

#[cfg(test)]
mod tests {
    /// `dispatch_command` with an empty environment and no home: the branches
    /// these tests reach fail argument validation before either is read.
    fn dispatch_command_for_test(command: Command) -> Result<()> {
        dispatch_command(
            command,
            &beamtalk_cli::env::Env::default(),
            &beamtalk_cli::env::BeamtalkPaths::without_home(),
        )
    }

    use super::*;

    #[test]
    fn verbose_filter_covers_every_beamtalk_dependency_of_the_cli() {
        // Every `beamtalk-*` library this binary links must be traceable with
        // `-v`, or its events are silently dropped. Dev-only and out-of-process
        // crates are not in `[dependencies]`, so they are not required here.
        let manifest: toml::Value = toml::from_str(include_str!("../Cargo.toml")).unwrap();
        let deps = manifest["dependencies"].as_table().unwrap();
        // Crates that emit no tracing events and are not worth a directive.
        let silent = [
            "beamtalk-env",
            "beamtalk-exec",
            "beamtalk-lsp",
            "beamtalk-mcp",
            "beamtalk-process",
        ];
        let directive = verbose_filter_directive(1);
        for name in deps.keys().filter(|k| k.starts_with("beamtalk-")) {
            if silent.contains(&name.as_str()) {
                continue;
            }
            let target = name.replace('-', "_");
            assert!(
                directive.split(',').any(|d| d == format!("{target}=debug")),
                "`-v` does not enable tracing for `{target}`: {directive}"
            );
        }
        assert!(verbose_filter_directive(2).contains("beamtalk_core=trace"));
        // This binary's own modules, such as this one (BT-7375).
        assert!(
            VERBOSE_TRACING_TARGETS
                .iter()
                .any(|target| module_path!().starts_with(target))
        );
    }

    // --- sysroot_from_exe_path_or_fallback ---
    //
    // The pure "walk up two parents" derivation itself is tested in
    // `beamtalk-env` (the shared leaf both this binary and beamtalk-lsp
    // depend on); these tests cover only this binary's own fallback wrapper.

    #[test]
    fn sysroot_from_exe_path_returns_grandparent_of_binary() {
        let exe = PathBuf::from("/opt/beamtalk/bin/beamtalk");
        assert_eq!(
            sysroot_from_exe_path_or_fallback(&exe),
            PathBuf::from("/opt/beamtalk")
        );
    }

    #[test]
    fn sysroot_from_exe_path_falls_back_without_grandparent() {
        // A bare filename has no parent directories to walk up from, so the
        // fallback path is used (and a warning printed to stderr).
        let exe = PathBuf::from("beamtalk");
        assert_eq!(
            sysroot_from_exe_path_or_fallback(&exe),
            PathBuf::from("/usr/local")
        );
    }

    #[test]
    fn sysroot_from_exe_path_falls_back_with_single_component() {
        // "/beamtalk" has a parent ("/") but that parent has no parent itself.
        let exe = PathBuf::from("/beamtalk");
        assert_eq!(
            sysroot_from_exe_path_or_fallback(&exe),
            PathBuf::from("/usr/local")
        );
    }

    // --- dispatch_command: safe validation branches (no filesystem/subprocess) ---

    #[test]
    fn dispatch_build_rejects_entry_without_escript() {
        let err = dispatch_command_for_test(Command::Build {
            path: ".".to_string(),
            allow_primitives: false,
            stdlib_mode: false,
            warnings: commands::WarningFlags::default(),
            force: false,
            optimize: commands::OptimizeFlag::default(),
            escript: false,
            format: commands::OutputFormat::Text,
            entry: Some("Greeter main:".to_string()),
            output: None,
        })
        .unwrap_err();
        assert!(
            err.to_string().contains("only apply to `--escript`"),
            "got: {err}"
        );
    }

    #[test]
    fn dispatch_build_rejects_output_without_escript() {
        let err = dispatch_command_for_test(Command::Build {
            path: ".".to_string(),
            allow_primitives: false,
            stdlib_mode: false,
            warnings: commands::WarningFlags::default(),
            force: false,
            optimize: commands::OptimizeFlag::default(),
            escript: false,
            format: commands::OutputFormat::Text,
            entry: None,
            output: Some("out".to_string()),
        })
        .unwrap_err();
        assert!(
            err.to_string().contains("only apply to `--escript`"),
            "got: {err}"
        );
    }

    #[test]
    fn dispatch_check_on_missing_path_errors() {
        // `beamtalk check` runs the real checker: a nonexistent path fails
        // during source discovery without touching anything else.
        let err = dispatch_command_for_test(Command::Check {
            path: "/nonexistent-beamtalk-check-path".to_string(),
            warnings: commands::WarningFlags::default(),
            format: commands::OutputFormat::Text,
        })
        .unwrap_err();
        assert!(err.to_string().contains("does not exist"), "got: {err}");
    }

    #[test]
    fn check_help_documents_scope() {
        // BT-4543: `beamtalk check --help` must document what check does
        // and does not verify.
        let err = Cli::try_parse_from(["beamtalk", "check", "--help"]).unwrap_err();
        let help = err.to_string();
        assert!(
            help.contains("same error"),
            "help should promise build-identical diagnostics, got:\n{help}"
        );
        assert!(
            help.contains("Does not emit bytecode"),
            "help should state its no-emission scope, got:\n{help}"
        );
    }

    // --- Cli argument parsing ---

    #[test]
    fn cli_requires_a_subcommand_or_print_sysroot() {
        // No subcommand and no --print-sysroot: parses fine (both are
        // optional at the clap level); `run()`'s own bail for a missing
        // subcommand is exercised by dispatch requiring a `Command`, not by
        // clap itself.
        let cli = Cli::try_parse_from(["beamtalk"]).expect("parses with no subcommand");
        assert!(cli.command.is_none());
        assert!(!cli.print_sysroot);
    }

    #[test]
    fn cli_parses_print_sysroot_flag() {
        let cli = Cli::try_parse_from(["beamtalk", "--print-sysroot"]).expect("parses");
        assert!(cli.print_sysroot);
        assert!(cli.command.is_none());
    }

    #[test]
    fn optimize_flag_parses_on_build_run_and_test_only() {
        // BT-6099: leaves out the checks of a development build; off unless asked for.
        let opt = |args: &[&str]| match Cli::try_parse_from(args).expect("parses").command {
            Some(
                Command::Build { optimize, .. }
                | Command::Run { optimize, .. }
                | Command::Test { optimize, .. },
            ) => optimize.optimize,
            other => panic!("unexpected command {other:?}"),
        };
        for cmd in ["build", "run", "test"] {
            assert!(!opt(&["beamtalk", cmd]), "{cmd}: off by default");
            assert!(opt(&["beamtalk", cmd, "--optimize"]), "{cmd}: opt-in");
        }
        assert!(Cli::try_parse_from(["beamtalk", "check", "--optimize"]).is_err());
    }

    #[test]
    fn optimize_flag_sets_optimize_beam() {
        let off = commands::OptimizeFlag::default();
        let on = commands::OptimizeFlag { optimize: true };
        assert!(
            !off.apply(beamtalk_core::CompilerOptions::default())
                .optimize_beam
        );
        let applied = on.apply(beamtalk_core::CompilerOptions {
            allow_primitives: true,
            ..Default::default()
        });
        assert!(applied.optimize_beam && applied.allow_primitives);
    }

    #[test]
    fn retired_fmt_check_and_full_traces_flags_are_rejected() {
        // BT-5196: the hidden `fmt --check` stub and the `--full-traces`
        // alias were removed; clap now rejects both as unknown arguments.
        for args in [
            ["beamtalk", "fmt", "--check"],
            ["beamtalk", "test", "--full-traces"],
        ] {
            let err = Cli::try_parse_from(args).unwrap_err();
            assert_eq!(
                err.kind(),
                clap::error::ErrorKind::UnknownArgument,
                "{args:?}: {err}"
            );
        }
    }
}
