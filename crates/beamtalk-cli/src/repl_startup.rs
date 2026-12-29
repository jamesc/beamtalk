// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Shared REPL BEAM node startup configuration and runtime discovery.
//!
//! **DDD Context:** REPL — Startup Configuration & Runtime Discovery
//!
//! This module provides the canonical eval command and code-path arguments
//! for starting a BEAM node with the Beamtalk REPL backend.  Both the
//! production `beamtalk repl` command (`process.rs`) and the REPL-protocol
//! test harness (`tests/repl_protocol.rs`) consume these helpers so that any
//! change to the startup sequence is automatically reflected in tests.
//!
//! Runtime directory discovery (`RuntimeLayout`, `BeamPaths`,
//! `find_runtime_dir_with_layout`, etc.) moved into `beamtalk-core`'s
//! `ffi_type_specs` module so `beamtalk-lsp` can share it too; re-exported
//! here so existing `repl_startup::X` references keep working unchanged.

use beamtalk_process::errln;
use std::ffi::OsString;
use std::net::Ipv4Addr;
#[cfg(test)]
use std::path::Path;

use crate::path_util::to_forward_slash;

pub use beamtalk_core::ffi_type_specs::{
    BeamPaths, KERNEL_LOGGER_STDERR, RuntimeLayout, beam_paths, beam_paths_for_layout,
    dist_checkout, find_runtime_dir, find_runtime_dir_with_layout, has_beam_files,
    installed_runtime_of,
};

/// Where a distributed `erl` the CLI starts for a project is spawned, and
/// how its node then enters the project (BT-5756, BT-5757).
///
/// A distributed `erl` starts `epmd -daemon` when no epmd answers, and that
/// daemon inherits `erl`'s working directory and outlives every node. On
/// Unix epmd `chdir`s to `/` itself; on Windows it does not, and a process's
/// working directory is an open handle there, so the project directory of
/// whichever node happened to start epmd could not be removed until epmd
/// was killed. So `erl` is spawned in a directory that is nobody's project
/// ([`ErlSpawnDir::cwd`]: the system drive's root on Windows, `/` elsewhere),
/// and the node moves into the project first thing
/// ([`ErlSpawnDir::enter_fragment`]), so its own relative paths are
/// unchanged.
///
/// A project path the node cannot be handed as an Erlang string (not UTF-8)
/// or that is not a directory keeps the old spawn: in the project itself, so
/// such a path still fails, or works, exactly as before.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ErlSpawnDir {
    cwd: std::path::PathBuf,
    enter_fragment: String,
}

impl ErlSpawnDir {
    /// The spawn location for a node whose working directory is `project_root`.
    pub fn for_project(env: &crate::env::Env, project_root: &std::path::Path) -> Self {
        let absolute =
            std::path::absolute(project_root).unwrap_or_else(|_| project_root.to_path_buf());
        match absolute.to_str() {
            Some(dir) if absolute.is_dir() => Self {
                cwd: neutral_spawn_dir(env),
                enter_fragment: format!(
                    "ok = file:set_cwd(\"{}\"), ",
                    beamtalk_codegen::core_erlang::escape_erlang_string(dir)
                ),
            },
            _ => Self {
                cwd: project_root.to_path_buf(),
                enter_fragment: String::new(),
            },
        }
    }

    /// The directory to spawn `erl` in (`Command::current_dir`).
    pub fn cwd(&self) -> &std::path::Path {
        &self.cwd
    }

    /// The `-eval` prefix (`ok = file:set_cwd("<project>"), `, or empty) that
    /// goes before anything else the node runs, so nothing reads the spawn
    /// directory as its cwd.
    pub fn enter_fragment(&self) -> &str {
        &self.enter_fragment
    }
}

/// A directory that is nobody's project and is never removed or unmounted
/// while the machine runs: the root of the drive Windows is on (not the
/// project's drive, which may be removable), or `/`.
fn neutral_spawn_dir(env: &crate::env::Env) -> std::path::PathBuf {
    let system_root = if cfg!(windows) {
        env.var_os("SystemRoot").map(std::path::PathBuf::from)
    } else {
        Some(std::path::PathBuf::from("/"))
    };
    system_root
        .and_then(|dir| dir.ancestors().last().map(std::path::Path::to_path_buf))
        .filter(|root| root.has_root() && root.is_dir())
        .unwrap_or_else(std::env::temp_dir)
}

/// Build the Erlang `-eval` command that starts the REPL backend.
///
/// The returned string is suitable for passing as `erl -eval <cmd>`.
/// It performs the following steps:
/// 1. Stores the port in the application environment
/// 2. Starts the `beamtalk_workspace` OTP application (and its dependencies)
/// 3. Starts the workspace supervisor (which starts the REPL TCP server,
///    actor registry, session supervisor, and all singletons)
/// 4. Starts the project's application, if it has one, as `application` says
/// 5. Prints a ready message
/// 6. Blocks forever (the BEAM VM stays alive while the REPL runs)
pub fn build_eval_cmd(
    port: u16,
    bind_addr: Option<Ipv4Addr>,
    log_level: &str,
    root_package: Option<&str>,
    application: ApplicationBoot<'_>,
) -> String {
    build_eval_cmd_loading(port, bind_addr, log_level, root_package, application, "")
}

/// [`build_eval_cmd`] with `load_fragment` (statements ending in `, `, or
/// empty) run once the runtime and the dependencies are up, before the node
/// says it is ready.
#[must_use]
pub fn build_eval_cmd_loading(
    port: u16,
    bind_addr: Option<Ipv4Addr>,
    log_level: &str,
    root_package: Option<&str>,
    application: ApplicationBoot<'_>,
    load_fragment: &str,
) -> String {
    let application_boot = application.fragment();
    let root_package_start = root_package_fragment(root_package);
    format!(
        "try \
         {root_package_start}\
         {}, \
         {application_boot}\
         {load_fragment}\
         {{ok, ActualPort}} = beamtalk_repl_server:get_port(), \
         io:format(\"BEAMTALK_PORT:~B~n\", [ActualPort]), \
         receive stop -> ok end \
         catch C___:R___:S___ -> beamtalk_boot_report:failed(C___, R___, S___) \
         end.",
        startup_prelude(port, bind_addr, log_level),
    )
}

/// Format an optional IPv4 address as an Erlang tuple string.
///
/// Used in eval commands passed to the BEAM node. Returns a string like
/// `{192,168,1,5}` for `Some(Ipv4Addr::new(192, 168, 1, 5))`, or
/// `{127,0,0,1}` for `None`.
pub fn format_bind_addr_erl(bind_addr: Option<Ipv4Addr>) -> String {
    match bind_addr {
        Some(ip) => {
            let octets = ip.octets();
            format!(
                "{{{},{},{},{}}}",
                octets[0], octets[1], octets[2], octets[3]
            )
        }
        None => "{127,0,0,1}".to_string(),
    }
}

/// Build the Erlang fragment that records the program's root package
/// (BT-3651).
///
/// `beamtalk_package:set_root_package/1` sets the `beamtalk_runtime`
/// `root_package` app env and best-effort loads the package's OTP application,
/// so `Program package` / `Package named:` work. The name comes from the
/// Rust-parsed manifest; no Erlang code parses `beamtalk.toml`. Every launcher
/// that boots a node uses this one fragment. `None` yields an empty string.
pub fn root_package_fragment(root_package: Option<&str>) -> String {
    match root_package {
        Some(name) => format!(
            "beamtalk_package:set_root_package(<<\"{}\">>), ",
            beamtalk_codegen::core_erlang::escape_erlang_string(name)
        ),
        None => String::new(),
    }
}

/// Build the Erlang fragment that sets a workspace's per-evaluation limits
/// (BT-5418) from the project's `[eval]` section: the
/// `eval_max_heap_mb` and `eval_max_output_mb` application env of
/// `beamtalk_workspace`, in MB, `0` meaning unlimited. A limit the project
/// leaves unset is not written, so the workspace's default applies.
/// `persistent` keeps the values when the application is loaded afterwards.
pub fn eval_limits_fragment(heap_mb: Option<u32>, output_mb: Option<u32>) -> String {
    [
        ("eval_max_heap_mb", heap_mb),
        ("eval_max_output_mb", output_mb),
    ]
    .into_iter()
    .filter_map(|(key, mb)| {
        mb.map(|mb| {
            format!(
                "application:set_env(beamtalk_workspace, {key}, {mb}, [{{persistent, true}}]), "
            )
        })
    })
    .collect()
}

/// The `[eval]` settings of the project at `project_path` (BT-5418): the
/// defaults when it has no `beamtalk.toml` (a REPL started outside a
/// project). A manifest that cannot be read is warned about and the defaults
/// used: a broken manifest must not keep the REPL, where it gets fixed, from
/// starting.
pub fn project_eval_settings(
    project_path: &std::path::Path,
) -> beamtalk_package::manifest::EvalSettings {
    let defaults = beamtalk_package::manifest::EvalSettings::default();
    let Ok(manifest) = camino::Utf8PathBuf::from_path_buf(project_path.join("beamtalk.toml"))
    else {
        return defaults;
    };
    if !manifest.is_file() {
        return defaults;
    }
    beamtalk_package::manifest::read_eval_settings(&manifest).unwrap_or_else(|e| {
        errln!(
            "warning: using the default evaluation limits; could not read [eval] from \
             '{manifest}': {e}"
        );
        defaults
    })
}

/// [`eval_limits_fragment`] for the project at `project_path`: every launcher
/// that starts a workspace node (detached or foreground) sets the limits
/// through this one function (BT-5418).
pub fn project_eval_limits_fragment(project_path: &std::path::Path) -> String {
    let settings = project_eval_settings(project_path);
    eval_limits_fragment(settings.max_heap_mb, settings.max_output_mb)
}

/// Build the Erlang fragment that marks the root package ambiguous
/// (`beamtalk test` over several packages, BT-3651).
pub const AMBIGUOUS_ROOT_PACKAGE_FRAGMENT: &str = "beamtalk_package:set_ambiguous_root_package(), ";

/// The Erlang fragment that makes stderr the node's log (BT-6934), for a node
/// that runs one program in the foreground and ends with it: `beamtalk run
/// Class method`, `beamtalk test` and an escript. It goes first, before any
/// application starts, so a failing start is logged too.
pub const LOG_TO_STDERR_FRAGMENT: &str = "ok = beamtalk_logging_config:log_to_stderr(), ";

/// Build the Erlang fragment that starts hex dep OTP applications.
///
/// ADR 0072: When a package has `[native.dependencies]`, the corresponding
/// OTP applications must be started before user code can call into them.
/// Returns `{ok, _} = application:ensure_all_started(dep), ...` for each
/// hex dep, or an empty string when there are no hex deps.
///
/// Used by all startup paths: script mode, test mode, REPL (foreground +
/// detached workspace).
pub fn hex_deps_start_fragment(hex_dep_names: &[String]) -> String {
    if hex_dep_names.is_empty() {
        return String::new();
    }
    let mut sorted = hex_dep_names.to_vec();
    sorted.sort();
    sorted
        .iter()
        .map(|name| format!("{{ok, _}} = application:ensure_all_started({name})"))
        .collect::<Vec<_>>()
        .join(", ")
        + ", "
}

/// Whether and how a workspace starts the application of its project (BT-7373).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ApplicationStart {
    /// Without it there is no workspace: `beamtalk run .`.
    Required,
    /// The workspace goes on if it doesn't start.
    Optional,
    /// Not at all: the person asked for that.
    No,
    /// Not at all: it ended the node when it was started a moment ago.
    EndedNode,
}

/// What starts the project's application and the native packages it needs
/// (ADR 0072) once the workspace runs, and so with the project's classes there.
#[derive(Debug, Clone, Copy)]
pub struct ApplicationBoot<'a> {
    /// The application, if the project has one.
    pub app: Option<&'a str>,
    /// The native packages, which start first.
    pub needs: &'a [String],
    /// How to start them.
    pub start: ApplicationStart,
    /// The node's `startup.log`, escaped for Erlang; `None` in the foreground.
    pub log: Option<&'a str>,
}

impl ApplicationBoot<'_> {
    /// For a node without a project that has either.
    pub const NONE: Self = Self {
        app: None,
        needs: &[],
        start: ApplicationStart::Optional,
        log: None,
    };

    /// The Erlang fragment that calls `beamtalk_workspace_application:boot/1`.
    #[must_use]
    pub fn fragment(&self) -> String {
        let mut needs = self.needs.to_vec();
        needs.sort();
        let how = match self.start {
            ApplicationStart::Required => "required",
            ApplicationStart::Optional => "optional",
            ApplicationStart::No => "asked",
            ApplicationStart::EndedNode => "ended",
        };
        let log = self
            .log
            .map_or_else(|| "undefined".to_string(), |log| format!("\"{log}\""));
        format!(
            "ok = beamtalk_workspace_application:boot(\
             #{{app => {}, needs => [{}], how => {how}, log => {log}}}), ",
            self.app.unwrap_or("undefined"),
            needs.join(", "),
        )
    }
}

/// The startup prelude shared by all startup modes.
///
/// Starts the workspace OTP application and the workspace supervisor,
/// which brings up the full supervision tree: REPL TCP server, actor
/// registry, session supervisor, transcript stream, system dictionary,
/// workspace actor, and idle monitor.
///
/// The workspace uses a unique per-run ID and resolves the project path
/// to an absolute directory at startup to avoid cross-run metadata reuse.
///
/// Removes the default logger handler to prevent crashes when stdout/stderr
/// are piped. This means log messages during application startup
/// (before the file logger is added in `beamtalk_workspace_sup:init/1`) will
/// be discarded. This is acceptable because:
/// 1. Application startup errors cause the entire VM to crash anyway (visible via stderr)
/// 2. The file logger is set up very early in `workspace_sup:init/1`
/// 3. The alternative (keeping default handler) crashes the logger on pipe close
///
/// Callers append their own shutdown logic (e.g. `receive stop -> ok end`
/// or cover export).
pub fn startup_prelude(port: u16, bind_addr: Option<Ipv4Addr>, log_level: &str) -> String {
    let bind_addr_erl = format_bind_addr_erl(bind_addr);
    let idle_seconds = beamtalk_workspace::DEFAULT_IDLE_TIMEOUT_SECONDS;
    format!(
        "logger:remove_handler(default), \
         application:set_env(beamtalk_runtime, log_level, {log_level}), \
         {{ok, _}} = application:ensure_all_started(beamtalk_workspace), \
         {{ok, Cwd}} = file:get_cwd(), \
         ProjectPath = beamtalk_native_text:from_native(os:getenv(\"BEAMTALK_WORKSPACE_PROJECT_PATH\", Cwd)), \
         {{ok, _}} = beamtalk_workspace_sup:start_link(#{{ \
             mode => workspace, \
             workspace_id => beamtalk_workspace_meta:new_foreground_id(), \
             project_path => ProjectPath, \
             tcp_port => {port}, \
             bind_addr => {bind_addr_erl}, \
             auto_cleanup => false, \
             max_idle_seconds => {idle_seconds}}})"
    )
}

/// Build the Erlang `-eval` command that starts a `mode => release`
/// workspace with the console on (ADR 0125 §1.5/§1.6), for the
/// repl-protocol test harness's release-mode fixture
/// (`tests/repl_protocol.rs`) — `beamtalk` itself never boots a release
/// this way; a real release boots via the generated launcher and
/// `beamtalk_workspace_app:start/2` reading `sys.config`
/// (`crates/beamtalk-cli/src/commands/release/`), exactly as
/// `run`/`workspace` mode's own `start_link` call here bypasses that
/// app-env path too (see `startup_prelude`'s doc). Starts no project OTP
/// application: a release-mode test fixture is bare workspace/runtime
/// classes only, dispatched via `run-entry`, with no project `.app` to
/// start.
pub fn build_release_console_eval_cmd(
    port: u16,
    bind_addr: Option<Ipv4Addr>,
    log_level: &str,
    include_compiler: bool,
) -> String {
    let bind_addr_erl = format_bind_addr_erl(bind_addr);
    format!(
        "logger:remove_handler(default), \
         application:set_env(beamtalk_runtime, log_level, {log_level}), \
         {{ok, _}} = application:ensure_all_started(beamtalk_workspace), \
         {{ok, _}} = beamtalk_workspace_sup:start_link(#{{ \
             mode => release, \
             workspace_id => list_to_binary(\"release_e2e_\" ++ integer_to_list(erlang:unique_integer([positive]))), \
             project_path => undefined, \
             console => true, \
             include_compiler => {include_compiler}, \
             tcp_port => {port}, \
             bind_addr => {bind_addr_erl}, \
             auto_cleanup => false}}), \
         {{ok, ActualPort}} = beamtalk_repl_server:get_port(), \
         io:format(\"BEAMTALK_PORT:~B~n\", [ActualPort]), \
         receive stop -> ok end."
    )
}

/// Collect `-pa` paths as `OsString` arguments for passing to `Command::args`.
///
/// Returns alternating `["-pa", "<path>", "-pa", "<path>", ...]`.
/// Uses `OsString` so non-UTF8 filesystem paths are handled without panicking.
///
/// On Windows, converts backslashes to forward slashes since Erlang expects
/// Unix-style paths in `-pa` arguments.
pub fn beam_pa_args(paths: &BeamPaths) -> Vec<OsString> {
    pa_args([
        &paths.runtime_ebin,
        &paths.workspace_ebin,
        &paths.compiler_ebin,
        &paths.cowboy_ebin,
        &paths.cowlib_ebin,
        &paths.ranch_ebin,
        &paths.telemetry_ebin,
        &paths.telemetry_poller_ebin,
        &paths.stdlib_ebin,
        &paths.stdlib_erlang_ebin,
    ])
}

/// The ebin directories every Erlang `cover` pass (`STDLIB_COVER`,
/// `E2E_COVER`, `BUNIT_COVER`) instruments, in compile order.
///
/// The one list the three cover preambles share, so they cannot drift apart
/// (BT-6074). It includes the `beamtalk_stdlib` ebin; the compiled `bt@*`
/// modules there carry no abstract code and are skipped by
/// `cover:compile_beam_directory/1`.
#[must_use]
pub fn cover_ebin_dirs(paths: &BeamPaths) -> [&std::path::Path; 4] {
    [
        &paths.runtime_ebin,
        &paths.workspace_ebin,
        &paths.compiler_ebin,
        &paths.stdlib_erlang_ebin,
    ]
}

/// `cover:compile_beam_directory(...)` calls (each followed by `, `) for
/// [`cover_ebin_dirs`], ready to splice into an `-eval` preamble.
#[must_use]
pub fn cover_compile_calls(paths: &BeamPaths) -> String {
    use std::fmt::Write as _;
    cover_ebin_dirs(paths)
        .iter()
        .fold(String::new(), |mut out, dir| {
            let _ = write!(out, "cover:compile_beam_directory(\"{}\"), ", dir.display());
            out
        })
}

/// The one `-pa` argument builder: `["-pa", "<dir>", "-pa", "<dir>", ...]` for
/// any list of directories, with paths rendered as forward slashes (see
/// [`beam_pa_args`]). [`beam_pa_args`] and `BeamEnvironment::pa_args` are this
/// function over their own directory lists.
pub fn pa_args<I, P>(dirs: I) -> Vec<OsString>
where
    I: IntoIterator<Item = P>,
    P: AsRef<std::path::Path>,
{
    let mut args = Vec::new();
    for dir in dirs {
        args.push(OsString::from("-pa"));
        args.push(OsString::from(to_forward_slash(
            &dir.as_ref().to_string_lossy(),
        )));
    }
    args
}

/// A located runtime: its directory, the detected [`RuntimeLayout`], and the
/// [`BeamPaths`] (`-pa` directories) for that layout.
#[derive(Debug, Clone)]
pub struct DiscoveredRuntime {
    /// The runtime root directory.
    pub runtime_dir: std::path::PathBuf,
    /// Whether it is a development or an installed layout.
    pub layout: RuntimeLayout,
    /// `-pa` directories for `layout`.
    pub paths: BeamPaths,
}

/// Locate the runtime and compute its `-pa` directories in one step — the
/// prelude every command that starts a BEAM node needs.
///
/// # Errors
///
/// Returns an error if no valid runtime directory is found (see
/// [`find_runtime_dir_with_layout`]).
pub fn discover_beam_paths() -> miette::Result<DiscoveredRuntime> {
    let (runtime_dir, layout) = find_runtime_dir_with_layout()?;
    let paths = beam_paths_for_layout(&runtime_dir, layout);
    Ok(DiscoveredRuntime {
        runtime_dir,
        layout,
        paths,
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    /// BT-5756: a project directory is entered from a root directory outside
    /// it; a path that is not a directory keeps the old spawn in place.
    #[test]
    fn erl_spawn_dir_enters_an_existing_project_from_outside_it() {
        let project = tempfile::TempDir::new().unwrap();
        let spawn = ErlSpawnDir::for_project(&crate::env::Env::from_process(), project.path());
        assert!(!spawn.cwd().starts_with(project.path()), "{spawn:?}");
        assert!(
            spawn.cwd().has_root() && spawn.cwd().parent().is_none(),
            "{spawn:?}"
        );
        let expected =
            beamtalk_codegen::core_erlang::escape_erlang_string(project.path().to_str().unwrap());
        assert_eq!(
            spawn.enter_fragment(),
            format!("ok = file:set_cwd(\"{expected}\"), ")
        );

        let missing = project.path().join("gone");
        let fallback = ErlSpawnDir::for_project(&crate::env::Env::from_process(), &missing);
        assert_eq!(fallback.cwd(), missing.as_path());
        assert_eq!(fallback.enter_fragment(), "");
    }

    /// BT-5418: the project's `[eval]` section is read; no manifest, or
    /// one that cannot be read, gives the defaults.
    #[test]
    fn project_eval_settings_reads_the_section_and_defaults_otherwise() {
        use beamtalk_package::manifest::EvalSettings;
        let dir = tempfile::TempDir::new().unwrap();
        assert_eq!(project_eval_settings(dir.path()), EvalSettings::default());

        let manifest = dir.path().join("beamtalk.toml");
        let package = "[package]\nname = \"app\"\nversion = \"0.1.0\"\n\n";
        std::fs::write(
            &manifest,
            format!("{package}[eval]\nmax-heap-mb = 64\nmax-output-mb = 0\n"),
        )
        .unwrap();
        let settings = project_eval_settings(dir.path());
        assert_eq!(settings.max_heap_mb, Some(64));
        assert_eq!(settings.max_output_mb, Some(0));
        assert!(project_eval_limits_fragment(dir.path()).contains("eval_max_heap_mb, 64"));

        // A bad value must not keep the workspace from starting.
        std::fs::write(
            &manifest,
            format!("{package}[eval]\nmax-heap-mb = \"lots\"\n"),
        )
        .unwrap();
        assert_eq!(project_eval_settings(dir.path()), EvalSettings::default());
    }

    /// BT-5418: a configured limit is set (persistently) before the workspace
    /// starts; an unset one is left to the workspace default.
    #[test]
    fn eval_limits_fragment_sets_only_the_configured_limits() {
        assert_eq!(eval_limits_fragment(None, None), "");
        assert_eq!(
            eval_limits_fragment(Some(0), Some(4)),
            "application:set_env(beamtalk_workspace, eval_max_heap_mb, 0, [{persistent, true}]), \
             application:set_env(beamtalk_workspace, eval_max_output_mb, 4, [{persistent, true}]), "
        );
        assert!(!eval_limits_fragment(None, Some(1)).contains("eval_max_heap_mb"));
    }
    use std::path::PathBuf;

    #[test]
    fn eval_cmd_contains_required_steps() {
        let cmd = build_eval_cmd(9000, None, "info", None, ApplicationBoot::NONE);
        // The port reaches the runtime through the workspace supervisor config
        // map only; no app-env key carries it (BT-5049).
        assert!(!cmd.contains("repl_port"));
        // Must start the workspace OTP application
        assert!(cmd.contains("application:ensure_all_started(beamtalk_workspace)"));
        // Must start the workspace supervisor
        assert!(cmd.contains("beamtalk_workspace_sup:start_link"));
        assert!(cmd.contains("tcp_port => 9000"));
        // Must query and print the actual bound port (for ephemeral port discovery)
        assert!(cmd.contains("beamtalk_repl_server:get_port()"));
        assert!(cmd.contains("BEAMTALK_PORT:"));
        // Must block to keep the VM alive
        assert!(cmd.contains("receive stop -> ok end"));
        // Default bind address should be loopback
        assert!(cmd.contains("bind_addr => {127,0,0,1}"));
        // No web_port plumbing (browser workspace gone)
        assert!(!cmd.contains("web_port"));
    }

    #[test]
    fn eval_cmd_records_root_package_before_workspace_starts() {
        let cmd = build_eval_cmd(9000, None, "info", Some("my_pkg"), ApplicationBoot::NONE);
        let root = cmd
            .find(r#"beamtalk_package:set_root_package(<<"my_pkg">>)"#)
            .unwrap_or_else(|| panic!("root_package not recorded: {cmd}"));
        let sup = cmd.find("beamtalk_workspace_sup:start_link").unwrap();
        assert!(root < sup, "{cmd}");
        let with_pkg = build_eval_cmd(9000, None, "info", Some("my_pkg"), ApplicationBoot::NONE);
        assert!(with_pkg.contains("set_root_package"), "{with_pkg}");
        assert!(
            !build_eval_cmd(9000, None, "info", None, ApplicationBoot::NONE)
                .contains("root_package")
        );
    }

    #[test]
    fn release_console_eval_cmd_starts_release_mode_with_console_on() {
        let cmd = build_release_console_eval_cmd(9000, None, "info", false);
        assert!(cmd.contains("mode => release"));
        assert!(cmd.contains("console => true"));
        assert!(cmd.contains("include_compiler => false"));
        assert!(cmd.contains("tcp_port => 9000"));
        assert!(cmd.contains("beamtalk_workspace_sup:start_link"));
        assert!(cmd.contains("beamtalk_repl_server:get_port()"));
        assert!(cmd.contains("BEAMTALK_PORT:"));
        assert!(cmd.contains("receive stop -> ok end"));
        // No project application is started for the release-mode fixture.
        assert!(!cmd.contains("ensure_all_started(Otp"));
    }

    #[test]
    fn release_console_eval_cmd_carries_include_compiler() {
        let cmd = build_release_console_eval_cmd(9000, None, "info", true);
        assert!(cmd.contains("include_compiler => true"));
    }

    #[test]
    fn startup_prelude_ensures_started() {
        let prelude = startup_prelude(9000, None, "info");
        assert!(prelude.contains("application:ensure_all_started(beamtalk_workspace)"));
        // Must start workspace supervisor (which starts all singletons and services)
        assert!(prelude.contains("beamtalk_workspace_sup:start_link"));
        // ADR 0125 §1.4: the interactive REPL runs the workspace supervisor in
        // workspace mode (the `repl` boolean was removed).
        assert!(prelude.contains("mode => workspace"));
        assert!(prelude.contains("tcp_port => 9000"));
        // Uses unique workspace_id and absolute project_path from Cwd
        // (BT-3670: generated by the runtime so ids never collide across runs)
        assert!(prelude.contains("beamtalk_workspace_meta:new_foreground_id()"));
        assert!(prelude.contains("file:get_cwd()"));
        // Prelude should NOT contain the blocking receive
        assert!(!prelude.contains("receive"));
        // Default bind address
        assert!(prelude.contains("bind_addr => {127,0,0,1}"));
        // No web_port plumbing (browser workspace gone)
        assert!(!prelude.contains("web_port"));
    }

    #[test]
    fn startup_prelude_sets_log_level() {
        let prelude = startup_prelude(9000, None, "debug");
        assert!(
            prelude.contains("application:set_env(beamtalk_runtime, log_level, debug)"),
            "Should set log_level in app env: {prelude}"
        );
    }

    #[test]
    fn startup_prelude_with_custom_bind_addr() {
        use std::net::Ipv4Addr;
        let prelude = startup_prelude(9000, Some(Ipv4Addr::new(192, 168, 1, 5)), "info");
        assert!(prelude.contains("bind_addr => {192,168,1,5}"));
    }

    #[test]
    fn startup_prelude_with_all_interfaces() {
        use std::net::Ipv4Addr;
        let prelude = startup_prelude(9000, Some(Ipv4Addr::UNSPECIFIED), "info");
        assert!(prelude.contains("bind_addr => {0,0,0,0}"));
    }

    #[test]
    fn eval_cmd_with_otp_app_starts_application() {
        let cmd = build_eval_cmd(
            9000,
            None,
            "info",
            None,
            ApplicationBoot {
                app: Some("my_app"),
                needs: &[],
                start: ApplicationStart::Optional,
                log: None,
            },
        );
        // Must start the OTP application after workspace bootstrap
        assert!(cmd.contains("boot(#{app => my_app, needs => [], how => optional"));
        // OTP app start must come after workspace_sup:start_link
        let ws_pos = cmd.find("beamtalk_workspace_sup:start_link").unwrap();
        let app_pos = cmd.find("app => my_app").unwrap();
        assert!(
            app_pos > ws_pos,
            "OTP app must start after workspace supervisor"
        );
        // OTP app start must come before get_port
        let port_pos = cmd.find("beamtalk_repl_server:get_port()").unwrap();
        assert!(app_pos < port_pos, "OTP app must start before port query");
    }

    #[test]
    fn eval_cmd_without_otp_app_has_no_ensure_all_started_extra() {
        let cmd = build_eval_cmd(9000, None, "info", None, ApplicationBoot::NONE);
        // Should only have ensure_all_started for beamtalk_workspace, not any other
        let count = cmd.matches("ensure_all_started").count();
        assert_eq!(count, 1, "Only beamtalk_workspace should be started");
    }

    #[test]
    fn eval_cmd_with_hex_deps_starts_them_before_workspace() {
        let hex_deps = vec!["gun".to_string(), "cowboy".to_string()];
        let cmd = build_eval_cmd(
            9000,
            None,
            "info",
            None,
            ApplicationBoot {
                app: None,
                needs: &hex_deps,
                start: ApplicationStart::Optional,
                log: None,
            },
        );
        assert!(cmd.contains("needs => [cowboy, gun]"), "{cmd}");
        // Hex deps should come after workspace startup but before get_port
        let cowboy_pos = cmd.find("needs => [cowboy").unwrap();
        let port_pos = cmd.find("beamtalk_repl_server:get_port()").unwrap();
        assert!(
            cowboy_pos < port_pos,
            "Hex deps should start before port query: {cmd}"
        );
    }

    #[test]
    fn cover_dirs_include_stdlib_ebin() {
        let paths = beam_paths(Path::new("/rt"));
        let dirs = cover_ebin_dirs(&paths);
        assert!(dirs.contains(&paths.stdlib_erlang_ebin.as_path()));
        let calls = cover_compile_calls(&paths);
        assert_eq!(
            calls.matches("cover:compile_beam_directory(").count(),
            dirs.len()
        );
        assert!(calls.contains(&paths.stdlib_erlang_ebin.display().to_string()));
    }

    #[test]
    fn beam_pa_args_alternates_flag_and_path() {
        let paths = beam_paths(Path::new("/rt"));
        let args = beam_pa_args(&paths);
        // Should be 20 elements: 10 dirs × 2 (flag + path)
        assert_eq!(args.len(), 20);
        for i in (0..args.len()).step_by(2) {
            assert_eq!(args[i], "-pa");
        }
    }

    #[test]
    #[cfg(windows)]
    fn beam_pa_args_converts_backslashes_to_forward_slashes() {
        // Create a Windows-style path with backslashes
        let runtime_dir = PathBuf::from("C:\\Users\\test\\beamtalk\\runtime");
        let paths = beam_paths(&runtime_dir);
        let args = beam_pa_args(&paths);

        // All path arguments (at odd indices) should contain forward slashes, not backslashes
        for (i, arg) in args.iter().enumerate() {
            if i % 2 == 1 {
                // This is a path argument (not a "-pa" flag)
                let path_str = arg.to_string_lossy();
                assert!(
                    !path_str.contains('\\'),
                    "Path argument at index {i} contains backslashes: {path_str}"
                );
                assert!(
                    path_str.contains('/'),
                    "Path argument at index {i} doesn't contain forward slashes: {path_str}"
                );
            }
        }
    }

    /// Every `application:set_env(beamtalk_runtime, KEY, …)` the CLI emits must be
    /// read by some `application:get_env(beamtalk_runtime, KEY…)` in the Erlang
    /// runtime (BT-5049). A key nothing reads is dead config that looks like a
    /// second path for a value that actually travels through the
    /// `beamtalk_workspace_sup:start_link(#{...})` config map.
    #[test]
    fn app_env_keys_the_cli_sets_are_read_by_the_runtime() {
        fn keys_after(text: &str, needle: &str) -> Vec<String> {
            text.match_indices(needle)
                .filter_map(|(i, _)| {
                    let key: String = text[i + needle.len()..]
                        .trim_start()
                        .chars()
                        .take_while(|c| c.is_ascii_lowercase() || *c == '_')
                        .collect();
                    (!key.is_empty()).then_some(key)
                })
                .collect()
        }
        fn rs_files(dir: &Path, out: &mut Vec<PathBuf>) {
            for entry in std::fs::read_dir(dir).expect("read dir").flatten() {
                let path = entry.path();
                if path.is_dir() {
                    rs_files(&path, out);
                } else if path.extension().is_some_and(|e| e == "rs") {
                    out.push(path);
                }
            }
        }
        fn erl_files(apps: &Path) -> Vec<PathBuf> {
            let mut out = Vec::new();
            for app in std::fs::read_dir(apps).expect("read apps").flatten() {
                let src = app.path().join("src");
                if let Ok(entries) = std::fs::read_dir(&src) {
                    out.extend(
                        entries
                            .flatten()
                            .map(|e| e.path())
                            .filter(|p| p.extension().is_some_and(|e| e == "erl")),
                    );
                }
            }
            out
        }

        let root = beamtalk_workspace::cargo_workspace_root!();
        let mut sources = Vec::new();
        rs_files(&root.join("crates/beamtalk-cli/src"), &mut sources);
        let set_needle = ["application:set_env(", "beamtalk_runtime,"].concat();
        let mut set: std::collections::BTreeSet<String> = std::collections::BTreeSet::new();
        for file in &sources {
            let text = std::fs::read_to_string(file).expect("read cli source");
            set.extend(keys_after(&text, &set_needle));
        }
        assert!(
            set.contains("log_level"),
            "the scan must see the keys the CLI really sets: {set:?}"
        );

        let get_needle = ["get_env(", "beamtalk_runtime,"].concat();
        let mut read: std::collections::BTreeSet<String> = std::collections::BTreeSet::new();
        for file in erl_files(&root.join("runtime/apps")) {
            let text = std::fs::read_to_string(&file).expect("read erlang source");
            read.extend(keys_after(&text, &get_needle));
        }
        assert!(
            read.contains("log_level"),
            "the scan must see the keys the runtime really reads: {read:?}"
        );
        let unread: Vec<_> = set.difference(&read).collect();
        assert!(
            unread.is_empty(),
            "the CLI sets beamtalk_runtime app-env keys nothing reads: {unread:?}"
        );
    }
}
