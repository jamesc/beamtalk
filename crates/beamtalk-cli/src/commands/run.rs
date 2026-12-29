// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Run beamtalk programs.
//!
//! **DDD Context:** Build System — Program Execution
//!
//! Two modes (ADR 0061):
//!
//! **Script mode** (`beamtalk run ClassName selector`): starts a run-mode workspace
//! (no REPL server, not registered in `~/.beamtalk/workspaces/`), calls
//! `ClassName>>selector` via the class registry, and exits when the method returns.
//!
//! **Service mode** (`beamtalk run .`): starts a persistent workspace (with REPL
//! server), starts the `[application]` supervisor, prints the REPL port, and
//! returns the shell. If the service is already running, reports the existing port
//! and exits 0 (idempotent).

use beamtalk_cli::env::BeamtalkPaths;
use beamtalk_cli::env::Env;
use beamtalk_process::{errln, out};
use std::ffi::OsString;
use std::path::PathBuf;
use std::process::{Command, Stdio};

use camino::Utf8PathBuf;
use miette::{Result, miette};
use tracing::{info, instrument};

use beamtalk_cli::repl_startup;

use super::beam_environment::BeamEnvironment;
use super::cookie_env;
use super::util::to_forward_slash;
use super::workspace;
use beamtalk_core::build_layout::BuildLayout;
use beamtalk_package::manifest;

/// Compile and run a beamtalk package.
///
/// - `class_or_dot`: either `"."` (service mode) or a class name (script mode).
/// - `selector`: required when `class_or_dot` is a class name; the method to call.
/// - `args`: program arguments for a `main:`-style (arity-1 keyword) entry,
///   delivered as a `List(String)` (ADR 0099). Empty for the unary entry form.
/// - `connect`: when set (or `workspace` is given), dispatch the entry into a
///   live shared workspace over the REPL protocol instead of starting a fresh
///   run-mode node. Only valid in script mode.
/// - `workspace`: explicit workspace name to connect to (implies `connect`);
///   disambiguates when a project has more than one.
/// - `raw_mfa`: on an uncaught error, print the complete stack (hidden frames
///   included), each frame's display name beside its raw MFA, instead of the
///   visible frames. Script mode and `--connect`; rejected for service mode.
#[instrument(skip_all, fields(class_or_dot = %class_or_dot))]
#[expect(
    clippy::too_many_arguments,
    reason = "the resolved Env and BeamtalkPaths travel as two explicit arguments (BT-6056)"
)]
pub fn run(
    paths: &BeamtalkPaths,
    env: &Env,
    class_or_dot: &str,
    selector: Option<&str>,
    args: &[String],
    connect: bool,
    workspace: Option<&str>,
    raw_mfa: bool,
    optimize: super::OptimizeFlag,
) -> Result<()> {
    info!("Starting run command");

    // Determine project root (always current directory for run). Canonicalized
    // to an absolute path — service-mode workspace metadata's `project_path`
    // must never be a bare relative string like ".": a relative
    // stored path resolves against whichever process later reads it, not
    // wherever `beamtalk run .` was originally invoked from, which lets an
    // unrelated later invocation collide with a stale workspace.
    let project_root = beamtalk_core::paths::canonicalize_utf8(Utf8PathBuf::from("."))
        .map_err(|e| miette!("Failed to resolve current directory: {e}"))?;

    let Some(pkg) = manifest::find_manifest(&project_root)
        .map_err(|e| super::deps::toolchain::explain_manifest_error(env, &project_root, e))?
    else {
        return Err(miette!(
            "No beamtalk.toml found in the current directory.\n\
             The run command requires a package manifest.\n\
             Create one with: beamtalk new <project_name>"
        ));
    };

    let connect = connect || workspace.is_some();

    match (class_or_dot, selector) {
        (".", None) => {
            if connect {
                return Err(miette!(
                    "`--connect` / `--workspace` apply to script mode \
                     (`beamtalk run ClassName selector`), not to `beamtalk run .`."
                ));
            }
            if raw_mfa {
                return Err(miette!(
                    "`--raw-mfa` applies to script mode \
                     (`beamtalk run ClassName selector`), not to `beamtalk run .`."
                ));
            }
            // Service mode: requires [application] section
            let app_config = manifest::find_application_config(&project_root)?;
            match app_config {
                Some(app) => {
                    run_package_as_otp_application(env, paths, &project_root, &pkg, &app, optimize)
                }
                None => Err(miette!(
                    "No entry point defined for `beamtalk run .`\n\
                     \n\
                     For a supervised OTP service, add to beamtalk.toml:\n\
                     \n\
                       [application]\n\
                       supervisor = \"MyRootSup\"\n\
                     \n\
                     For a script, use: beamtalk run ClassName selector"
                )),
            }
        }
        (class_name, Some(sel)) if connect => {
            // Connected mode: dispatch into a live shared workspace.
            run_connected(
                paths,
                &project_root,
                class_name,
                sel,
                args,
                workspace,
                raw_mfa,
            )
        }
        (class_name, Some(sel)) => {
            // Script mode: beamtalk run ClassName selector [args...]
            run_script(
                env,
                &project_root,
                &pkg,
                class_name,
                sel,
                args,
                raw_mfa,
                optimize,
            )
        }
        (class_name, None) if class_name != "." => {
            // Got class name but no selector
            Err(miette!(
                "Missing selector for script mode.\n\
                 Usage: beamtalk run {class_name} <selector>\n\
                 Example: beamtalk run {class_name} run"
            ))
        }
        // Unreachable today — the guards above are exhaustive over
        // every (class_or_dot, selector) combination that argv parsing can
        // produce: `(".", None)`, `(_, Some(_))`, and `(_ != ".", None)`
        // cover the whole space. Rust's guard-based match can't prove that
        // exhaustiveness statically, so a catch-all arm is required. Kept as
        // a real user-facing error rather than `unreachable!()` so a future
        // refactor of the guards above degrades to a diagnostic instead of a
        // panic on user argv (AGENTS.md: "Never panic/unwrap() on user input").
        (class_name, selector) => Err(miette!(
            "Invalid arguments to `beamtalk run`: class_or_dot={class_name:?}, selector={selector:?}\n\
             Usage: beamtalk run <ClassName> <selector> [args...]\n\
             Or:    beamtalk run ."
        )),
    }
}

/// Auto-build the Beamtalk runtime in dev mode if its ebin directory is missing.
fn ensure_runtime_built(
    env: &Env,
    runtime_dir: &std::path::Path,
    layout: repl_startup::RuntimeLayout,
    paths: &repl_startup::BeamPaths,
) -> Result<()> {
    if layout == repl_startup::RuntimeLayout::Dev && !paths.runtime_ebin.exists() {
        info!("Building Beamtalk runtime...");
        let status = crate::commands::build::native::rebar3_tool_command(env)?
            .arg("compile")
            .current_dir(runtime_dir)
            .status()
            .map_err(|e| miette!("Failed to build runtime: {e}"))?;

        if !status.success() {
            return Err(miette!(
                "Failed to build Beamtalk runtime{}",
                crate::commands::build::native::rebar3_restricted_env_hint()
            ));
        }
    }
    Ok(())
}

/// Validate class name and selector for script mode.
///
/// Beamtalk class names must be `UpperCamelCase` identifiers. The selector may be
/// either **unary** (`run`) or a **single arity-1 keyword** (`main:`) — the latter
/// receives the program arguments as a `List(String)` (ADR 0099, amends ADR 0061).
/// Multi-keyword selectors (`move:to:`) stay rejected. Both are injected into
/// Erlang `-eval` strings, so full validation is required.
///
/// Returns `true` when the selector is the arity-1 keyword form (carries args),
/// `false` for the unary form.
pub(crate) fn validate_class_and_selector(class_name: &str, selector: &str) -> Result<bool> {
    if !beamtalk_core::source_analysis::is_valid_class_name(class_name) {
        miette::bail!(
            "Invalid class name '{class_name}': class names must start with an ASCII uppercase \
             letter and contain only ASCII alphanumeric characters and underscores"
        );
    }

    // A single trailing colon makes it the arity-1 keyword form (`main:`). Any
    // other colon (interior, or a second keyword like `move:to:`) is rejected —
    // ADR 0099 deliberately does NOT reopen general keyword-message dispatch.
    let colon_count = selector.matches(':').count();
    let (name_part, is_keyword) = if selector.ends_with(':') && colon_count == 1 {
        (&selector[..selector.len() - 1], true)
    } else if colon_count == 0 {
        (selector, false)
    } else {
        miette::bail!(
            "Invalid selector '{selector}': only a unary selector (e.g. `run`) or a single \
             arity-1 keyword selector (e.g. `main:`) is accepted.\n\
             Multi-keyword sends (e.g. `move: 3 to: 5`) are not supported on the CLI — \
             have your entry take the arguments as a `List(String)` parameter."
        );
    };

    // Erlang unquoted atoms must start with a lowercase letter; an uppercase first
    // character would be parsed as a variable reference, causing a confusing error.
    if name_part.is_empty()
        || !name_part
            .chars()
            .next()
            .is_some_and(|c| c.is_ascii_lowercase())
        || name_part
            .chars()
            .any(|c| !c.is_ascii_alphanumeric() && c != '_')
    {
        miette::bail!(
            "Invalid selector '{selector}': selectors must start with an ASCII lowercase letter \
             and contain only ASCII alphanumeric characters and underscores (an optional single \
             trailing `:` for the arity-1 keyword form)."
        );
    }

    Ok(is_keyword)
}

/// Prepare the BEAM environment and eval arguments for script mode.
///
/// Builds the project, discovers the runtime layout, constructs the BEAM
/// code-path arguments and the `-eval` command string for the run-mode
/// workspace startup.
#[allow(clippy::too_many_arguments)] // the script's entry point plus env and `--optimize`
fn prepare_eval_environment(
    env: &Env,
    project_root: &Utf8PathBuf,
    root_package: &str,
    class_name: &str,
    selector: &str,
    args: &[String],
    raw_mfa: bool,
    optimize: super::OptimizeFlag,
) -> Result<Vec<OsString>> {
    errln!("Building...");
    // Script/eval mode is a development build unless `--optimize` (BT-6099).
    super::build::build(
        env,
        project_root.as_str(),
        &optimize.apply(beamtalk_core::CompilerOptions::default()),
        false,
    )?;

    let repl_startup::DiscoveredRuntime {
        runtime_dir,
        layout,
        paths,
    } = repl_startup::discover_beam_paths()?;
    ensure_runtime_built(env, &runtime_dir, layout, &paths)?;

    let layout = BuildLayout::new(project_root);

    // Unified BEAM environment — single source of truth for code paths
    // and OTP app names. All commands use BeamEnvironment instead of ad-hoc assembly.
    let beam_env = BeamEnvironment::from_layout(&layout, project_root)?;

    let project_path_escaped = crate::beam_compiler::escape_erlang_string(
        &beamtalk_core::paths::canonicalize(project_root).map_or_else(
            |_| project_root.to_string(),
            |p| p.to_string_lossy().into_owned(),
        ),
    );

    // Use PID-scoped workspace ID so that if the workspace metadata or bootstrap
    // produce any per-id artifacts, concurrent invocations don't collide.
    // (Run-mode workspaces are not distributed nodes, so EPMD is not involved.)
    let pid = std::process::id();
    let workspace_id = format!("run_{pid}");

    let eval_cmd = build_script_eval_cmd(
        &workspace_id,
        &project_path_escaped,
        class_name,
        selector,
        args,
        &beam_env.otp_apps,
        root_package,
        raw_mfa,
    );

    // BEAM code-path + `-eval` invocation args (distinct from the program `args`
    // above, which were embedded into `eval_cmd`).
    let mut beam_args = repl_startup::beam_pa_args(&paths);
    beam_args.extend(beam_env.pa_args());

    beam_args.push(OsString::from("-eval"));
    beam_args.push(OsString::from(&eval_cmd));

    Ok(beam_args)
}

/// Run a package script: start a run-mode workspace and call `ClassName>>selector`.
///
/// Starts a fresh run-mode workspace (no REPL server, not registered in
/// `~/.beamtalk/workspaces/`), bootstraps all project classes, dispatches the
/// class message, and exits when it returns.
#[expect(
    clippy::too_many_arguments,
    reason = "the resolved Env and the run flags travel as explicit arguments (BT-6056, BT-6099)"
)]
fn run_script(
    env: &Env,
    project_root: &Utf8PathBuf,
    pkg: &manifest::PackageManifest,
    class_name: &str,
    selector: &str,
    program_args: &[String],
    raw_mfa: bool,
    optimize: super::OptimizeFlag,
) -> Result<()> {
    let is_keyword = validate_class_and_selector(class_name, selector)?;

    // A unary entry opts out of arguments (ADR 0099). Reject trailing tokens so a
    // typo like `beamtalk run Greeter run Alice` is a loud error, not a silent drop.
    if !is_keyword && !program_args.is_empty() {
        miette::bail!(
            "The unary entry '{selector}' takes no arguments, but {n} were given \
             ({args:?}).\n\
             To receive arguments, declare an arity-1 keyword entry that takes a \
             `List(String)`, e.g. `class main: args :: List(String) -> Nil`, and run \
             `beamtalk run {class_name} main: {args_joined}`.",
            n = program_args.len(),
            args = program_args,
            args_joined = program_args.join(" "),
        );
    }

    info!(class = %class_name, selector = %selector, "Running script");

    let args = prepare_eval_environment(
        env,
        project_root,
        &pkg.name,
        class_name,
        selector,
        program_args,
        raw_mfa,
        optimize,
    )?;

    errln!("\nRunning {class_name}>>{selector}...");

    let mut cmd = beamtalk_process::erl::ErlCommand::program(env);
    cmd.arg("-noshell")
        .args(&args)
        .current_dir(project_root.as_std_path())
        .stdin(Stdio::inherit())
        .stdout(Stdio::inherit())
        .stderr(Stdio::inherit());
    beamtalk_process::erl::mark_redirected_stdin(&mut cmd);

    beamtalk_cli::compiler_port::pin_node_binaries(&mut cmd, env);

    let (mut child, tether) = beamtalk_process::tether::spawn_node(&mut cmd)
        .map_err(|e| miette!("{}", beamtalk_process::erl::spawn_failure(env, "erl", &e)))?;

    let status = child
        .wait()
        .map_err(|e| miette!("Failed to wait for BEAM node: {e}"))?;
    drop(tether);

    if let Some(code) = forwarded_exit_code(status) {
        // ADR 0099 §3: the program owns its exit status. `Program exit: N`,
        // `System halt: N`, and the implicit "uncaught error → 1" all surface
        // as the BEAM node's exit code; propagate it verbatim as the CLI's own
        // exit code (POSIX-correct for shells / CI `set -e`). The program has
        // already written any diagnostics to its stderr, so we add no message.
        // A signal kill (SIGKILL, OOM, SIGSEGV) has no exit code and is
        // reported as 128 + signal, the shell convention, so CI sees a failure.
        info!(exit_code = code, "Forwarding script exit code");
        beamtalk_process::console::exit(code);
    }
    // Clean exit, or Ctrl+C (SIGINT) — exit silently.

    info!("Script run completed");
    Ok(())
}

/// The exit code `beamtalk run` must exit with for the BEAM node's `status`,
/// or `None` when it should return normally (success, or an interrupt).
///
/// Ctrl+C (SIGINT) is a deliberate user stop and stays silent success; any other
/// signal kill maps to `128 + signal` as `beamtalk-exec` does.
fn forwarded_exit_code(status: std::process::ExitStatus) -> Option<i32> {
    if status.success() {
        return None;
    }
    #[cfg(unix)]
    {
        use std::os::unix::process::ExitStatusExt;
        if status.signal() == Some(libc::SIGINT) {
            return None;
        }
    }
    beamtalk_process::exit_code::status_code(status)
}

/// Run a class entry method inside a live shared workspace (ADR 0099 §3).
///
/// The connected counterpart of [`run_script`]: instead of booting a fresh
/// run-mode node, discover the project's running workspace (registry under
/// `~/.beamtalk/workspaces/`), connect over the REPL TCP/JSON protocol, and
/// dispatch `ClassName selector [args]` into that node via the `run-entry` op.
///
/// The entry's `Console` output streams back over that connection and is
/// written to **stdout** as it arrives, while the two status lines this
/// function prints go to stderr — so `beamtalk run … --connect | …`
/// pipes the program's output and nothing else, exactly as script mode does.
/// This depends on the workspace side routing a class method's
/// output back to the dispatching session; without that routing the output
/// would be silently dropped despite the entry running successfully.
///
/// On completion the connecting process adopts the entry's status:
///
/// * `Program exit: N` ends only that session (the node and other sessions stay
///   up) and this process exits `N`;
/// * a normal return exits `0`;
/// * an uncaught error prints to stderr and exits `1` (with `--raw-mfa`, also
///   the complete stack, each frame's display name beside its raw MFA)
///
/// — mirroring `beamtalk_script_harness`'s implicit exit contract, but driven by
/// the protocol's `exit_code` / error reply rather than the node's own exit code.
fn run_connected(
    paths: &BeamtalkPaths,
    project_root: &Utf8PathBuf,
    class_name: &str,
    selector: &str,
    program_args: &[String],
    workspace_name: Option<&str>,
    raw_mfa: bool,
) -> Result<()> {
    use crate::commands::repl::process::connect_with_retries;

    let is_keyword = validate_class_and_selector(class_name, selector)?;

    // A unary entry opts out of arguments (ADR 0099) — same guard as run_script,
    // so a typo like `beamtalk run Greeter run Alice --connect` is a loud error.
    if !is_keyword && !program_args.is_empty() {
        miette::bail!(
            "The unary entry '{selector}' takes no arguments, but {n} were given \
             ({args:?}).\n\
             To receive arguments, declare an arity-1 keyword entry that takes a \
             `List(String)`, e.g. `class main: args :: List(String) -> Nil`, and run \
             `beamtalk run {class_name} main: {args_joined} --connect`.",
            n = program_args.len(),
            args = program_args,
            args_joined = program_args.join(" "),
        );
    }

    info!(class = %class_name, selector = %selector, "Dispatching entry into shared workspace");

    // Discover the project's workspace from the registry (no build — the live
    // node already holds the compiled project).
    let workspace_id =
        workspace::workspace_id_for_project(project_root.as_std_path(), workspace_name)?;
    let Some(node_info) = workspace::get_node_info(paths, &workspace_id)? else {
        miette::bail!(
            "No workspace is registered for this project.\n\
             Start one first — `beamtalk repl` (interactive) or `beamtalk run .` \
             (service) — or omit `--connect` to run in a fresh node."
        );
    };
    if !workspace::is_node_running(paths, &node_info, Some(&workspace_id)) {
        if let Some(err) = workspace::unresponsive_node_error(paths, &workspace_id, &node_info) {
            return Err(err);
        }
        miette::bail!(
            "The workspace for this project (`{workspace_id}`) is registered but not \
             running.\n\
             Start it with `beamtalk repl` or `beamtalk run .`, or omit `--connect` \
             to run in a fresh node."
        );
    }

    let cookie = workspace::read_workspace_cookie(paths, &workspace_id)?;
    let host = node_info.connect_host().to_string();
    let port = node_info.port;

    errln!("Connecting to workspace {workspace_id} (port {port})...");
    let mut client = connect_with_retries(&paths.workspaces_base_dir()?, &host, port, &cookie)?;

    errln!("Running {class_name}>>{selector} (connected)...\n");

    // Ctrl-C interrupts the dispatched job (parity with the REPL eval path).
    let interrupted = super::util::sigint_flag();

    let response = client.dispatch_entry(class_name, selector, program_args, &interrupted)?;

    // Streaming already printed incremental `Console` output; a non-streamed
    // reply may still carry buffered output in `output`.
    if let Some(out) = &response.output {
        out!("{out}");
        let _ = std::io::Write::flush(&mut std::io::stdout());
    }

    // ADR 0099 §3: adopt the dispatched entry's status as this process's exit
    // code. `Program exit: N` carries `exit_code`; the session has already ended
    // server-side while the shared node stays up.
    if let Some(code) = response.exit_code {
        info!(exit_code = code, "Adopting connected Program exit: status");
        beamtalk_process::console::exit(i32::from(code));
    }

    // An uncaught error → message to stderr + exit 1 (mirror the run harness).
    let is_error = response
        .status
        .as_ref()
        .is_some_and(|s| s.iter().any(|f| f == "error" || f == "test-error"));
    if is_error {
        if let Some(err) = response.error.as_ref().or(response.message.as_ref()) {
            errln!("{err}");
        }
        // The reply carries the complete stack, both forms per frame; render it
        // here, on the client that asked for it: the visible frames by default,
        // everything under `--raw-mfa` (as script mode prints).
        if let Some(frames) = &response.frames {
            for line in beamtalk_repl_protocol::render_run_error_frames(frames, raw_mfa) {
                errln!("{line}");
            }
        }
        std::process::exit(1);
    }

    // Normal return → exit 0. The entry's return value is discarded, matching
    // run-mode's `beamtalk_script_harness:dispatch/3`.
    info!("Connected script run completed");
    Ok(())
}

/// Build the Erlang `-eval` string for script mode.
///
/// Separated from `run_script` so the generated code can be unit-tested without
/// needing a full Erlang runtime or compiled project.
///
/// ADR 0072: When the package has `[native.dependencies]`, the corresponding
/// OTP applications (gun, cowboy, etc.) are started before the workspace so
/// that FFI calls into hex deps work at runtime.
#[allow(clippy::too_many_arguments)] // one eval-string input per run-mode knob
fn build_script_eval_cmd(
    workspace_id: &str,
    project_path_escaped: &str,
    class_name: &str,
    selector: &str,
    program_args: &[String],
    hex_dep_names: &[String],
    root_package: &str,
    raw_mfa: bool,
) -> String {
    let hex_deps_start = repl_startup::hex_deps_start_fragment(hex_dep_names);
    // BT-3651: record the root package (and load its .app) before the workspace
    // starts, from the Rust-parsed manifest.
    let root_package_start = repl_startup::root_package_fragment(Some(root_package));

    // The selector is always quoted as an atom so the arity-1 keyword form
    // (`'main:'`) is valid Erlang; a unary `'run'` is equally well-formed.
    let selector_atom = format!("'{selector}'");

    // Dispatch arguments for `class_send/3` (a list of method arguments). A
    // keyword entry (`main:`) is arity-1 and receives the program argv as a
    // single `List(String)` argument — so the dispatch list has exactly one
    // element, the argv list itself (`[[<<"a">>, <<"b">>]]`, or `[[]]` when no
    // args). A unary entry receives no arguments (ADR 0099).
    let dispatch_args = if selector.ends_with(':') {
        format!("[[{}]]", format_program_args_list(program_args))
    } else {
        "[]".to_string()
    };

    // BT-4821: `--raw-mfa` is a render option handed to the harness as an
    // argument. This node has one consumer, and nothing is written to the
    // application environment.
    // `run` always passes its option, so the hidden-frames notice (which names
    // `--raw-mfa`) is printed here and not for an escript's `dispatch/3`.
    let dispatch_call = format!(
        "beamtalk_script_harness:dispatch('{class_name}', {selector_atom}, {dispatch_args}, \
         #{{raw_mfa => {raw_mfa}}})"
    );

    format!(
        "{log_to_stderr}\
         {hex_deps_start}\
         {root_package_start}\
         {{ok, _}} = application:ensure_all_started(beamtalk_workspace), \
         application:set_env(beamtalk_runtime, program_name, <<\"beamtalk\">>), \
         {{ok, _}} = beamtalk_workspace_sup:start_link(\
         #{{workspace_id => <<\"{workspace_id}\">>, \
         project_path => <<\"{project_path_escaped}\"/utf8>>, \
         mode => run, \
         node_owning => true}}), \
         case beamtalk_class_registry:class_exists('{class_name}') of \
             false -> \
                 beamtalk_script_harness:write_error(\"Error: ~ts~n\", [beamtalk_error:format(beamtalk_error:new(class_not_found, '{class_name}'))]), \
                 halt(1); \
             true -> \
                 {dispatch_call} \
         end.",
        log_to_stderr = repl_startup::LOG_TO_STDERR_FRAGMENT,
    )
}

/// Render the program arguments as an Erlang list of UTF-8 binaries — the
/// runtime representation of a Beamtalk `List(String)`.
///
/// Each argument is emitted as an explicit byte-segment binary built from its
/// UTF-8 bytes (e.g. `<<65,108,105,99,101>>` for `"Alice"`). This is encoding-
/// agnostic — it does not depend on how `erl` decodes the `-eval` string — so a
/// non-ASCII or multi-byte argument (`café`, an emoji) becomes the same correct
/// UTF-8 `String` the escript path produces via `unicode:characters_to_binary`.
/// The result is the comma-joined inner content (no surrounding brackets).
fn format_program_args_list(program_args: &[String]) -> String {
    program_args
        .iter()
        .map(|arg| {
            let bytes = arg
                .as_bytes()
                .iter()
                .map(u8::to_string)
                .collect::<Vec<_>>()
                .join(", ");
            format!("<<{bytes}>>")
        })
        .collect::<Vec<_>>()
        .join(", ")
}

/// Run a package as a persistent OTP service.
///
/// Starts a persistent workspace (with REPL server) so that all project classes
/// are registered via the workspace bootstrap before the OTP application's root
/// supervisor `init/1` runs. The workspace node is detached — the CLI returns
/// once the service is up, printing the REPL port for later connection.
///
/// If a workspace for this project is already running, prints the existing port
/// and exits 0 (idempotent, matching `systemctl start` conventions).
///
/// All status/progress output goes to stderr, matching script and connected
/// mode: `beamtalk run`'s stdout is program output only.
fn run_package_as_otp_application(
    env: &Env,
    paths: &BeamtalkPaths,
    project_root: &Utf8PathBuf,
    pkg: &manifest::PackageManifest,
    app_config: &manifest::ApplicationConfig,
    optimize: super::OptimizeFlag,
) -> Result<()> {
    info!(name = %pkg.name, "Running as OTP service (workspace-first)");

    // Early probe: if the workspace+app is already running, skip building entirely.
    if let Some(port) =
        probe_running_workspace_app(env, paths, project_root.as_std_path(), &pkg.name)
    {
        errln!(
            "{} v{} is already running (REPL port {})\nConnect with: beamtalk repl",
            pkg.name,
            pkg.version,
            port
        );
        return Ok(());
    }

    // Service mode builds as `beamtalk build` does (a development build unless
    // `--optimize`). `--optimize` is part of the build provenance stamp, so a
    // different default here made every `build` after a `run .` (and the
    // reverse) recompile the whole package and every dependency (BT-6201).
    errln!("Building...");
    super::build::build(
        env,
        project_root.as_str(),
        &optimize.apply(beamtalk_core::CompilerOptions::default()),
        false,
    )?;

    let repl_startup::DiscoveredRuntime {
        runtime_dir,
        layout,
        paths: beam_paths,
    } = repl_startup::discover_beam_paths()?;
    ensure_runtime_built(env, &runtime_dir, layout, &beam_paths)?;

    let layout = BuildLayout::new(project_root);

    // Unified BEAM environment for service mode
    let beam_env = BeamEnvironment::from_layout(&layout, project_root)?;
    let extra_code_paths = beam_env.code_paths_std();
    let ebin_dir: PathBuf = layout.ebin_dir().into_std_path_buf();

    let ws_config = workspace::WorkspaceConfig {
        port: 0,                // ephemeral port: OS assigns
        bind_addr: None,        // loopback default
        auto_cleanup: false,    // persistent (not auto_cleanup)
        max_idle_seconds: None, // use workspace default
        log_level: "info",
        otp_app_name: Some(&pkg.name),
        root_package: Some(&pkg.name),
        hex_dep_names: &beam_env.otp_apps,
        // BT-5389: the service sees the caller's environment (`$PORT`, …).
        caller_env: true,
    };

    let (node_info, is_new, workspace_id) = match workspace::get_or_start_workspace(
        env,
        paths,
        project_root.as_std_path(),
        None,
        &beam_paths,
        &extra_code_paths,
        &ws_config,
    ) {
        Ok(started) => started,
        Err(error) => return report_startup_failure(&pkg.name, error),
    };

    if !is_new {
        let already_running = ensure_otp_app_in_workspace(
            env,
            paths,
            &node_info.node_name,
            &workspace_id,
            &pkg.name,
            &ebin_dir,
            &beam_paths,
            project_root.as_std_path(),
        )?;

        if already_running {
            errln!(
                "{} v{} is already running (REPL port {})\nConnect with: beamtalk repl",
                pkg.name,
                pkg.version,
                node_info.port
            );
        } else {
            // BT-5389: the environment is the running node's, fixed when it
            // started; say so, since a fresh `run .` passes the caller's.
            errln!(
                "\nStarted {} v{} in existing workspace\n  Supervisor : {}\n  REPL port  : {}   (connect with: beamtalk repl)\n  Logs       : beamtalk workspace logs {workspace_id}\n  Environment: the workspace's own; to pass this shell's, run `beamtalk workspace stop` first",
                pkg.name,
                pkg.version,
                app_config.supervisor,
                node_info.port
            );
        }
        return Ok(());
    }

    errln!(
        "\nStarted {} v{}\n  Supervisor : {}\n  REPL port  : {}   (connect with: beamtalk repl)\n  Logs       : beamtalk workspace logs {workspace_id}",
        pkg.name,
        pkg.version,
        app_config.supervisor,
        node_info.port
    );

    info!("OTP service started");
    Ok(())
}

/// Report a service whose node ended during start-up, and take over its exit
/// status: `Program exit: N` while starting makes `beamtalk run .` exit `N`
/// (BT-6761). Any other error is passed back.
fn report_startup_failure(app_name: &str, error: miette::Report) -> Result<()> {
    let ended = error.downcast::<workspace::StartupEnded>()?;
    errln!("{}", ended.message(app_name));
    match ended.ending {
        workspace::Ending::Exited(0) => Ok(()),
        workspace::Ending::Exited(status) => beamtalk_process::console::exit(i32::from(status)),
        workspace::Ending::Crashed | workspace::Ending::Unknown => std::process::exit(1),
    }
}

/// Choose `-sname` or `-name` based on the node name's host part.
///
/// Short hostnames (e.g. `localhost`) require `-sname`; fully qualified
/// hostnames (containing `.`) require `-name`. Using `-name` with `localhost`
/// causes Erlang to reject it as "illegal".
fn node_name_flag(node_name: &str) -> &'static str {
    if let Some((_local, host)) = node_name.split_once('@') {
        if host.contains('.') {
            "-name"
        } else {
            "-sname"
        }
    } else {
        "-sname"
    }
}

/// Run the `erl -noshell -hidden` command for a short-lived named client
/// node that RPCs into the workspace (`args` carries its `-sname`/`-name`
/// and an `-eval` that begins with `cookie_env::restore_then`), and wait for
/// it.
///
/// A named node starts epmd if none is running, so this goes through
/// `ErlCommand::node` (the resolved real `erl`, BT-5185), which pins
/// epmd's bind address (BT-3987).
fn run_hidden_client(
    paths: &BeamtalkPaths,
    env: &Env,
    args: &[OsString],
    project_root: &std::path::Path,
    cookie: &str,
) -> std::io::Result<std::process::Output> {
    // BT-5126 / BT-5185: the node boots its cookie from a private home, never
    // from argv; the guard outlives the node.
    let cookie_home = cookie_env::CookieHome::new(cookie)?;
    hidden_client_command(paths, env, args, project_root, &cookie_home).output()
}

/// The command [`run_hidden_client`] runs.
fn hidden_client_command(
    paths: &BeamtalkPaths,
    env: &Env,
    args: &[OsString],
    project_root: &std::path::Path,
    cookie_home: &cookie_env::CookieHome,
) -> Command {
    let mut cmd = beamtalk_process::erl::ErlCommand::node(env, paths.root().ok());
    cmd.arg("-noshell")
        .arg("-hidden")
        .args(args)
        // BT-5127: pin this client's distribution listener to loopback too.
        .args(beamtalk_process::erl::loopback_dist_args(env))
        // BT-5756: a named client starts epmd when none answers; spawned in
        // the project, that epmd would hold the project directory open on
        // Windows. The client only makes RPCs with absolute paths, so it
        // needs no project cwd of its own.
        .current_dir(repl_startup::ErlSpawnDir::for_project(env, project_root).cwd());
    cookie_home.apply(&mut cmd, env);
    cmd.into_command()
}

/// Erlang that ends the idle monitor of the workspace on `node`: one that
/// `beamtalk repl` or `workspace start` started stops when nobody uses it for
/// four hours, and a service in it with it. Its supervisor doesn't start a child
/// again that was ended through it. It works in a workspace of any version; one
/// without an idle monitor answers an error, which says nothing here.
fn keep_running_fragment(node: &str) -> String {
    format!(
        "rpc:call('{node}', supervisor, terminate_child, \
         [beamtalk_workspace_sup, beamtalk_idle_monitor], 30000)"
    )
}

/// Probe whether the named OTP application is already running in the project's workspace.
///
/// Returns `Some(port)` if the application is running, `None` otherwise. Its
/// workspace then runs until it is stopped ([`keep_running_fragment`]).
/// Failures are swallowed — callers fall through to the normal startup path.
fn probe_running_workspace_app(
    env: &Env,
    paths: &BeamtalkPaths,
    project_root: &std::path::Path,
    app_name: &str,
) -> Option<u16> {
    let workspace_id = workspace::workspace_id_for_project(project_root, None).ok()?;
    let node_info = workspace::get_node_info(paths, &workspace_id).ok()??;
    if !workspace::is_node_running(paths, &node_info, Some(&workspace_id)) {
        return None;
    }

    let repl_startup::DiscoveredRuntime {
        paths: beam_paths, ..
    } = repl_startup::discover_beam_paths().ok()?;
    let cookie = workspace::read_workspace_cookie(paths, &workspace_id).ok()?;
    let pid = std::process::id();
    let client_node = format!("beamtalk_run_probe_{pid}@localhost");

    let eval_cmd = format!(
        "Apps = rpc:call('{node}', application, which_applications, [], 30000), \
         Names = case Apps of \
             {{badrpc, _}} -> []; \
             L when is_list(L) -> [element(1, A) || A <- L] \
         end, \
         case lists:member('{app_name}', Names) of \
             true -> {keep_running}, io:format(\"running~n\"), halt(0); \
             false -> io:format(\"not_running~n\"), halt(0) \
         end.",
        node = node_info.node_name,
        keep_running = keep_running_fragment(&node_info.node_name),
    );

    let mut args = repl_startup::beam_pa_args(&beam_paths);
    args.push(OsString::from(node_name_flag(&client_node)));
    args.push(OsString::from(&client_node));
    args.push(OsString::from("-eval"));
    args.push(OsString::from(cookie_env::restore_then(&eval_cmd)));

    let output = run_hidden_client(paths, env, &args, project_root, &cookie).ok()?;

    if output.status.success()
        && String::from_utf8_lossy(&output.stdout)
            .trim()
            .starts_with("running")
    {
        Some(node_info.port)
    } else {
        None
    }
}

/// Ensure the named OTP application is running inside an existing workspace node.
///
/// Returns `true` if the app was already running, `false` if it was just started.
/// The workspace then runs until it is stopped ([`keep_running_fragment`]).
#[expect(
    clippy::too_many_arguments,
    reason = "the resolved Env and BeamtalkPaths travel as two explicit arguments (BT-6056)"
)]
fn ensure_otp_app_in_workspace(
    env: &Env,
    paths: &BeamtalkPaths,
    workspace_node: &str,
    workspace_id: &str,
    app_name: &str,
    ebin_dir: &std::path::Path,
    beam_paths: &repl_startup::BeamPaths,
    project_root: &std::path::Path,
) -> Result<bool> {
    let cookie = workspace::read_workspace_cookie(paths, workspace_id)?;

    let pid = std::process::id();
    let client_node = format!("beamtalk_run_rpc_{pid}@localhost");

    let ebin_escaped =
        crate::beam_compiler::escape_erlang_string(&to_forward_slash(&ebin_dir.to_string_lossy()));
    let project_path_escaped = crate::beam_compiler::escape_erlang_string(&to_forward_slash(
        &project_root.to_string_lossy(),
    ));

    let eval_cmd = format!(
        "rpc:call('{workspace_node}', code, add_path, [\"{ebin_escaped}\"]), \
         rpc:call('{workspace_node}', beamtalk_workspace_bootstrap, activate_project_modules, [<<\"{project_path_escaped}\"/utf8>>], 30000), \
         Result = rpc:call('{workspace_node}', application, ensure_all_started, ['{app_name}'], 30000), \
         case Result of \
             {{ok, []}} -> {keep_running}, io:format(\"already~n\"), halt(0); \
             {{ok, _}} -> {keep_running}, io:format(\"started~n\"), halt(0); \
             _ -> io:format(\"error: ~tp~n\", [Result]), halt(1) \
         end.",
        keep_running = keep_running_fragment(workspace_node),
    );

    let mut args = repl_startup::beam_pa_args(beam_paths);
    args.push(OsString::from(node_name_flag(&client_node)));
    args.push(OsString::from(&client_node));
    args.push(OsString::from("-eval"));
    args.push(OsString::from(cookie_env::restore_then(&eval_cmd)));

    let output = run_hidden_client(paths, env, &args, project_root, &cookie)
        .map_err(|e| miette!("{}", beamtalk_process::erl::spawn_failure(env, "erl", &e)))?;

    let stdout = String::from_utf8_lossy(&output.stdout);

    if output.status.success() {
        Ok(stdout.trim().starts_with("already"))
    } else {
        let stderr = String::from_utf8_lossy(&output.stderr);
        miette::bail!(
            "Failed to start OTP application '{app_name}' in existing workspace.\n\
             The workspace may be in an incompatible state.\n\
             Try stopping the workspace first with: beamtalk workspace stop\n\
             stdout: {}\n\
             stderr: {stderr}",
            stdout.trim()
        )
    }
}

#[cfg(test)]
mod tests {

    #[cfg(unix)]
    #[test]
    fn forwarded_exit_code_maps_signals_and_codes() {
        let status = |script: &str| {
            std::process::Command::new("sh")
                .args(["-c", script])
                .status()
                .unwrap()
        };
        assert_eq!(forwarded_exit_code(status("exit 0")), None);
        assert_eq!(forwarded_exit_code(status("exit 3")), Some(3));
        // BEAM killed by SIGKILL (e.g. the OOM killer): must not look like success.
        assert_eq!(forwarded_exit_code(status("kill -9 $$")), Some(137));
        assert_eq!(forwarded_exit_code(status("kill -11 $$")), Some(139));
        // Ctrl+C is unchanged: silent success.
        assert_eq!(forwarded_exit_code(status("kill -INT $$")), None);
    }
    use super::*;
    use beamtalk_workspace::test_cwd::with_cwd;
    use serial_test::serial;
    use std::fs;
    use tempfile::TempDir;

    fn create_test_project_with_manifest(temp: &TempDir, manifest: &str) -> String {
        let src_path = temp.path().join("src");
        fs::create_dir_all(&src_path).unwrap();
        fs::write(
            src_path.join("main.bt"),
            "main := [\"Hello, World!\" length].",
        )
        .unwrap();
        fs::write(temp.path().join("beamtalk.toml"), manifest).unwrap();
        temp.path().to_string_lossy().to_string()
    }

    #[test]
    #[serial(cwd)]
    fn test_run_no_manifest() {
        let env = &beamtalk_cli::env::Env::from_process();
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let temp = TempDir::new().unwrap();
        let src_path = temp.path().join("src");
        fs::create_dir_all(&src_path).unwrap();
        fs::write(src_path.join("main.bt"), "main := [42].").unwrap();

        let result = with_cwd(temp.path(), || {
            run(
                paths,
                env,
                ".",
                None,
                &[],
                false,
                None,
                false,
                crate::commands::OptimizeFlag::default(),
            )
        });
        assert!(result.is_err());
        let err = format!("{:?}", result.unwrap_err());
        assert!(
            err.contains("No beamtalk.toml"),
            "Should mention missing manifest: {err}"
        );
    }

    // --- connected-mode `beamtalk run --connect` ---

    #[test]
    #[serial(cwd)]
    fn test_run_connect_rejects_dot_service_mode() {
        let env = &beamtalk_cli::env::Env::from_process();
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        // `--connect` is a script-mode feature; `beamtalk run . --connect` is rejected
        // before any service-mode work.
        let temp = TempDir::new().unwrap();
        create_test_project_with_manifest(
            &temp,
            "[package]\nname = \"my_app\"\nversion = \"0.1.0\"\n",
        );
        let result = with_cwd(temp.path(), || {
            run(
                paths,
                env,
                ".",
                None,
                &[],
                true,
                None,
                false,
                crate::commands::OptimizeFlag::default(),
            )
        });
        assert!(result.is_err());
        let err = format!("{:?}", result.unwrap_err());
        assert!(
            err.contains("script mode"),
            "`--connect` with `.` should be rejected: {err}"
        );
    }

    #[test]
    #[serial(cwd)]
    fn test_run_connect_unary_entry_rejects_args() {
        let env = &beamtalk_cli::env::Env::from_process();
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        // The connected path applies the same unary-entry argument guard as run_script,
        // and does so before attempting any workspace discovery (so no live node needed).
        let temp = TempDir::new().unwrap();
        create_test_project_with_manifest(
            &temp,
            "[package]\nname = \"my_app\"\nversion = \"0.1.0\"\n",
        );
        let args = vec!["Alice".to_string()];
        let result = with_cwd(temp.path(), || {
            run(
                paths,
                env,
                "Greeter",
                Some("run"),
                &args,
                true,
                None,
                false,
                crate::commands::OptimizeFlag::default(),
            )
        });
        assert!(result.is_err());
        let err = format!("{:?}", result.unwrap_err());
        assert!(
            err.contains("takes no arguments"),
            "Unary entry with args should be rejected in connected mode: {err}"
        );
    }

    #[test]
    #[serial(cwd)]
    fn test_run_connect_validates_class_name() {
        let env = &beamtalk_cli::env::Env::from_process();
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        // An invalid class name is rejected in connected mode (validation runs before
        // discovery), so a `--workspace` (implies `--connect`) with a bad class fails fast.
        let temp = TempDir::new().unwrap();
        create_test_project_with_manifest(
            &temp,
            "[package]\nname = \"my_app\"\nversion = \"0.1.0\"\n",
        );
        let result = with_cwd(temp.path(), || {
            run(
                paths,
                env,
                "bad",
                Some("main:"),
                &[],
                false,
                Some("ws"),
                false,
                crate::commands::OptimizeFlag::default(),
            )
        });
        assert!(result.is_err());
        let err = format!("{:?}", result.unwrap_err());
        assert!(
            err.contains("Invalid class name"),
            "Invalid class name should be rejected in connected mode: {err}"
        );
    }

    #[test]
    #[serial(cwd)]
    fn test_run_dot_no_application() {
        let env = &beamtalk_cli::env::Env::from_process();
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let temp = TempDir::new().unwrap();
        create_test_project_with_manifest(
            &temp,
            "[package]\nname = \"my_app\"\nversion = \"0.1.0\"\n",
        );

        let result = with_cwd(temp.path(), || {
            run(
                paths,
                env,
                ".",
                None,
                &[],
                false,
                None,
                false,
                crate::commands::OptimizeFlag::default(),
            )
        });
        assert!(result.is_err());
        let err = format!("{:?}", result.unwrap_err());
        assert!(
            err.contains("No entry point defined"),
            "Should mention missing entry point: {err}"
        );
    }

    #[test]
    #[serial(cwd)]
    fn test_run_class_missing_selector() {
        let env = &beamtalk_cli::env::Env::from_process();
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let temp = TempDir::new().unwrap();
        create_test_project_with_manifest(
            &temp,
            "[package]\nname = \"my_app\"\nversion = \"0.1.0\"\n",
        );

        let result = with_cwd(temp.path(), || {
            run(
                paths,
                env,
                "Main",
                None,
                &[],
                false,
                None,
                false,
                crate::commands::OptimizeFlag::default(),
            )
        });
        assert!(result.is_err());
        let err = format!("{:?}", result.unwrap_err());
        assert!(
            err.contains("Missing selector"),
            "Should mention missing selector: {err}"
        );
    }

    #[test]
    #[serial(cwd)]
    fn test_run_invalid_class_name_lowercase() {
        let env = &beamtalk_cli::env::Env::from_process();
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let temp = TempDir::new().unwrap();
        create_test_project_with_manifest(
            &temp,
            "[package]\nname = \"my_app\"\nversion = \"0.1.0\"\n",
        );

        let result = with_cwd(temp.path(), || {
            run(
                paths,
                env,
                "main",
                Some("run"),
                &[],
                false,
                None,
                false,
                crate::commands::OptimizeFlag::default(),
            )
        });
        assert!(result.is_err());
        let err = format!("{:?}", result.unwrap_err());
        assert!(
            err.contains("Invalid class name"),
            "Should reject lowercase class name: {err}"
        );
    }

    #[test]
    #[serial(cwd)]
    fn test_run_path_like_string_requires_selector() {
        let env = &beamtalk_cli::env::Env::from_process();
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        // Path-like strings are treated as class names (not paths); a missing selector
        // triggers a clear "Missing selector" error rather than a path-not-found error.
        let temp = TempDir::new().unwrap();
        create_test_project_with_manifest(
            &temp,
            "[package]\nname = \"my_app\"\nversion = \"0.1.0\"\n",
        );
        let result = with_cwd(temp.path(), || {
            run(
                paths,
                env,
                "/looks/like/path",
                None,
                &[],
                false,
                None,
                false,
                crate::commands::OptimizeFlag::default(),
            )
        });
        assert!(result.is_err());
        let err = format!("{:?}", result.unwrap_err());
        assert!(
            err.contains("Missing selector"),
            "Path-like class name should require selector: {err}"
        );
    }

    #[test]
    #[serial(cwd)]
    fn test_run_invalid_selector_uppercase() {
        let env = &beamtalk_cli::env::Env::from_process();
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let temp = TempDir::new().unwrap();
        create_test_project_with_manifest(
            &temp,
            "[package]\nname = \"my_app\"\nversion = \"0.1.0\"\n",
        );

        let result = with_cwd(temp.path(), || {
            run(
                paths,
                env,
                "Main",
                Some("Run"),
                &[],
                false,
                None,
                false,
                crate::commands::OptimizeFlag::default(),
            )
        });
        assert!(result.is_err());
        let err = format!("{:?}", result.unwrap_err());
        assert!(
            err.contains("Invalid selector"),
            "Uppercase selector should be rejected: {err}"
        );
    }

    #[test]
    #[serial(cwd)]
    fn test_run_with_syntax_error() {
        let env = &beamtalk_cli::env::Env::from_process();
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let temp = TempDir::new().unwrap();
        let src_path = temp.path().join("src");
        fs::create_dir_all(&src_path).unwrap();
        fs::write(src_path.join("main.bt"), "main := [1 + ].").unwrap();
        fs::write(
            temp.path().join("beamtalk.toml"),
            "[package]\nname = \"my_app\"\nversion = \"0.1.0\"\n",
        )
        .unwrap();

        let result = with_cwd(temp.path(), || {
            run(
                paths,
                env,
                "Main",
                Some("run"),
                &[],
                false,
                None,
                false,
                crate::commands::OptimizeFlag::default(),
            )
        });
        assert!(result.is_err());
    }

    #[test]
    #[serial(cwd)]
    fn test_run_old_package_start_field_rejected() {
        let env = &beamtalk_cli::env::Env::from_process();
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        // The old [package] start = "module" key is gone. Unknown keys are an
        // error (BT-5076), so the manifest fails to parse and names the key
        // instead of silently ignoring it.
        let temp = TempDir::new().unwrap();
        create_test_project_with_manifest(
            &temp,
            "[package]\nname = \"my_app\"\nversion = \"0.1.0\"\nstart = \"main\"\n",
        );

        let result = with_cwd(temp.path(), || {
            run(
                paths,
                env,
                ".",
                None,
                &[],
                false,
                None,
                false,
                crate::commands::OptimizeFlag::default(),
            )
        });
        assert!(result.is_err());
        let err = format!("{:?}", result.unwrap_err());
        assert!(
            err.contains("unknown field `start`"),
            "Old [package] start should be reported as an unknown key: {err}"
        );
    }

    #[test]
    fn test_script_eval_cmd_no_erlang_comments() {
        // Regression: Erlang %% comments in a -eval string comment out
        // everything to end-of-line, which is the entire eval string.
        let cmd = build_script_eval_cmd(
            "run_42",
            "/tmp/foo",
            "SmokeTest",
            "answer",
            &[],
            &[],
            "my_pkg",
            false,
        );
        assert!(
            !cmd.contains("%%"),
            "Eval string must not contain Erlang line comments: {cmd}"
        );
        assert!(
            !cmd.contains(" % "),
            "Eval string must not contain Erlang line comments: {cmd}"
        );
    }

    #[test]
    fn test_script_eval_cmd_contains_dispatch_and_halt() {
        let cmd = build_script_eval_cmd(
            "run_1",
            "/proj",
            "MyClass",
            "run",
            &[],
            &[],
            "my_pkg",
            false,
        );
        // The entry dispatch + implicit exit-code mapping is owned by the run
        // harness (ADR 0099 §3); the eval routes through it instead of an inline
        // class_send + halt(0).
        assert!(
            cmd.contains(
                "beamtalk_script_harness:dispatch('MyClass', 'run', [], #{raw_mfa => false})"
            ),
            "Eval should dispatch via the run harness: {cmd}"
        );
        assert!(
            cmd.contains("halt(1)"),
            "Eval should halt(1) on class-not-found: {cmd}"
        );
        assert!(cmd.ends_with("end."), "Eval should end with 'end.': {cmd}");
    }

    #[test]
    fn test_node_name_flag_short_hostname() {
        assert_eq!(node_name_flag("beamtalk_run_probe_1@localhost"), "-sname");
        assert_eq!(node_name_flag("beamtalk_workspace_abc@myhost"), "-sname");
    }

    #[test]
    fn test_node_name_flag_fqdn() {
        assert_eq!(node_name_flag("node@host.example.com"), "-name");
    }

    #[test]
    fn test_node_name_flag_no_host() {
        assert_eq!(node_name_flag("beamtalk_workspace_abc"), "-sname");
    }

    #[test]
    fn test_hidden_client_command_is_not_spawned_in_the_project_bt_5756() {
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let env = &beamtalk_cli::env::Env::from_process();
        let project = tempfile::TempDir::new().unwrap();
        let home = cookie_env::CookieHome::new("c").unwrap();
        let cmd = hidden_client_command(paths, env, &[], project.path(), &home);
        let cwd = cmd.get_current_dir().expect("the spawn sets a cwd");
        assert!(
            !cwd.starts_with(project.path()),
            "the hidden client must not be spawned inside the project: {}",
            cwd.display()
        );
    }

    #[test]
    fn test_hidden_client_command_pins_epmd_address() {
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let env = &beamtalk_cli::env::Env::from_process();
        // BT-3987: the probe/RPC client is a named node, so it must hand erl
        // an explicit epmd address (the value rule is beamtalk_workspace's).
        let args = [OsString::from("-sname"), OsString::from("probe@localhost")];
        let home = cookie_env::CookieHome::new("c").unwrap();
        let cmd = hidden_client_command(paths, env, &args, std::path::Path::new("."), &home);
        let epmd = cmd
            .get_envs()
            .find(|(k, _)| *k == std::ffi::OsStr::new("ERL_EPMD_ADDRESS"))
            .and_then(|(_, v)| v);
        assert!(epmd.is_some(), "ERL_EPMD_ADDRESS must be set");
    }

    /// BT-5127: the client node's distribution listener is pinned to loopback
    /// (unless the operator opted out with a non-loopback `ERL_EPMD_ADDRESS`).
    #[test]
    fn test_hidden_client_command_pins_dist_interface() {
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let env = &beamtalk_cli::env::Env::from_process();
        let args = [OsString::from("-sname"), OsString::from("probe@localhost")];
        let home = cookie_env::CookieHome::new("c").unwrap();
        let cmd = hidden_client_command(paths, env, &args, std::path::Path::new("."), &home);
        let cmd_argv: Vec<_> = cmd
            .get_args()
            .map(|a| a.to_string_lossy().into_owned())
            .collect();
        let pinned = cmd_argv.iter().any(|a| a == "inet_dist_use_interface");
        assert_eq!(
            pinned,
            beamtalk_process::erl::loopback_dist_args(env).contains(&"inet_dist_use_interface")
        );
    }

    /// BT-5126 / BT-5185: the probe/RPC client carries no cookie in argv
    /// (not even a placeholder) or the environment; it boots from the private
    /// cookie home.
    #[test]
    fn test_hidden_client_command_keeps_cookie_out_of_argv() {
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let env = &beamtalk_cli::env::Env::from_process();
        let args = [OsString::from("-sname"), OsString::from("probe@localhost")];
        let home = cookie_env::CookieHome::new("s3cr3t-cookie").unwrap();
        let cmd = hidden_client_command(paths, env, &args, std::path::Path::new("."), &home);
        assert!(
            cmd.get_args().all(|a| {
                let a = a.to_string_lossy();
                !a.contains("s3cr3t") && a != "-setcookie"
            }),
            "no cookie in argv"
        );
        assert!(
            cmd.get_envs()
                .all(|(_, v)| v.is_none_or(|v| !v.to_string_lossy().contains("s3cr3t"))),
            "no cookie in the environment"
        );
        let env = cmd
            .get_envs()
            .find(|(k, _)| *k == std::ffi::OsStr::new(cookie_env::COOKIE_HOME_ENV))
            .and_then(|(_, v)| v);
        assert_eq!(env, Some(home.path().as_os_str()));
    }

    #[test]
    fn test_script_eval_cmd_interpolates_parameters() {
        let cmd = build_script_eval_cmd(
            "run_99",
            "/my/project",
            "Counter",
            "increment",
            &[],
            &[],
            "my_pkg",
            false,
        );
        assert!(cmd.contains("run_99"), "workspace_id not interpolated");
        assert!(cmd.contains("/my/project"), "project_path not interpolated");
        // ADR 0125 §1.4: run mode is `mode => run`, not the removed `repl` boolean.
        assert!(cmd.contains("mode => run"), "workspace mode not set: {cmd}");
        assert!(!cmd.contains("repl =>"), "removed repl key present: {cmd}");
        assert!(
            cmd.contains("'Counter'"),
            "class_name not interpolated: {cmd}"
        );
        assert!(
            cmd.contains("increment"),
            "selector not interpolated: {cmd}"
        );
    }

    #[test]
    fn test_script_eval_cmd_starts_hex_deps() {
        let hex_deps = vec!["gun".to_string(), "cowboy".to_string()];
        let cmd = build_script_eval_cmd(
            "run_1",
            "/proj",
            "MyClass",
            "run",
            &[],
            &hex_deps,
            "my_pkg",
            false,
        );
        assert!(
            cmd.contains("application:ensure_all_started(cowboy)"),
            "Should start cowboy: {cmd}"
        );
        assert!(
            cmd.contains("application:ensure_all_started(gun)"),
            "Should start gun: {cmd}"
        );
        // Hex deps should be started before the workspace
        let cowboy_pos = cmd.find("ensure_all_started(cowboy)").unwrap();
        let workspace_pos = cmd.find("ensure_all_started(beamtalk_workspace)").unwrap();
        assert!(
            cowboy_pos < workspace_pos,
            "Hex deps should start before workspace: {cmd}"
        );
    }

    #[test]
    fn test_script_eval_cmd_no_hex_deps_unchanged() {
        let cmd = build_script_eval_cmd(
            "run_1",
            "/proj",
            "MyClass",
            "run",
            &[],
            &[],
            "my_pkg",
            false,
        );
        // Should only have one ensure_all_started call (for workspace)
        let count = cmd.matches("ensure_all_started").count();
        assert_eq!(
            count, 1,
            "Should only start workspace when no hex deps: {cmd}"
        );
    }

    // --- ADR 0099 Phase 2: arity-1 keyword entry + program_name ---

    #[test]
    fn test_validate_accepts_unary_selector() {
        // Unary selector → not a keyword form (false), and no error.
        assert!(!validate_class_and_selector("Greeter", "run").unwrap());
    }

    #[test]
    fn test_validate_accepts_arity1_keyword_selector() {
        // A single trailing colon is the arity-1 keyword form (true). The name is
        // not hard-coded to `main:` — any arity-1 keyword is accepted.
        assert!(validate_class_and_selector("Greeter", "main:").unwrap());
        assert!(validate_class_and_selector("Migration", "runWith:").unwrap());
    }

    #[test]
    fn test_validate_rejects_multi_keyword_selector() {
        let err = format!(
            "{:?}",
            validate_class_and_selector("Robot", "move:to:").unwrap_err()
        );
        assert!(err.contains("Invalid selector"), "got: {err}");
    }

    #[test]
    fn test_validate_rejects_interior_colon() {
        assert!(validate_class_and_selector("Robot", "foo:bar").is_err());
    }

    #[test]
    fn test_validate_rejects_uppercase_keyword_selector() {
        assert!(validate_class_and_selector("Main", "Run:").is_err());
    }

    #[test]
    fn test_script_eval_cmd_keyword_dispatch_wraps_args_as_one_list() {
        // `main:` is arity-1: the dispatch list holds exactly one element — the
        // argv List(String) — even when several args are passed.
        // Args are emitted as explicit UTF-8 byte-segment binaries:
        // "Alice" = 65,108,105,99,101  and  "Bob" = 66,111,98.
        let args = vec!["Alice".to_string(), "Bob".to_string()];
        let cmd = build_script_eval_cmd(
            "run_1",
            "/proj",
            "Greeter",
            "main:",
            &args,
            &[],
            "my_pkg",
            false,
        );
        assert!(
            cmd.contains(
                "beamtalk_script_harness:dispatch('Greeter', 'main:', \
                 [[<<65, 108, 105, 99, 101>>, <<66, 111, 98>>]], #{raw_mfa => false})"
            ),
            "Keyword entry should receive argv as one List(String): {cmd}"
        );
    }

    #[test]
    fn test_script_eval_cmd_keyword_dispatch_empty_args_is_empty_list() {
        // No args → the argv List(String) is empty, but the entry is still arity-1.
        let cmd = build_script_eval_cmd(
            "run_1",
            "/proj",
            "Greeter",
            "main:",
            &[],
            &[],
            "my_pkg",
            false,
        );
        assert!(
            cmd.contains(
                "beamtalk_script_harness:dispatch('Greeter', 'main:', [[]], #{raw_mfa => false})"
            ),
            "Empty argv should be a one-element dispatch list holding []: {cmd}"
        );
    }

    #[test]
    fn test_script_eval_cmd_encodes_args_as_utf8_bytes() {
        // Byte-segment encoding is injection-proof (quotes/backslashes are just
        // bytes) and encoding-agnostic. `a"b\c` = 97,34,98,92,99.
        let args = vec![r#"a"b\c"#.to_string()];
        let cmd = build_script_eval_cmd(
            "run_1",
            "/proj",
            "Greeter",
            "main:",
            &args,
            &[],
            "my_pkg",
            false,
        );
        assert!(
            cmd.contains("<<97, 34, 98, 92, 99>>"),
            "Arg should be emitted as raw UTF-8 bytes, not a quoted literal: {cmd}"
        );
    }

    #[test]
    fn test_script_eval_cmd_non_ascii_arg_is_utf8() {
        // "café" → UTF-8 bytes 99,97,102,195,169 (é = 0xC3 0xA9). This matches the
        // escript path's `unicode:characters_to_binary`, not a mangled Latin-1 byte.
        let args = vec!["café".to_string()];
        let cmd = build_script_eval_cmd(
            "run_1",
            "/proj",
            "Greeter",
            "main:",
            &args,
            &[],
            "my_pkg",
            false,
        );
        assert!(
            cmd.contains("<<99, 97, 102, 195, 169>>"),
            "Non-ASCII arg should be a UTF-8 byte sequence: {cmd}"
        );
    }

    #[test]
    fn test_script_eval_cmd_records_root_package_before_workspace_starts() {
        let cmd = build_script_eval_cmd(
            "run_1",
            "/proj",
            "Greeter",
            "run",
            &[],
            &[],
            "my_pkg",
            false,
        );
        let root = cmd
            .find(r#"beamtalk_package:set_root_package(<<"my_pkg">>)"#)
            .unwrap_or_else(|| panic!("root_package not recorded: {cmd}"));
        let sup = cmd.find("beamtalk_workspace_sup:start_link").unwrap();
        assert!(
            root < sup,
            "root package must precede workspace start: {cmd}"
        );
    }

    #[test]
    fn test_script_eval_cmd_seeds_program_name_env() {
        // program_name app env is seeded at boot so `Program name` returns
        // "beamtalk" under run-mode (the escript path overrides it in Phase 4).
        let cmd = build_script_eval_cmd(
            "run_1",
            "/proj",
            "Greeter",
            "run",
            &[],
            &[],
            "my_pkg",
            false,
        );
        assert!(
            cmd.contains(r#"application:set_env(beamtalk_runtime, program_name, <<"beamtalk">>)"#),
            "Run-mode boot should seed program_name: {cmd}"
        );
    }

    #[test]
    fn test_script_eval_cmd_records_node_owning_capability() {
        // node_owning is recorded as a capability at boot so `System halt:` / `Program exit:`
        // know the program owns the node (ADR 0099 §3, BT-3634). Not set on the
        // shared/persistent path, where halt is refused.
        let cmd = build_script_eval_cmd(
            "run_1",
            "/proj",
            "Greeter",
            "run",
            &[],
            &[],
            "my_pkg",
            false,
        );
        assert!(
            cmd.contains("node_owning => true"),
            "Run-mode boot should record node_owning: {cmd}"
        );
        assert!(
            !cmd.contains("set_env(beamtalk_runtime, node_owning"),
            "node_owning must not be an app env any more: {cmd}"
        );
    }
}
