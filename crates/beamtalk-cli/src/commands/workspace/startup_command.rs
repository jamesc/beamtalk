// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BEAM node command construction for workspace startup.
//!
//! Owns everything about *building* the detached BEAM node command — separate
//! from *running* it. Isolating command construction here makes the security
//! surface (env allowlist, umask, CREATE_NO_WINDOW flags) auditable and
//! testable without spawning a process.
//!
//! **DDD Context:** CLI

use beamtalk_cli::env::{BeamtalkPaths, Env};
use std::path::{Path, PathBuf};
use std::process::Command;

use crate::commands::cookie_env;

use beamtalk_cli::repl_startup::{BeamPaths, ErlSpawnDir, beam_pa_args, pa_args};

/// Build a `Command` for starting a detached BEAM workspace node.
///
/// Extracted from `start_detached_node` so the command configuration
/// (args, env vars) can be inspected in tests without spawning a process.
///
/// # Security hardening
///
/// - **Environment allowlist**: `env_clear()` prevents leaking sensitive env vars
///   (`AWS_*`, `DATABASE_URL`, `SSH_AUTH_SOCK`, etc.) to the BEAM node. With
///   `caller_env` (`beamtalk run .`, BT-5389) the node is the user's own
///   service and gets the caller's environment instead, less the variables
///   that change how it boots ([`is_node_boot_var`]). `pass_env` names single
///   variables the person asked to pass on (`--env`, BT-7373).
/// - **Cookie from a private home** (BT-5126, BT-5185): `-setcookie`,
///   `ERL_AFLAGS` and `-args_file` all expand into the emulator's argv, so the
///   node boots with its cookie read from `cookie_home` (a private directory
///   made its `HOME`) and no cookie appears in argv or the environment. See
///   `commands::cookie_env`.
/// - **Umask**: Set to 0077 on Unix so workspace files are owner-only.
/// - **setsid**: Creates a new session on Unix for proper daemon detachment.
#[allow(clippy::too_many_lines)] // BEAM node command construction is necessarily verbose
#[expect(
    clippy::too_many_arguments,
    reason = "the resolved Env and BeamtalkPaths travel as two explicit arguments (BT-6056)"
)]
pub(super) fn build_detached_node_command(
    env: &Env,
    paths: &BeamtalkPaths,
    node_name: &str,
    cookie_home: &cookie_env::CookieHome,
    beam_paths: &BeamPaths,
    extra_code_paths: &[PathBuf],
    eval_cmd: &str,
    project_root: &Path,
    caller_env: bool,
    pass_env: &[String],
) -> Command {
    let (node_flag, node_arg) = if let Some((_local, host)) = node_name.split_once('@') {
        if host.contains('.') {
            // Fully qualified hostname (e.g. host.example.com) → long names
            ("-name", node_name.to_string())
        } else {
            // Short hostname (e.g. localhost) → short names to avoid
            // "Hostname localhost is illegal" errors
            ("-sname", node_name.to_string())
        }
    } else {
        ("-sname", node_name.to_string())
    };

    // The node name; `-detached` and `-noshell` come from the builder.
    let initial_args = [node_flag.to_string(), node_arg];

    // The real `erl`, not a shim that needs `HOME` (BT-5185); cleared and
    // allowlisted environment, epmd and root pins, null stdio and the
    // platform's detach settings all come from the one builder (BT-6055).
    let mut cmd = beamtalk_process::erl::ErlCommand::detached_workspace_node(
        env,
        paths.root().ok(),
        caller_env.then_some(&is_node_boot_var as &dyn Fn(&std::ffi::OsStr) -> bool),
    );
    for name in pass_env {
        if let Some(value) = env.var_os(name) {
            cmd.env(name, value);
        }
    }

    // Add initial args, then BEAM code paths via the canonical beam_pa_args helper
    // (same ordering as the foreground REPL startup).
    cmd.args(&initial_args)
        .args(beamtalk_process::erl::HALT_FLUSH_ARGS)
        .args(beamtalk_process::erl::loopback_dist_args(env))
        .args(beam_pa_args(beam_paths));

    // Add extra code paths (e.g. package ebin from auto-compile)
    cmd.args(pa_args(extra_code_paths));

    // BT-5756: the node is spawned outside the project and moves into it
    // first thing, so an epmd it starts does not hold the project directory
    // open on Windows (`ErlSpawnDir`).
    let spawn_dir = ErlSpawnDir::for_project(env, project_root);
    cmd.arg("-eval").arg(cookie_env::restore_then(&format!(
        "{}{eval_cmd}",
        spawn_dir.enter_fragment()
    )));

    cmd.current_dir(spawn_dir.cwd());

    // Set compiler port and command binary paths (for runtime compilation and
    // building changed dependencies).
    // Preserve any user-provided BEAMTALK_COMPILER_PORT_BIN (e.g. via Nix/Homebrew
    // wrapper), falling back to auto-discovery next to the beamtalk binary.
    beamtalk_cli::compiler_port::pin_node_binaries(&mut cmd, env);

    // Last, so it replaces the HOME forwarded above (BT-5185).
    cookie_home.apply_cleared(&mut cmd);

    cmd.into_command()
}

/// Variables a node started with `caller_env` still does not inherit: they
/// decide how the node boots, which the CLI sets itself (BT-5389).
///
/// - [`beamtalk_process::erl::ERL_ARGV_ENV_VARS`] expand into the emulator's
///   argv, where a `-setcookie` or `-sname` would replace the workspace's
///   private cookie or name (BT-5126; `cookie_env`);
/// - `ERL_LIBS` and `ERL_COMPILER_OPTIONS` would put other code on the
///   node's path and change how it compiles REPL and hot-reloaded code, which
///   no other workspace sees;
/// - `ERL_ROOTDIR` picks the runtime the `erl` script starts, and
///   `ERL_INETRC` its inet configuration (`ROOTDIR`, `BINDIR`, `EMU` and
///   `PROGNAME` need no filtering: the script always sets them itself);
/// - `BEAMTALK_COOKIE_HOME` and `BEAMTALK_ORIG_*` belong to the private
///   cookie home; [`cookie_env::CookieHome::apply_cleared`] sets them.
pub(super) fn is_node_boot_var(name: &std::ffi::OsStr) -> bool {
    let Some(name) = name.to_str() else {
        return false;
    };
    // Windows environment names are case-insensitive.
    let name = if cfg!(windows) {
        std::borrow::Cow::Owned(name.to_ascii_uppercase())
    } else {
        std::borrow::Cow::Borrowed(name)
    };
    let name = name.as_ref();
    beamtalk_process::erl::ERL_ARGV_ENV_VARS.contains(&name)
        || matches!(
            name,
            "ERL_LIBS" | "ERL_COMPILER_OPTIONS" | "ERL_ROOTDIR" | "ERL_INETRC"
        )
        || name == cookie_env::COOKIE_HOME_ENV
        || name.starts_with(cookie_env::ORIG_PREFIX)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::commands::util::to_forward_slash;
    use beamtalk_cli::env::BeamtalkPaths;
    use std::ffi::OsStr;

    /// The environment these tests build their command from: this process's,
    /// as `main` would snapshot it. Tests that care about one variable add it
    /// with [`Env::with`] instead of setting it process-wide (BT-6056).
    fn process_env() -> Env {
        Env::from_process()
    }

    fn test_beam_paths(beam_dir: &Path) -> beamtalk_cli::repl_startup::BeamPaths {
        beamtalk_cli::repl_startup::BeamPaths {
            runtime_ebin: beam_dir.to_path_buf(),
            workspace_ebin: beam_dir.to_path_buf(),
            compiler_ebin: beam_dir.to_path_buf(),
            cowboy_ebin: beam_dir.to_path_buf(),
            cowlib_ebin: beam_dir.to_path_buf(),
            ranch_ebin: beam_dir.to_path_buf(),
            telemetry_ebin: beam_dir.to_path_buf(),
            telemetry_poller_ebin: beam_dir.to_path_buf(),
            stdlib_ebin: beam_dir.to_path_buf(),
            stdlib_erlang_ebin: beam_dir.to_path_buf(),
        }
    }

    /// Helper: build a test command and return its env vars and args.
    fn build_test_command(env: &Env) -> Command {
        build_test_command_with(env, false, &[])
    }

    fn build_test_command_with(env: &Env, caller_env: bool, pass_env: &[String]) -> Command {
        let tmp = std::env::temp_dir();
        let paths = test_beam_paths(&tmp.join("test_beam"));
        build_detached_node_command(
            env,
            &BeamtalkPaths::resolve(env),
            "test_node@localhost",
            &cookie_env::CookieHome::new("test-cookie").unwrap(),
            &paths,
            &[],
            "ok.",
            &tmp,
            caller_env,
            pass_env,
        )
    }

    /// BT-5756 / BT-5757 (uat repl.startup EBUSY on Windows): the node is not
    /// spawned in the project, so an epmd it starts (which keeps the spawn's
    /// cwd on Windows and outlives the node) does not hold the project
    /// directory; the node moves into the project before anything else.
    #[test]
    fn node_is_spawned_outside_the_project_and_enters_it_at_boot() {
        let env = &process_env();
        let project = tempfile::TempDir::new().unwrap();
        let beam_dir = project.path().join("beam");
        let paths = beamtalk_cli::repl_startup::beam_paths(&beam_dir);
        let cmd = build_detached_node_command(
            env,
            &BeamtalkPaths::resolve(env),
            "test_node@localhost",
            &cookie_env::CookieHome::new("test-cookie").unwrap(),
            &paths,
            &[],
            "ok.",
            project.path(),
            false,
            &[],
        );
        let cwd = cmd.get_current_dir().expect("the spawn sets a cwd");
        assert!(
            !cwd.starts_with(project.path()),
            "erl must not be spawned inside the project: {}",
            cwd.display()
        );
        assert_eq!(
            cwd.parent(),
            None,
            "spawned at a filesystem root: {}",
            cwd.display()
        );
        let eval = cmd
            .get_args()
            .skip_while(|a| *a != OsStr::new("-eval"))
            .nth(1)
            .expect("an -eval argument")
            .to_string_lossy()
            .into_owned();
        let enter = beamtalk_cli::repl_startup::ErlSpawnDir::for_project(
            &beamtalk_cli::env::Env::from_process(),
            project.path(),
        );
        assert!(
            !enter.enter_fragment().is_empty()
                && eval.contains(&format!("{}ok.", enter.enter_fragment())),
            "the node must enter the project before its startup code: {eval}"
        );
    }

    /// BT-5389 (uat J3): `beamtalk run .` starts its service in a node that
    /// sees the caller's environment (`PORT=4517 beamtalk run .`), less the
    /// variables that would change how the node boots. Any other workspace
    /// keeps the allowlist.
    #[test]
    fn caller_env_reaches_a_run_service_but_not_boot_vars() {
        // The caller's environment is a value now, not process state.
        let env = process_env()
            .with("PORT", "4517")
            .with("ERL_AFLAGS", "-setcookie leaked")
            .with("ERL_ROOTDIR", "/elsewhere/erlang")
            .with("BEAMTALK_ORIG_HOME", "set:/elsewhere");
        let service = build_test_command_with(&env, true, &[]);
        let workspace = build_test_command_with(&env, false, &[]);

        assert_eq!(env_of(&service, "PORT").as_deref(), Some("4517"));
        assert_eq!(env_of(&workspace, "PORT"), None, "the allowlist holds");
        for cmd in [&service, &workspace] {
            assert_eq!(env_of(cmd, "ERL_AFLAGS"), None, "argv flags never pass");
            assert_eq!(env_of(cmd, "ERL_ROOTDIR"), None, "nor the runtime choice");
            // The cookie home records the real HOME, not the caller's
            // `BEAMTALK_ORIG_HOME`.
            assert_ne!(
                env_of(cmd, "BEAMTALK_ORIG_HOME").as_deref(),
                Some("set:/elsewhere")
            );
            assert!(env_of(cmd, cookie_env::COOKIE_HOME_ENV).is_some());
        }
        #[cfg(unix)]
        assert_eq!(
            env_of(&service, "ERL_EPMD_ADDRESS"),
            env_of(&workspace, "ERL_EPMD_ADDRESS"),
            "the epmd pin is unchanged"
        );
    }

    /// BT-7373: `--env NAME` gives the workspace that one variable.
    #[test]
    fn only_the_variables_asked_for_reach_the_workspace() {
        let env = process_env()
            .with("SHOP_DB", "shop.db")
            .with("SHOP_TOKEN", "secret");
        let cmd = build_test_command_with(&env, false, &["SHOP_DB".to_string()]);
        assert_eq!(env_of(&cmd, "SHOP_DB").as_deref(), Some("shop.db"));
        assert_eq!(env_of(&cmd, "SHOP_TOKEN"), None);
    }

    #[test]
    fn test_build_command_clears_env_and_restores_path() {
        let env = &process_env();
        // After env_clear(), PATH should be restored from the caller's
        // environment — but only when PATH is set in the test environment
        // (minimal CI may omit it).
        if env.var("PATH").is_none() {
            return;
        }
        let cmd = build_test_command(env);
        let envs: Vec<_> = cmd.get_envs().collect();
        let has_path = envs.iter().any(|(k, _)| k == &OsStr::new("PATH"));
        assert!(has_path, "PATH must be in the env allowlist");
    }

    #[cfg(windows)]
    #[test]
    fn test_build_command_restores_windows_env_vars() {
        let env = &process_env();
        let cmd = build_test_command(env);
        let env_keys: Vec<_> = cmd
            .get_envs()
            .map(|(k, _)| k.to_string_lossy().to_string())
            .collect();
        for var in &["USERPROFILE", "SystemRoot", "COMSPEC", "PATHEXT", "APPDATA"] {
            // Only assert presence if the var exists in the current env
            if env.var(var).is_some() {
                assert!(
                    env_keys.contains(&var.to_string()),
                    "{var} must be in the env allowlist on Windows"
                );
            }
        }
    }

    #[test]
    fn test_build_command_pins_epmd_address_to_loopback_by_default() {
        let env = &process_env();
        // ADR 0091 Decision 5: the workspace node is launched with
        // ERL_EPMD_ADDRESS pinned to loopback so an epmd it starts is not exposed
        // on 0.0.0.0. When the operator pre-sets ERL_EPMD_ADDRESS (private-network
        // deployment) we pass that through instead; otherwise it defaults to
        // 127.0.0.1. Assert the var is present and, in the default case, loopback.
        let cmd = build_test_command(env);
        let epmd = cmd
            .get_envs()
            .find(|(k, _)| k == &OsStr::new("ERL_EPMD_ADDRESS"))
            .and_then(|(_, v)| v)
            .map(|v| v.to_string_lossy().into_owned());
        assert!(
            epmd.is_some(),
            "ERL_EPMD_ADDRESS must be in the env allowlist"
        );
        if env.var("ERL_EPMD_ADDRESS").is_none() {
            assert_eq!(
                epmd.as_deref(),
                Some("127.0.0.1"),
                "default ERL_EPMD_ADDRESS must be loopback"
            );
        }
    }

    #[test]
    fn test_build_command_includes_eval_arg() {
        let env = &process_env();
        let cmd = build_test_command(env);
        let args: Vec<_> = cmd.get_args().collect();
        assert!(
            args.contains(&OsStr::new("-eval")),
            "must include -eval arg"
        );
        // The home restore, then the move into the project (BT-5756), then
        // the eval command.
        let enter = beamtalk_cli::repl_startup::ErlSpawnDir::for_project(
            &beamtalk_cli::env::Env::from_process(),
            &std::env::temp_dir(),
        );
        let expected = format!(
            "beamtalk_cookie_home:restore(), {}ok.",
            enter.enter_fragment()
        );
        assert!(
            args.contains(&OsStr::new(&expected)),
            "must include the eval command, prefixed by the home restore: {args:?}"
        );
    }

    /// BT-5126 / BT-5185: no cookie in argv (not even a placeholder) or the
    /// environment; the node's home is the private cookie home.
    #[test]
    fn test_build_command_boots_from_a_private_cookie_home() {
        let env = &process_env();
        let cmd = build_test_command(env);
        assert!(
            cmd.get_args().all(|a| {
                let a = a.to_string_lossy();
                !a.contains("test-cookie") && a != "-setcookie"
            }),
            "no cookie may appear in argv"
        );
        assert!(
            cmd.get_envs()
                .all(|(_, v)| v.is_none_or(|v| v != OsStr::new("test-cookie"))),
            "the cookie must not be in the environment"
        );
        let env = |k: &str| {
            cmd.get_envs()
                .find(|(n, _)| *n == OsStr::new(k))
                .and_then(|(_, v)| v)
        };
        assert!(env(cookie_env::COOKIE_HOME_ENV).is_some());
        #[cfg(unix)]
        assert_eq!(env("HOME"), env(cookie_env::COOKIE_HOME_ENV));
    }

    // --- node_flag / node_arg selection ---

    fn build_with_node_name(env: &Env, node_name: &str) -> Command {
        let tmp = std::env::temp_dir();
        let paths = test_beam_paths(&tmp.join("test_beam"));
        build_detached_node_command(
            env,
            &BeamtalkPaths::resolve(env),
            node_name,
            &cookie_env::CookieHome::new("test-cookie").unwrap(),
            &paths,
            &[],
            "ok.",
            &tmp,
            false,
            &[],
        )
    }

    #[test]
    fn detached_node_pins_distribution_to_loopback() {
        let env = &process_env();
        let cmd = build_with_node_name(env, "plain_node");
        let args: Vec<String> = cmd
            .get_args()
            .map(|a| a.to_string_lossy().into_owned())
            .collect();
        // An operator-exported ERL_EPMD_ADDRESS deliberately opts out.
        if env.var("ERL_EPMD_ADDRESS").is_none() {
            let at = args
                .iter()
                .position(|a| a == "inet_dist_use_interface")
                .expect("inet_dist_use_interface must be set");
            assert_eq!(args[at - 1], "-kernel");
            assert_eq!(args[at + 1], "{127,0,0,1}");
        }
    }

    #[test]
    fn node_without_at_sign_uses_short_names() {
        let cmd = build_with_node_name(&process_env(), "plain_node");
        let args: Vec<_> = cmd.get_args().collect();
        assert!(args.contains(&OsStr::new("-sname")));
        assert!(!args.contains(&OsStr::new("-name")));
        assert!(args.contains(&OsStr::new("plain_node")));
    }

    #[test]
    fn node_at_short_hostname_uses_short_names() {
        // A short (non-dotted) host after `@` must still get
        // `-sname`, not `-name` ("Hostname localhost is illegal" otherwise).
        let cmd = build_with_node_name(&process_env(), "ws@localhost");
        let args: Vec<_> = cmd.get_args().collect();
        assert!(args.contains(&OsStr::new("-sname")));
        assert!(!args.contains(&OsStr::new("-name")));
        assert!(args.contains(&OsStr::new("ws@localhost")));
    }

    #[test]
    fn node_at_fully_qualified_hostname_uses_long_names() {
        let cmd = build_with_node_name(&process_env(), "ws@host.example.com");
        let args: Vec<_> = cmd.get_args().collect();
        assert!(args.contains(&OsStr::new("-name")));
        assert!(!args.contains(&OsStr::new("-sname")));
        assert!(args.contains(&OsStr::new("ws@host.example.com")));
    }

    // --- extra_code_paths ---

    #[test]
    fn extra_code_paths_are_each_appended_as_a_pa_flag() {
        let env = &process_env();
        let tmp = std::env::temp_dir();
        let paths = test_beam_paths(&tmp.join("test_beam"));
        let extra = vec![tmp.join("extra1"), tmp.join("extra2")];
        let cmd = build_detached_node_command(
            env,
            &BeamtalkPaths::resolve(env),
            "node@localhost",
            &cookie_env::CookieHome::new("test-cookie").unwrap(),
            &paths,
            &extra,
            "ok.",
            &tmp,
            false,
            &[],
        );
        let args: Vec<_> = cmd.get_args().map(|a| a.to_string_lossy()).collect();

        let extra1 = to_forward_slash(&tmp.join("extra1").to_string_lossy());
        let extra2 = to_forward_slash(&tmp.join("extra2").to_string_lossy());
        let pa_positions: Vec<usize> = args
            .iter()
            .enumerate()
            .filter(|(_, a)| a.as_ref() == "-pa")
            .map(|(i, _)| i)
            .collect();
        assert!(
            pa_positions
                .iter()
                .any(|&i| args.get(i + 1).map(AsRef::as_ref) == Some(extra1.as_str())),
            "extra1 must follow a -pa flag: {args:?}"
        );
        assert!(
            pa_positions
                .iter()
                .any(|&i| args.get(i + 1).map(AsRef::as_ref) == Some(extra2.as_str())),
            "extra2 must follow a -pa flag: {args:?}"
        );
    }

    // --- BEAMTALK_COMPILER_PORT_BIN allowlisting ---

    #[test]
    fn user_provided_compiler_port_bin_is_passed_through_verbatim() {
        let env = process_env().with("BEAMTALK_COMPILER_PORT_BIN", "/opt/custom/compiler-port");
        let cmd = build_test_command(&env);

        let value = cmd
            .get_envs()
            .find(|(k, _)| k == &OsStr::new("BEAMTALK_COMPILER_PORT_BIN"))
            .and_then(|(_, v)| v)
            .map(|v| v.to_string_lossy().into_owned());
        assert_eq!(value.as_deref(), Some("/opt/custom/compiler-port"));
    }

    // --- BEAMTALK_HOME forwarding (BT-5027) ---

    fn env_of(cmd: &Command, key: &str) -> Option<String> {
        cmd.get_envs()
            .find(|(k, _)| k == &OsStr::new(key))
            .and_then(|(_, v)| v)
            .map(|v| v.to_string_lossy().into_owned())
    }

    #[test]
    fn beamtalk_home_override_is_forwarded_to_the_detached_node() {
        // The CLI derives the workspace directory from BEAMTALK_HOME; the node
        // resolves its own `port` file through `beamtalk_platform:beamtalk_root_dir/0`,
        // which reads the same variable. If it is not forwarded the two disagree.
        let env = process_env().with("BEAMTALK_HOME", "/opt/custom/beamtalk-home");
        let cmd = build_test_command(&env);

        let expected = std::path::absolute("/opt/custom/beamtalk-home").unwrap();
        assert_eq!(env_of(&cmd, "BEAMTALK_HOME").as_deref(), expected.to_str());
    }

    #[test]
    fn unset_or_empty_beamtalk_home_hands_the_node_the_cli_resolved_root() {
        // BT-5658: with no override the node still gets the root the CLI
        // resolved (`<home>/.beamtalk`), so a node whose own home resolution
        // differs (Windows: Erlang reads `HOME`, Rust the profile folder)
        // writes its port file where the CLI waits for it. Empty is treated
        // as unset by both resolvers (conformance fixture).
        let base = Env::from_pairs([("HOME", "/the/home"), ("USERPROFILE", "/the/home")]);
        let unset = build_test_command(&base);
        let empty = build_test_command(&base.clone().with("BEAMTALK_HOME", ""));
        let expected = BeamtalkPaths::resolve(&base).root().ok().map(|p| {
            std::path::absolute(p)
                .unwrap()
                .to_string_lossy()
                .into_owned()
        });

        assert!(expected.is_some(), "test machine has a home directory");
        assert_eq!(env_of(&unset, "BEAMTALK_HOME"), expected);
        assert_eq!(env_of(&empty, "BEAMTALK_HOME"), expected);
    }
}
