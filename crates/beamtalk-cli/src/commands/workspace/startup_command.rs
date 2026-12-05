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

use std::path::{Path, PathBuf};
use std::process::{Command, Stdio};

use crate::commands::cookie_env;

use beamtalk_cli::repl_startup::{BeamPaths, ErlSpawnDir, beam_pa_args, pa_args};

#[cfg(windows)]
use std::os::windows::process::CommandExt;

#[cfg(unix)]
use std::os::unix::process::CommandExt as _;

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
///   that change how it boots ([`is_node_boot_var`]).
/// - **Cookie from a private home** (BT-5126, BT-5185): `-setcookie`,
///   `ERL_AFLAGS` and `-args_file` all expand into the emulator's argv, so the
///   node boots with its cookie read from `cookie_home` (a private directory
///   made its `HOME`) and no cookie appears in argv or the environment. See
///   `commands::cookie_env`.
/// - **Umask**: Set to 0077 on Unix so workspace files are owner-only.
/// - **setsid**: Creates a new session on Unix for proper daemon detachment.
#[allow(clippy::too_many_lines)] // BEAM node command construction is necessarily verbose
pub(super) fn build_detached_node_command(
    node_name: &str,
    cookie_home: &cookie_env::CookieHome,
    beam_paths: &BeamPaths,
    extra_code_paths: &[PathBuf],
    eval_cmd: &str,
    project_root: &Path,
    caller_env: bool,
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

    // Build the initial (non-path) args: detach flags, node name.
    let initial_args = vec![
        // On Windows, don't use -detached - it doesn't work reliably from Rust spawn
        // Instead, we'll use CREATE_NO_WINDOW flag to prevent console popup
        #[cfg(not(windows))]
        "-detached".to_string(),
        "-noshell".to_string(),
        node_flag.to_string(),
        node_arg,
    ];

    // The real `erl`, not a shim that needs `HOME` (BT-5185; `cookie_env`).
    let mut cmd = Command::new(cookie_env::erl_program());

    // Add initial args, then BEAM code paths via the canonical beam_pa_args helper
    // (same ordering as the foreground REPL startup).
    cmd.args(&initial_args)
        .args(beamtalk_workspace::loopback_dist_args())
        .args(beam_pa_args(beam_paths));

    // Add extra code paths (e.g. package ebin from auto-compile)
    cmd.args(pa_args(extra_code_paths));

    // BT-5756: the node is spawned outside the project and moves into it
    // first thing, so an epmd it starts does not hold the project directory
    // open on Windows (`ErlSpawnDir`).
    let spawn_dir = ErlSpawnDir::for_project(project_root);
    cmd.arg("-eval").arg(cookie_env::restore_then(&format!(
        "{}{eval_cmd}",
        spawn_dir.enter_fragment()
    )));

    // Security: clear inherited environment, then allowlist only required vars.
    // Prevents leaking AWS_*, DATABASE_URL, SSH_AUTH_SOCK, etc.
    cmd.env_clear();

    // BT-5389: a `run .` service is configured through its environment
    // (`PORT=8080 beamtalk run .`), as a script run is. The allowlisted
    // variables below are set again on top, to the same values. The node is
    // the project's persistent workspace, so whoever attaches to it later
    // (only the same user, with its cookie) can read these through
    // `System getEnv:`, as the service itself can.
    if caller_env {
        for (name, value) in std::env::vars_os() {
            if !is_node_boot_var(&name) {
                cmd.env(name, value);
            }
        }
    }

    // Erlang needs PATH to find epmd and other tools
    if let Ok(path) = std::env::var("PATH") {
        cmd.env("PATH", path);
    }
    // HOME is needed by epmd and Erlang's home-relative lookups
    if let Ok(home) = std::env::var("HOME") {
        cmd.env("HOME", home);
    }
    // BT-5027, BT-5658: the node writes its `port` file where the CLI waits
    // for it only if both resolve the same `~/.beamtalk`; hand it ours.
    cookie_env::pin_beamtalk_root(&mut cmd);
    // Keep Erlang distribution off untrusted networks by default (ADR 0091
    // Decision 5) — see `beamtalk_workspace::pin_epmd_loopback`'s doc
    // comment for the full rationale, shared with
    // `beamtalk-desktop-broker`'s own front-spawn env (`spawn::build_env`).
    // epmd is a persistent per-user daemon, so this only governs an epmd
    // this node starts; a pre-existing promiscuous epmd is caught
    // separately by the launcher's preflight check
    // (`epmd::check_epmd_loopback`).
    beamtalk_workspace::pin_epmd_loopback(&mut cmd);
    // Locale settings for proper string handling
    for var in &["LANG", "LC_ALL"] {
        if let Ok(val) = std::env::var(var) {
            cmd.env(var, val);
        }
    }
    // ADR 0146 (BT-4535): the test-build check in
    // `beamtalk_actor_state:commit/2`, which the project's own test tooling
    // switches on; not sensitive, and a no-op unless set.
    if let Ok(check) = std::env::var("BEAMTALK_CHECK_NLR_COMMIT") {
        cmd.env("BEAMTALK_CHECK_NLR_COMMIT", check);
    }
    // Terminal type (for erl console compatibility)
    if let Ok(term) = std::env::var("TERM") {
        cmd.env("TERM", term);
    }
    // Temp directory (used by Erlang's file module and System.getEnv:)
    for var in &["TMPDIR", "TEMP", "TMP"] {
        if let Ok(val) = std::env::var(var) {
            cmd.env(var, val);
        }
    }
    // Windows-specific system variables required for reliable BEAM startup.
    // USERPROFILE is the Windows equivalent of HOME; SystemRoot, COMSPEC, PATHEXT,
    // and APPDATA are needed by Erlang and child processes on Windows.
    #[cfg(windows)]
    for var in &["USERPROFILE", "SystemRoot", "COMSPEC", "PATHEXT", "APPDATA"] {
        if let Ok(val) = std::env::var(var) {
            cmd.env(var, val);
        }
    }

    cmd.current_dir(spawn_dir.cwd())
        .stdin(Stdio::null())
        .stdout(Stdio::null())
        .stderr(Stdio::null());

    // On Windows, set process creation flags to properly detach
    // CREATE_NO_WINDOW (0x0800_0000) prevents console window popup without -detached
    // CREATE_NEW_PROCESS_GROUP (0x0000_0200) allows the process to run independently
    #[cfg(windows)]
    {
        const CREATE_NO_WINDOW: u32 = 0x0800_0000;
        const CREATE_NEW_PROCESS_GROUP: u32 = 0x0000_0200;
        cmd.creation_flags(CREATE_NO_WINDOW | CREATE_NEW_PROCESS_GROUP);
    }

    // Security: set umask and create new session for proper daemon behavior
    #[cfg(unix)]
    {
        // Computed here, in the parent: listing `/dev/fd` allocates, which
        // the forked child must not do.
        let highest_fd = highest_open_fd();
        // SAFETY: setsid(), umask() and fcntl() are async-signal-safe per
        // POSIX, and getrlimit() is a plain system call that does not
        // allocate. They are safe to call in pre_exec (between fork and exec).
        unsafe {
            cmd.pre_exec(move || {
                // Restrictive umask: workspace files are owner-only (0077)
                libc::umask(0o077);
                // New session: fully detach from controlling terminal.
                // Note: -detached already calls setsid() internally; this is
                // harmless (returns EPERM) but we need pre_exec for umask anyway.
                libc::setsid();
                // BT-5739: the node outlives this CLI, so it must not keep
                // any descriptor the CLI inherited from its caller.
                mark_inherited_fds_cloexec(highest_fd);
                Ok(())
            });
        }
    }

    // Set compiler port binary path (for runtime compilation support).
    // Preserve any user-provided BEAMTALK_COMPILER_PORT_BIN (e.g. via Nix/Homebrew
    // wrapper), falling back to auto-discovery next to the beamtalk binary.
    if let Some(compiler_port) = beamtalk_cli::compiler_port::compiler_port_binary() {
        cmd.env(
            beamtalk_cli::compiler_port::COMPILER_PORT_BIN_ENV,
            compiler_port,
        );
    }

    // Last, so it replaces the HOME forwarded above (BT-5185).
    cookie_home.apply_cleared(&mut cmd);

    cmd
}

/// Descriptor numbers [`mark_inherited_fds_cloexec`] checks at least, in
/// the child, whatever the parent saw: up to the descriptor limit, capped.
#[cfg(unix)]
const FD_SCAN_CAP: libc::c_int = 65_536;

/// The highest file descriptor open in this process when the command is
/// built, so an inherited descriptor above [`FD_SCAN_CAP`] is still marked.
///
/// Reads the live descriptor table (`/proc/self/fd` on Linux, `/dev/fd`
/// elsewhere; on macOS `/dev/fd` is the live fdescfs). Returns 2 when the
/// listing cannot be read or shows nothing above stderr (a static devfs
/// `/dev/fd` lists only 0-2); the child's own limit-based bound covers that.
#[cfg(unix)]
fn highest_open_fd() -> libc::c_int {
    let dir = if cfg!(target_os = "linux") {
        "/proc/self/fd"
    } else {
        "/dev/fd"
    };
    std::fs::read_dir(dir)
        .ok()
        .and_then(|entries| {
            entries
                .filter_map(|e| e.ok()?.file_name().to_str()?.parse::<libc::c_int>().ok())
                .max()
        })
        .unwrap_or(2)
}

/// The soft `RLIMIT_NOFILE`, capped at [`FD_SCAN_CAP`]: no descriptor can be
/// opened at or above the soft limit, so this bounds any descriptor another
/// thread opened after [`highest_open_fd`] ran. Called in the forked child:
/// `getrlimit` is a plain system call and does not allocate.
#[cfg(unix)]
fn fd_limit_in_child() -> libc::c_int {
    let mut lim = libc::rlimit {
        rlim_cur: 0,
        rlim_max: 0,
    };
    // SAFETY: getrlimit writes only to `lim`, which is a valid rlimit.
    if unsafe { libc::getrlimit(libc::RLIMIT_NOFILE, &raw mut lim) } != 0 {
        return FD_SCAN_CAP;
    }
    libc::c_int::try_from(lim.rlim_cur).map_or(FD_SCAN_CAP, |n| n.min(FD_SCAN_CAP))
}

/// Mark every descriptor from 3 up close-on-exec, so the detached node starts
/// with only stdin, stdout and stderr (BT-5739). The bound is the larger of
/// `highest_fd` (what the parent saw open) and [`fd_limit_in_child`], taken
/// in the child after the fork, so a pipe another thread opened in between,
/// not yet close-on-exec, is covered too.
///
/// A descriptor this CLI inherited without `FD_CLOEXEC` would otherwise stay
/// open in the node for its whole life. The case that hung macOS CI: the
/// caller's `Command::output()` stdout pipe. On macOS Rust's std creates a
/// pipe with `pipe()` and sets `FD_CLOEXEC` in a second call, so another
/// thread's concurrent spawn can inherit the write end. When that spawn is
/// `workspace create --background`, the node held the write end and the
/// caller's `output()` never saw EOF until the node stopped.
///
/// Marks the descriptors rather than closing them: std's exec-error pipe
/// (already close-on-exec) must stay usable if the exec fails. Runs in the
/// forked child, so it calls only `getrlimit` and `fcntl`, neither of which
/// allocates or takes a lock; on a
/// descriptor that is not open `fcntl` fails with `EBADF`, which is ignored.
#[cfg(unix)]
fn mark_inherited_fds_cloexec(highest_fd: libc::c_int) {
    for fd in 3..=highest_fd.max(fd_limit_in_child() - 1) {
        // SAFETY: fcntl on any integer is defined; an unopened fd is EBADF.
        unsafe {
            let flags = libc::fcntl(fd, libc::F_GETFD);
            if flags >= 0 && flags & libc::FD_CLOEXEC == 0 {
                libc::fcntl(fd, libc::F_SETFD, flags | libc::FD_CLOEXEC);
            }
        }
    }
}

/// Variables a node started with `caller_env` still does not inherit: they
/// decide how the node boots, which the CLI sets itself (BT-5389).
///
/// - [`beamtalk_workspace::ERL_ARGV_ENV_VARS`] expand into the emulator's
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
    beamtalk_workspace::ERL_ARGV_ENV_VARS.contains(&name)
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
    use crate::commands::test_support::BeamtalkHomeOverride;
    use crate::commands::util::to_forward_slash;
    use std::ffi::OsStr;

    /// Helper: build a test command and return its env vars and args.
    fn build_test_command() -> Command {
        build_test_command_with(false)
    }

    fn build_test_command_with(caller_env: bool) -> Command {
        let tmp = std::env::temp_dir();
        let beam_dir = tmp.join("test_beam");
        let paths = beamtalk_cli::repl_startup::BeamPaths {
            runtime_ebin: beam_dir.clone(),
            workspace_ebin: beam_dir.clone(),
            compiler_ebin: beam_dir.clone(),
            cowboy_ebin: beam_dir.clone(),
            cowlib_ebin: beam_dir.clone(),
            ranch_ebin: beam_dir.clone(),
            telemetry_ebin: beam_dir.clone(),
            telemetry_poller_ebin: beam_dir.clone(),
            stdlib_ebin: beam_dir.clone(),
            stdlib_erlang_ebin: beam_dir.clone(),
        };
        build_detached_node_command(
            "test_node@localhost",
            &cookie_env::CookieHome::new("test-cookie").unwrap(),
            &paths,
            &[],
            "ok.",
            &tmp,
            caller_env,
        )
    }

    /// BT-5756 / BT-5757 (uat repl.startup EBUSY on Windows): the node is not
    /// spawned in the project, so an epmd it starts (which keeps the spawn's
    /// cwd on Windows and outlives the node) does not hold the project
    /// directory; the node moves into the project before anything else.
    #[test]
    fn node_is_spawned_outside_the_project_and_enters_it_at_boot() {
        let project = tempfile::TempDir::new().unwrap();
        let beam_dir = project.path().join("beam");
        let paths = beamtalk_cli::repl_startup::beam_paths(&beam_dir);
        let cmd = build_detached_node_command(
            "test_node@localhost",
            &cookie_env::CookieHome::new("test-cookie").unwrap(),
            &paths,
            &[],
            "ok.",
            project.path(),
            false,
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
        let enter = beamtalk_cli::repl_startup::ErlSpawnDir::for_project(project.path());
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
    #[serial_test::serial(env_var)]
    fn caller_env_reaches_a_run_service_but_not_boot_vars() {
        // SAFETY: serialized via #[serial(env_var)]; removed before returning.
        unsafe {
            std::env::set_var("PORT", "4517");
            std::env::set_var("ERL_AFLAGS", "-setcookie leaked");
            std::env::set_var("ERL_ROOTDIR", "/elsewhere/erlang");
            std::env::set_var("BEAMTALK_ORIG_HOME", "set:/elsewhere");
        }
        let service = build_test_command_with(true);
        let workspace = build_test_command_with(false);
        // SAFETY: see above.
        unsafe {
            std::env::remove_var("PORT");
            std::env::remove_var("ERL_AFLAGS");
            std::env::remove_var("ERL_ROOTDIR");
            std::env::remove_var("BEAMTALK_ORIG_HOME");
        }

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

    #[test]
    fn test_build_command_clears_env_and_restores_path() {
        // After env_clear(), PATH should be restored from current process — but
        // only when PATH is set in the test environment (minimal CI may omit it).
        if std::env::var("PATH").is_err() {
            return;
        }
        let cmd = build_test_command();
        let envs: Vec<_> = cmd.get_envs().collect();
        let has_path = envs.iter().any(|(k, _)| k == &OsStr::new("PATH"));
        assert!(has_path, "PATH must be in the env allowlist");
    }

    #[cfg(windows)]
    #[test]
    fn test_build_command_restores_windows_env_vars() {
        let cmd = build_test_command();
        let env_keys: Vec<_> = cmd
            .get_envs()
            .map(|(k, _)| k.to_string_lossy().to_string())
            .collect();
        for var in &["USERPROFILE", "SystemRoot", "COMSPEC", "PATHEXT", "APPDATA"] {
            // Only assert presence if the var exists in the current env
            if std::env::var(var).is_ok() {
                assert!(
                    env_keys.contains(&var.to_string()),
                    "{var} must be in the env allowlist on Windows"
                );
            }
        }
    }

    #[test]
    fn test_build_command_pins_epmd_address_to_loopback_by_default() {
        // ADR 0091 Decision 5: the workspace node is launched with
        // ERL_EPMD_ADDRESS pinned to loopback so an epmd it starts is not exposed
        // on 0.0.0.0. When the operator pre-sets ERL_EPMD_ADDRESS (private-network
        // deployment) we pass that through instead; otherwise it defaults to
        // 127.0.0.1. Assert the var is present and, in the default case, loopback.
        let cmd = build_test_command();
        let epmd = cmd
            .get_envs()
            .find(|(k, _)| k == &OsStr::new("ERL_EPMD_ADDRESS"))
            .and_then(|(_, v)| v)
            .map(|v| v.to_string_lossy().into_owned());
        assert!(
            epmd.is_some(),
            "ERL_EPMD_ADDRESS must be in the env allowlist"
        );
        if std::env::var("ERL_EPMD_ADDRESS").is_err() {
            assert_eq!(
                epmd.as_deref(),
                Some("127.0.0.1"),
                "default ERL_EPMD_ADDRESS must be loopback"
            );
        }
    }

    #[test]
    fn test_build_command_includes_eval_arg() {
        let cmd = build_test_command();
        let args: Vec<_> = cmd.get_args().collect();
        assert!(
            args.contains(&OsStr::new("-eval")),
            "must include -eval arg"
        );
        // The home restore, then the move into the project (BT-5756), then
        // the eval command.
        let enter = beamtalk_cli::repl_startup::ErlSpawnDir::for_project(&std::env::temp_dir());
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
        let cmd = build_test_command();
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

    fn build_with_node_name(node_name: &str) -> Command {
        let tmp = std::env::temp_dir();
        let beam_dir = tmp.join("test_beam");
        let paths = beamtalk_cli::repl_startup::BeamPaths {
            runtime_ebin: beam_dir.clone(),
            workspace_ebin: beam_dir.clone(),
            compiler_ebin: beam_dir.clone(),
            cowboy_ebin: beam_dir.clone(),
            cowlib_ebin: beam_dir.clone(),
            ranch_ebin: beam_dir.clone(),
            telemetry_ebin: beam_dir.clone(),
            telemetry_poller_ebin: beam_dir.clone(),
            stdlib_ebin: beam_dir.clone(),
            stdlib_erlang_ebin: beam_dir,
        };
        build_detached_node_command(
            node_name,
            &cookie_env::CookieHome::new("test-cookie").unwrap(),
            &paths,
            &[],
            "ok.",
            &tmp,
            false,
        )
    }

    #[test]
    fn detached_node_pins_distribution_to_loopback() {
        let cmd = build_with_node_name("plain_node");
        let args: Vec<String> = cmd
            .get_args()
            .map(|a| a.to_string_lossy().into_owned())
            .collect();
        // An operator-exported ERL_EPMD_ADDRESS deliberately opts out.
        if std::env::var("ERL_EPMD_ADDRESS").is_err() {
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
        let cmd = build_with_node_name("plain_node");
        let args: Vec<_> = cmd.get_args().collect();
        assert!(args.contains(&OsStr::new("-sname")));
        assert!(!args.contains(&OsStr::new("-name")));
        assert!(args.contains(&OsStr::new("plain_node")));
    }

    #[test]
    fn node_at_short_hostname_uses_short_names() {
        // A short (non-dotted) host after `@` must still get
        // `-sname`, not `-name` ("Hostname localhost is illegal" otherwise).
        let cmd = build_with_node_name("ws@localhost");
        let args: Vec<_> = cmd.get_args().collect();
        assert!(args.contains(&OsStr::new("-sname")));
        assert!(!args.contains(&OsStr::new("-name")));
        assert!(args.contains(&OsStr::new("ws@localhost")));
    }

    #[test]
    fn node_at_fully_qualified_hostname_uses_long_names() {
        let cmd = build_with_node_name("ws@host.example.com");
        let args: Vec<_> = cmd.get_args().collect();
        assert!(args.contains(&OsStr::new("-name")));
        assert!(!args.contains(&OsStr::new("-sname")));
        assert!(args.contains(&OsStr::new("ws@host.example.com")));
    }

    // --- extra_code_paths ---

    #[test]
    fn extra_code_paths_are_each_appended_as_a_pa_flag() {
        let tmp = std::env::temp_dir();
        let beam_dir = tmp.join("test_beam");
        let paths = beamtalk_cli::repl_startup::BeamPaths {
            runtime_ebin: beam_dir.clone(),
            workspace_ebin: beam_dir.clone(),
            compiler_ebin: beam_dir.clone(),
            cowboy_ebin: beam_dir.clone(),
            cowlib_ebin: beam_dir.clone(),
            ranch_ebin: beam_dir.clone(),
            telemetry_ebin: beam_dir.clone(),
            telemetry_poller_ebin: beam_dir.clone(),
            stdlib_ebin: beam_dir.clone(),
            stdlib_erlang_ebin: beam_dir,
        };
        let extra = vec![tmp.join("extra1"), tmp.join("extra2")];
        let cmd = build_detached_node_command(
            "node@localhost",
            &cookie_env::CookieHome::new("test-cookie").unwrap(),
            &paths,
            &extra,
            "ok.",
            &tmp,
            false,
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
    #[serial_test::serial(env_var)]
    fn user_provided_compiler_port_bin_is_passed_through_verbatim() {
        // SAFETY: serialized via #[serial(env_var)]; removed before returning.
        unsafe { std::env::set_var("BEAMTALK_COMPILER_PORT_BIN", "/opt/custom/compiler-port") };
        let cmd = build_test_command();
        // SAFETY: see above.
        unsafe { std::env::remove_var("BEAMTALK_COMPILER_PORT_BIN") };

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
    #[serial_test::serial(env_var)]
    fn beamtalk_home_override_is_forwarded_to_the_detached_node() {
        // The CLI derives the workspace directory from BEAMTALK_HOME; the node
        // resolves its own `port` file through `beamtalk_platform:beamtalk_root_dir/0`,
        // which reads the same variable. If it is not forwarded the two disagree.
        // BT-5272: through `BeamtalkHomeOverride`, never a bare `set_var`, which
        // strips the variable from every concurrent `real_home_guard` holder.
        let cmd = {
            let _home = BeamtalkHomeOverride::new(Path::new("/opt/custom/beamtalk-home"));
            build_test_command()
        };

        let expected = std::path::absolute("/opt/custom/beamtalk-home").unwrap();
        assert_eq!(env_of(&cmd, "BEAMTALK_HOME").as_deref(), expected.to_str());
    }

    #[test]
    #[serial_test::serial(env_var)]
    fn unset_or_empty_beamtalk_home_hands_the_node_the_cli_resolved_root() {
        // BT-5658: with no override the node still gets the root the CLI
        // resolved (`<home>/.beamtalk`), so a node whose own home resolution
        // differs (Windows: Erlang reads `HOME`, Rust the profile folder)
        // writes its port file where the CLI waits for it. Empty is treated
        // as unset by both resolvers (conformance fixture). See the note
        // above on why this goes through `BeamtalkHomeOverride` (BT-5272).
        let (unset, expected) = {
            let _home = BeamtalkHomeOverride::with_value(None);
            (
                build_test_command(),
                beamtalk_env::beamtalk_root_dir().map(|p| {
                    std::path::absolute(p)
                        .unwrap()
                        .to_string_lossy()
                        .into_owned()
                }),
            )
        };
        let empty = {
            let _home = BeamtalkHomeOverride::with_value(Some(std::ffi::OsStr::new("")));
            build_test_command()
        };

        assert!(expected.is_some(), "test machine has a home directory");
        assert_eq!(env_of(&unset, "BEAMTALK_HOME"), expected);
        assert_eq!(env_of(&empty, "BEAMTALK_HOME"), expected);
    }
}
