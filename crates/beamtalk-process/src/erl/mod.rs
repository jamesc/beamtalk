// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! The one builder for every `erl` command line this tooling starts
//! (BT-6055).
//!
//! Each site that starts a BEAM node used to decide for itself how to find
//! the program, which environment to pass, whether epmd is pinned to
//! loopback, whether to detach, and what to do with stdio. [`ErlCommand`]
//! owns those decisions, and each need is a named constructor, so no site
//! sets the underlying flags itself:
//!
//! | Constructor | Need |
//! |---|---|
//! | [`ErlCommand::probe`] | a short-lived `erl` run (`PATH`'s `erl`), epmd pinned |
//! | [`ErlCommand::eval_probe`] | a probe that evaluates one expression and halts |
//! | [`ErlCommand::program`] | a short-lived `erl` that runs the user's own code (`run`, `test`), with the install's `beamtalk-exec` pinned |
//! | [`ErlCommand::node`] | a node booted with a private cookie home (the real `erl`) |
//! | [`ErlCommand::detached_workspace_node`] | the detached workspace node |
//! | [`ErlCommand::build_worker`] | the `beamtalk_build_worker` node |
//!
//! `Command::new("erl")` anywhere else is a banned pattern
//! (`scripts/ci/lint-banned-patterns.sh`, id `bare-erl-command`), which
//! replaces the grep-based `erl_spawn_lint` test: that lint saw only
//! `beamtalk-cli`, this builder is reachable from every crate.
//!
//! The private cookie home itself (`CookieHome`, its `HOME` swap and restore)
//! stays in `beamtalk-cli`'s `cookie_env`: cookie generation and storage are
//! unchanged, and only the CLI starts nodes with one. It is applied to the
//! command this builder returns.
//!
//! **DDD Context:** Shared Infrastructure

pub mod epmd_pin;
pub mod program;
mod stdin;

use std::ffi::OsStr;
use std::ops::{Deref, DerefMut};
use std::path::Path;
use std::process::{Command, Stdio};

pub use beamtalk_env::Env;
pub use epmd_pin::{
    CRASH_DUMP_SECONDS_VAR, DEFAULT_EPMD_ADDRESS, DEFAULT_EPMD_PORT, EPMD_ADDRESS_VAR,
    EPMD_PORT_ENV_VAR, ERL_ARGV_ENV_VARS, disable_crash_dump, loopback_dist_args,
    loopback_dist_for, loopback_interface_for, parse_epmd_port, pin_epmd_loopback,
    resolve_epmd_address,
};
pub use program::{
    erl_behind_shim, erl_program, find_on_path, small_script, spawn_failure, spawn_failure_message,
    which,
};
pub use stdin::{
    END_NULL_STDIN_FRAGMENT, PROBE_STDIN_CMD, STDIN_REDIRECTED_ENV, mark_redirected_stdin,
    null_stdin,
};

#[cfg(windows)]
use std::os::windows::process::CommandExt as _;

#[cfg(unix)]
use std::os::unix::process::CommandExt as _;

/// A `Command` for `erl`, configured for one named need. Dereferences to
/// [`Command`], so a site adds its own arguments, working directory and
/// stdio; [`ErlCommand::into_command`] hands over the `Command` (for
/// `tokio::process::Command::from`, or the spawn gate).
#[derive(Debug)]
pub struct ErlCommand {
    cmd: Command,
}

impl Deref for ErlCommand {
    type Target = Command;
    fn deref(&self) -> &Command {
        &self.cmd
    }
}

impl DerefMut for ErlCommand {
    fn deref_mut(&mut self) -> &mut Command {
        &mut self.cmd
    }
}

impl ErlCommand {
    /// A short-lived `erl` run: `erl` from `PATH`, the caller's environment,
    /// and epmd pinned to loopback with no crash dump ([`pin_epmd_loopback`]).
    /// A node that never starts distribution ignores the pin, so every
    /// `erl` takes it rather than telling named spawns from unnamed ones.
    /// Like every `erl` here it takes OS text as UTF-8 ([`UTF8_NAMES_ARG`])
    /// and writes UTF-8 ([`UTF8_STDIO_ARGS`]); print a path with `~ts`.
    #[must_use]
    pub fn probe(env: &Env) -> Self {
        let mut cmd = Command::new("erl");
        pin_utf8_text(&mut cmd);
        pin_epmd_loopback(&mut cmd, env);
        Self { cmd }
    }

    /// A [`probe`](Self::probe) that runs the user's own Beamtalk code
    /// (`beamtalk run` script mode, `beamtalk test`): the same command, plus
    /// the install's `beamtalk-exec` ([`pin_exec_helper`], BT-6159), without
    /// which `Subprocess open:` cannot start a program.
    #[must_use]
    pub fn program(env: &Env) -> Self {
        let mut erl = Self::probe(env);
        pin_exec_helper(&mut erl.cmd, env);
        erl
    }

    /// A [`probe`](Self::probe) that evaluates `eval` and exits:
    /// `-noshell -noinput -boot no_dot_erlang -eval <eval>`.
    #[must_use]
    pub fn eval_probe(env: &Env, eval: impl AsRef<OsStr>) -> Self {
        let mut erl = Self::probe(env);
        erl.cmd
            .args(["-noshell", "-noinput", "-boot", "no_dot_erlang", "-eval"])
            .arg(eval);
        erl
    }

    /// A node booted with a private cookie home: the real `erl` launcher
    /// ([`erl_program`], which needs no `HOME`), epmd pinned, and this
    /// process's `~/.beamtalk` root handed over as `BEAMTALK_HOME`
    /// ([`pin_beamtalk_root_to`]).
    #[must_use]
    pub fn node(env: &Env, beamtalk_root: Option<&Path>) -> Self {
        let mut cmd = Command::new(erl_program(env));
        pin_epmd_loopback(&mut cmd, env);
        pin_beamtalk_root_to(&mut cmd, beamtalk_root);
        pin_exec_helper(&mut cmd, env);
        pin_utf8_text(&mut cmd);
        Self { cmd }
    }

    /// The detached workspace node: the real `erl` with `-detached`
    /// (Unix; Windows uses creation flags instead) and `-noshell`, a cleared
    /// environment holding only the allowlist below, epmd and the root
    /// pinned, null stdio, and the platform's detach settings. The caller
    /// adds the node name, code paths and `-eval`, then applies the cookie
    /// home last (it replaces the `HOME` forwarded here).
    ///
    /// With `inherit_caller_env` (`beamtalk run .`, BT-5389) the node is the
    /// user's own service and gets the caller's environment too, less every
    /// variable for which the filter returns `true` (those decide how the
    /// node boots).
    ///
    /// Security: `env_clear()` keeps `AWS_*`, `DATABASE_URL`,
    /// `SSH_AUTH_SOCK` and the like out of the node. Unix: umask 0077 so
    /// workspace files are owner-only, a new session, and every inherited
    /// descriptor above stderr close-on-exec (BT-5739).
    #[must_use]
    pub fn detached_workspace_node(
        env: &Env,
        beamtalk_root: Option<&Path>,
        inherit_caller_env: Option<&dyn Fn(&OsStr) -> bool>,
    ) -> Self {
        // On Windows, `-detached` does not work reliably from a Rust spawn;
        // `CREATE_NO_WINDOW` below keeps a console from popping up instead.
        // `-noshell` comes last: `-detached` alone leaves a node whose first
        // read of stdin ends its `user` process (BT-7008).
        let mut cmd = Command::new(erl_program(env));
        #[cfg(not(windows))]
        cmd.arg("-detached");
        cmd.arg("-noshell");
        cmd.env_clear();
        if let Some(is_boot_var) = inherit_caller_env {
            for (name, value) in env.vars_os() {
                if !is_boot_var(name) {
                    cmd.env(name, value);
                }
            }
        }
        // The variables below are set again on top, to the same values.
        // Erlang needs PATH to find epmd and other tools.
        forward_var(&mut cmd, env, "PATH");
        // HOME is needed by epmd and Erlang's home-relative lookups.
        forward_var(&mut cmd, env, "HOME");
        // BT-5027, BT-5658: the node writes its `port` file where the CLI
        // waits for it only if both resolve the same `~/.beamtalk`.
        pin_beamtalk_root_to(&mut cmd, beamtalk_root);
        // After `env_clear()`, which would wipe the pin. epmd is a
        // per-user daemon, so this only governs an epmd this node starts.
        pin_epmd_loopback(&mut cmd, env);
        // After `env_clear()`, which would wipe the pin (BT-6159).
        pin_exec_helper(&mut cmd, env);
        pin_utf8_text(&mut cmd);
        // Locale settings for proper string handling.
        for var in ["LANG", "LC_ALL"] {
            forward_var(&mut cmd, env, var);
        }
        // The time zone the caller chose, for `DateTime toLocal` (BT-7267).
        forward_var(&mut cmd, env, "TZ");
        // Terminal type (for erl console compatibility).
        forward_var(&mut cmd, env, "TERM");
        // Temp directory (used by Erlang's file module and System.getEnv:).
        for var in ["TMPDIR", "TEMP", "TMP"] {
            forward_var(&mut cmd, env, var);
        }
        // The workspace checks `min-beamtalk` on every project load (BT-6837).
        forward_var(&mut cmd, env, beamtalk_env::ALLOW_OLDER_TOOLCHAIN_ENV);
        // Windows system variables required for reliable BEAM startup.
        // USERPROFILE is the Windows equivalent of HOME; SystemRoot, COMSPEC,
        // PATHEXT and APPDATA are needed by Erlang and its child processes.
        #[cfg(windows)]
        for var in ["USERPROFILE", "SystemRoot", "COMSPEC", "PATHEXT", "APPDATA"] {
            forward_var(&mut cmd, env, var);
        }
        // An actor of the project may read stdin (BT-7008).
        null_stdin(&mut cmd);
        cmd.stdout(Stdio::null()).stderr(Stdio::null());
        detach(&mut cmd);
        Self { cmd }
    }

    /// The `beamtalk_build_worker` node: `-noshell -mode minimal -boot
    /// no_dot_erlang`, the default logger redirected to stderr
    /// (`logger_stderr` is the `-kernel logger` value; without it logger
    /// output mixes into the compilation protocol on stdout), the given
    /// `-pa` arguments, and `-s beamtalk_build_worker main`. Runs in the
    /// temp directory with piped stdio, which the caller drives.
    #[must_use]
    pub fn build_worker(env: &Env, logger_stderr: &str, pa_args: &[String]) -> Self {
        let mut erl = Self::probe(env);
        erl.cmd
            .args(["-noshell", "-mode", "minimal", "-boot", "no_dot_erlang"])
            .args(["-kernel", "logger", logger_stderr])
            .args(pa_args)
            .args(["-s", "beamtalk_build_worker", "main"])
            .current_dir(std::env::temp_dir())
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .stderr(Stdio::piped());
        erl
    }

    /// The configured `Command`.
    #[must_use]
    pub fn into_command(self) -> Command {
        self.cmd
    }
}

impl From<ErlCommand> for Command {
    fn from(erl: ErlCommand) -> Self {
        erl.cmd
    }
}

/// Pass `env`'s `name` to `cmd` when it is set.
fn forward_var(cmd: &mut Command, env: &Env, name: &str) {
    if let Some(value) = env.var_os(name) {
        cmd.env(name, value);
    }
}

/// The kernel parameters that make a node's `standard_io` a UTF-8 device from
/// boot (OTP 26+; BT-6585). Without them `standard_io` is `latin1` whenever it
/// is not a terminal (a pipe, a file, `-noshell`), and Unicode text such as
/// `café` is written as the single byte `0xE9` and read back as bytes. Set once
/// here, not per write. `erl` keeps the first of a repeated `-kernel` parameter.
pub const UTF8_STDIO_ARGS: [&str; 3] = ["-kernel", "standard_io_encoding", "unicode"];

/// The emulator flag that makes a node take the operating system's text
/// (program arguments, environment variables, file names) as UTF-8 whatever
/// the locale (BT-6926). Without it Erlang follows the locale, and with none
/// (a container, cron, ssh) it takes each byte for a Latin-1 character, so the
/// argument `café` arrives as `cafÃ©`. `-eval` text is an argument too: write
/// non-ASCII text in it as `<<"…"/utf8>>`, since a plain `<<"…">>` cuts each
/// character to a byte. On macOS and Windows it is Erlang's
/// default, so there it changes nothing.
pub const UTF8_NAMES_ARG: &str = "+fnu";

/// Boot a node whose text is UTF-8: [`UTF8_NAMES_ARG`] and [`UTF8_STDIO_ARGS`].
fn pin_utf8_text(cmd: &mut Command) {
    cmd.arg(UTF8_NAMES_ARG).args(UTF8_STDIO_ARGS);
}

/// [`UTF8_NAMES_ARG`] and [`UTF8_STDIO_ARGS`] as command-line text, for the
/// starts this builder does not make: a release's `vm.args` and launcher
/// scripts, and an escript's emulator arguments.
#[must_use]
pub fn utf8_boot_flags() -> String {
    format!("{UTF8_NAMES_ARG} {}", UTF8_STDIO_ARGS.join(" "))
}

/// Flags that limit how long (ms) a node's final `halt` may spend flushing
/// output to its ports. Without a limit it waits for ever when a child process
/// stopped reading its stdin with output still queued for it: every
/// application has stopped, but the node never exits (BT-6894, BT-6907). By
/// then every application has saved its state, so only that output is lost: it
/// is dropped, and the node's exit status is then 255.
pub const HALT_FLUSH_ARGS: [&str; 2] = ["+zhft", "5000"];

/// Environment variable naming the `beamtalk-exec` helper
/// (`beamtalk_exec_port:find_exec_binary/0` reads it after a release's own).
pub const EXEC_PORT_BIN_ENV: &str = "BEAMTALK_EXEC_PORT_BIN";

/// Hand a node the `beamtalk-exec` helper of this install (BT-6159).
///
/// `Subprocess open:` starts every program through that helper. A node that
/// is not told where it is falls back to a Cargo project root and then
/// `PATH`, and neither is reliable for an installed toolchain: a workspace
/// node gets a cleared environment (BT-5389), and `PATH` need not hold the
/// install's `bin/`. So the node gets the absolute path of the helper beside
/// the running `beamtalk` executable, the same rule as the compiler port
/// binary. An operator's own `BEAMTALK_EXEC_PORT_BIN` wins and is passed on
/// as given. With neither (a dev tree), nothing is set and the node's own
/// lookup applies.
///
/// Call it after any `env_clear()`.
pub fn pin_exec_helper(cmd: &mut Command, env: &Env) {
    if let Some(helper) = exec_helper(env) {
        cmd.env(EXEC_PORT_BIN_ENV, helper);
    }
}

/// The `beamtalk-exec` of this install, by the rule of [`pin_exec_helper`].
#[must_use]
pub(crate) fn exec_helper(env: &Env) -> Option<std::path::PathBuf> {
    exec_helper_for(env, std::env::current_exe().ok().as_deref())
}

/// The helper to pin: `env`'s override, else the one beside `current_exe`.
fn exec_helper_for(env: &Env, current_exe: Option<&Path>) -> Option<std::path::PathBuf> {
    if let Some(over) = env.var_os(EXEC_PORT_BIN_ENV).filter(|v| !v.is_empty()) {
        return Some(over.into());
    }
    beamtalk_env::binary_in(current_exe?.parent()?, "beamtalk-exec")
}

/// Hand a node the `~/.beamtalk` root the CLI resolved, as `BEAMTALK_HOME`
/// (BT-5658).
///
/// The node writes workspace state (`port`, `metadata.json`,
/// `workspace.log`, the changelog) under `beamtalk_platform:beamtalk_root_dir/0`
/// and the CLI reads it under `beamtalk_env::beamtalk_root_dir`. Both give
/// `BEAMTALK_HOME` precedence and then read `HOME`, then `USERPROFILE`
/// (`beamtalk_env::home_dir`), so they normally agree; before that rule was
/// shared, Rust used the Windows profile folder and ignored `HOME`, and a
/// node wrote its port file where the CLI never looked. Handing over the
/// root the CLI resolved still means the node never resolves its own, so an
/// environment the node does not inherit (`env_clear`, a different `HOME`
/// in a launcher) cannot split them. The path is made absolute first: a
/// relative override would otherwise be resolved against the node's working
/// directory (the project root), not the CLI's.
///
/// Call it after any `env_clear()`. With no home at all (`None`) there is
/// nothing to hand over (and nothing set): the CLI cannot place workspace
/// state either.
pub fn pin_beamtalk_root_to(cmd: &mut Command, root: Option<&Path>) {
    if let Some(root) = root {
        let root = std::path::absolute(root).unwrap_or_else(|_| root.to_path_buf());
        cmd.env("BEAMTALK_HOME", root);
    }
}

/// Windows: no console window, own process group. Unix: owner-only umask,
/// a new session, and no inherited descriptors above stderr.
#[allow(clippy::needless_pass_by_ref_mut)] // `cmd` is only mutated on some platforms
fn detach(cmd: &mut Command) {
    // CREATE_NO_WINDOW (0x0800_0000) prevents a console window popup without
    // `-detached`; CREATE_NEW_PROCESS_GROUP (0x0000_0200) lets the process
    // run independently.
    #[cfg(windows)]
    {
        const CREATE_NO_WINDOW: u32 = 0x0800_0000;
        const CREATE_NEW_PROCESS_GROUP: u32 = 0x0000_0200;
        cmd.creation_flags(CREATE_NO_WINDOW | CREATE_NEW_PROCESS_GROUP);
    }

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

#[cfg(test)]
mod tests {
    use super::*;

    /// A workspace starts nodes too (`beamtalk_workspace_test_node`, BT-7485).
    #[test]
    fn flags_match_the_shared_fixture() {
        let path = Path::new(env!("CARGO_MANIFEST_DIR"))
            .join("../../runtime/apps/beamtalk_runtime/test/fixtures/erl_flags_conformance.json");
        let fixture: serde_json::Value =
            serde_json::from_str(&std::fs::read_to_string(path).unwrap()).unwrap();
        let ours: Vec<&str> = [UTF8_NAMES_ARG]
            .into_iter()
            .chain(UTF8_STDIO_ARGS)
            .chain(HALT_FLUSH_ARGS)
            .collect();
        assert_eq!(fixture["flags"], serde_json::json!(ours));
    }

    fn args(cmd: &Command) -> Vec<String> {
        cmd.get_args()
            .map(|a| a.to_string_lossy().into_owned())
            .collect()
    }

    /// The value `cmd` hands its child for `name`: `None` when it sets
    /// nothing, `Some(None)` when it removes the variable.
    #[allow(clippy::option_option)] // the three cases are what the tests assert
    fn env_of(cmd: &Command, name: &str) -> Option<Option<String>> {
        // Windows environment names are case-insensitive (`Path` is `PATH`),
        // and `Command` keeps the spelling it saw first.
        cmd.get_envs()
            .find(|(k, _)| {
                if cfg!(windows) {
                    k.to_string_lossy().eq_ignore_ascii_case(name)
                } else {
                    *k == OsStr::new(name)
                }
            })
            .map(|(_, v)| v.map(|v| v.to_string_lossy().into_owned()))
    }

    fn assert_epmd_pinned(cmd: &Command) {
        assert!(
            env_of(cmd, EPMD_ADDRESS_VAR)
                .flatten()
                .is_some_and(|v| !v.trim().is_empty()),
            "ERL_EPMD_ADDRESS is pinned"
        );
        assert_eq!(
            env_of(cmd, CRASH_DUMP_SECONDS_VAR),
            Some(Some("0".to_string())),
            "no crash dump"
        );
    }

    fn test_env() -> Env {
        Env::from_pairs([("PATH", "/usr/bin"), ("HOME", "/home/u"), ("LANG", "C")])
    }

    #[test]
    fn probe_is_a_bare_pinned_erl() {
        let cmd = ErlCommand::probe(&test_env()).into_command();
        assert_eq!(cmd.get_program(), "erl");
        assert_eq!(
            args(&cmd),
            ["+fnu", "-kernel", "standard_io_encoding", "unicode"]
        );
        assert_epmd_pinned(&cmd);
        assert_eq!(env_of(&cmd, "BEAMTALK_HOME"), None, "no root pin");
    }

    #[test]
    fn program_and_node_boot_with_utf8_text() {
        let env = test_env();
        for cmd in [
            ErlCommand::program(&env).into_command(),
            ErlCommand::node(&env, None).into_command(),
        ] {
            assert_eq!(
                args(&cmd),
                ["+fnu", "-kernel", "standard_io_encoding", "unicode"],
                "BT-6585, BT-6926: {:?} must boot with UTF-8 text",
                cmd.get_program()
            );
        }
    }

    #[test]
    fn eval_probe_pins_its_arguments() {
        let cmd = ErlCommand::eval_probe(&test_env(), "halt().").into_command();
        assert_eq!(cmd.get_program(), "erl");
        assert_eq!(
            args(&cmd),
            [
                "+fnu",
                "-kernel",
                "standard_io_encoding",
                "unicode",
                "-noshell",
                "-noinput",
                "-boot",
                "no_dot_erlang",
                "-eval",
                "halt()."
            ]
        );
        assert_epmd_pinned(&cmd);
    }

    #[test]
    fn node_pins_epmd_and_the_beamtalk_root() {
        let env = Env::default();
        let cmd = ErlCommand::node(&env, Some(Path::new("/r/.beamtalk"))).into_command();
        assert_eq!(
            args(&cmd),
            ["+fnu", "-kernel", "standard_io_encoding", "unicode"]
        );
        assert_eq!(cmd.get_program(), erl_program(&env));
        assert_epmd_pinned(&cmd);
        assert_eq!(
            env_of(&cmd, "BEAMTALK_HOME"),
            Some(Some(
                std::path::absolute("/r/.beamtalk")
                    .unwrap()
                    .to_string_lossy()
                    .into_owned()
            ))
        );
    }

    /// The operator's epmd settings come from the resolved environment, not
    /// from this process.
    #[test]
    fn the_epmd_pin_reads_the_given_environment() {
        let env = Env::from_pairs([(EPMD_ADDRESS_VAR, "10.0.0.5"), (EPMD_PORT_ENV_VAR, "4370")]);
        let cmd = ErlCommand::probe(&env).into_command();
        assert_eq!(
            env_of(&cmd, EPMD_ADDRESS_VAR),
            Some(Some("10.0.0.5".to_string()))
        );
        assert_eq!(
            env_of(&cmd, EPMD_PORT_ENV_VAR),
            Some(Some("4370".to_string()))
        );
    }

    /// BT-5658: a relative root is made absolute, against the caller's cwd.
    #[test]
    fn the_root_pin_is_absolute() {
        let mut cmd = Command::new("erl");
        pin_beamtalk_root_to(&mut cmd, Some(Path::new("rel-bt-home")));
        let got = std::path::PathBuf::from(env_of(&cmd, "BEAMTALK_HOME").flatten().unwrap());
        assert!(got.is_absolute(), "relative override kept: {got:?}");
        assert_eq!(got, std::env::current_dir().unwrap().join("rel-bt-home"));

        let mut none = Command::new("erl");
        pin_beamtalk_root_to(&mut none, None);
        assert_eq!(env_of(&none, "BEAMTALK_HOME"), None);
    }

    #[test]
    fn detached_workspace_node_is_cleared_pinned_and_quiet() {
        let cmd =
            ErlCommand::detached_workspace_node(&test_env(), Some(Path::new("/r/.beamtalk")), None)
                .into_command();
        let expected: &[&str] = if cfg!(windows) {
            &[
                "-noshell",
                "+fnu",
                "-kernel",
                "standard_io_encoding",
                "unicode",
            ]
        } else {
            &[
                "-detached",
                "-noshell",
                "+fnu",
                "-kernel",
                "standard_io_encoding",
                "unicode",
            ]
        };
        assert_eq!(args(&cmd), expected);
        assert_epmd_pinned(&cmd);
        assert!(env_of(&cmd, "BEAMTALK_HOME").is_some());
        assert_eq!(env_of(&cmd, "PATH"), Some(Some("/usr/bin".to_string())));
        assert_eq!(env_of(&cmd, "LANG"), Some(Some("C".to_string())));
        // Only the allowlist is set: nothing outside it reaches the node.
        let allowed = [
            "PATH",
            "HOME",
            "BEAMTALK_HOME",
            "BEAMTALK_EXEC_PORT_BIN",
            "ERL_EPMD_ADDRESS",
            "ERL_EPMD_PORT",
            "ERL_CRASH_DUMP_SECONDS",
            "LANG",
            "LC_ALL",
            "TZ",
            "TERM",
            "TMPDIR",
            "TEMP",
            "TMP",
            "BEAMTALK_ALLOW_OLDER_TOOLCHAIN",
            "USERPROFILE",
            "SystemRoot",
            "COMSPEC",
            "PATHEXT",
            "APPDATA",
            // Windows only.
            STDIN_REDIRECTED_ENV,
        ];
        for (name, _) in cmd.get_envs() {
            let name = name.to_string_lossy();
            assert!(
                allowed.contains(&name.as_ref()),
                "unexpected variable {name}"
            );
        }
    }

    #[test]
    fn a_detached_node_knows_that_its_stdin_is_the_null_device() {
        let env = test_env().with(STDIN_REDIRECTED_ENV, "0");
        let cmd = ErlCommand::detached_workspace_node(&env, None, Some(&|_| false)).into_command();
        if cfg!(windows) {
            assert_eq!(
                env_of(&cmd, STDIN_REDIRECTED_ENV),
                Some(Some("1".to_string()))
            );
        } else {
            let args: Vec<_> = cmd.get_args().collect();
            assert_eq!(args[..2], ["-detached", "-noshell"]);
        }
    }

    #[test]
    fn a_detached_node_has_the_callers_time_zone() {
        let env = test_env().with("TZ", "Europe/London");
        let cmd = ErlCommand::detached_workspace_node(&env, None, None).into_command();
        assert_eq!(env_of(&cmd, "TZ"), Some(Some("Europe/London".to_string())));
    }

    #[test]
    fn a_detached_node_never_inherits_variables_outside_the_allowlist() {
        let env = test_env()
            .with("AWS_SECRET_ACCESS_KEY", "s3cr3t")
            .with("SSH_AUTH_SOCK", "/tmp/agent");
        let cmd = ErlCommand::detached_workspace_node(&env, None, None).into_command();
        assert_eq!(env_of(&cmd, "AWS_SECRET_ACCESS_KEY"), None);
        assert_eq!(env_of(&cmd, "SSH_AUTH_SOCK"), None);
    }

    #[test]
    fn detached_workspace_node_can_inherit_the_callers_environment_less_boot_vars() {
        let env = test_env()
            .with("PORT", "4517")
            .with("ERL_AFLAGS", "-setcookie leaked");
        let skip = |name: &OsStr| name == OsStr::new("ERL_AFLAGS");
        let cmd = ErlCommand::detached_workspace_node(&env, None, Some(&skip)).into_command();
        assert_eq!(env_of(&cmd, "PORT"), Some(Some("4517".to_string())));
        assert_eq!(
            env_of(&cmd, "ERL_AFLAGS"),
            None,
            "boot variables never pass"
        );
        assert_epmd_pinned(&cmd);
    }

    #[test]
    fn exec_helper_is_the_binary_beside_the_running_executable() {
        let dir = tempfile::tempdir().unwrap();
        let exe = dir.path().join(beamtalk_env::binary_file_name("beamtalk"));
        assert_eq!(exec_helper_for(&Env::default(), Some(&exe)), None, "absent");
        let helper = dir
            .path()
            .join(beamtalk_env::binary_file_name("beamtalk-exec"));
        std::fs::write(&helper, b"").unwrap();
        assert_eq!(exec_helper_for(&Env::default(), Some(&exe)), Some(helper));
    }

    #[test]
    fn exec_helper_override_wins_and_is_passed_through_a_cleared_node() {
        let env = test_env().with(EXEC_PORT_BIN_ENV, "/opt/exec");
        assert_eq!(
            exec_helper_for(&env, None),
            Some(std::path::PathBuf::from("/opt/exec"))
        );
        let cmd = ErlCommand::detached_workspace_node(&env, None, None).into_command();
        assert_eq!(
            env_of(&cmd, EXEC_PORT_BIN_ENV),
            Some(Some("/opt/exec".to_string()))
        );
        let node = ErlCommand::node(&env, None).into_command();
        assert_eq!(
            env_of(&node, EXEC_PORT_BIN_ENV),
            Some(Some("/opt/exec".to_string()))
        );
    }

    #[test]
    fn build_worker_pins_its_arguments() {
        let pa = vec!["-pa".to_string(), "/x/ebin".to_string()];
        let logger = "{handler,default,logger_std_h,#{config=>#{type=>standard_error}}}";
        let cmd = ErlCommand::build_worker(&test_env(), logger, &pa).into_command();
        assert_eq!(cmd.get_program(), "erl");
        assert_eq!(
            args(&cmd),
            [
                "+fnu",
                "-kernel",
                "standard_io_encoding",
                "unicode",
                "-noshell",
                "-mode",
                "minimal",
                "-boot",
                "no_dot_erlang",
                "-kernel",
                "logger",
                logger,
                "-pa",
                "/x/ebin",
                "-s",
                "beamtalk_build_worker",
                "main",
            ]
        );
        assert_eq!(cmd.get_current_dir(), Some(std::env::temp_dir().as_path()));
        assert_epmd_pinned(&cmd);
    }
}
