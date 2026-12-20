// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Run a Beamtalk tool on a remote host over `ssh` and exit with its status
//! (ADR 0165, Decision §2 and Errors).
//!
//! **DDD Context:** Shared Infrastructure
//!
//! The one place `beamtalk repl ssh://…`, `beamtalk workspace attach ssh://…`
//! and `beamtalk-mcp --remote ssh://…` start `ssh`. [`run_remote`]:
//!
//! 1. parses the address and resolves the remote program (refusing a bad one
//!    with the parser's message and [`EXIT_USAGE`], before anything runs);
//! 2. builds the argument vector with [`ssh::ssh_argv`];
//! 3. spawns `ssh` as a child with stdin, stdout and stderr handed over
//!    explicitly (`beamtalk-mcp` has disinherited its startup handles,
//!    BT-5376; `Stdio::inherit()` gives this one child fresh inheritable
//!    copies on Windows);
//! 4. waits for it with `SIGINT` (Unix) or console Ctrl-C (Windows) caught
//!    and only recorded in the parent, so Ctrl-C ends or reaches `ssh` and
//!    the parent stays to report its status (see [`InterruptWatch`] for why
//!    caught rather than ignored);
//! 5. prints the hint for exit status 127 or 255 after ssh's own message
//!    (not after a Ctrl-C), and returns ssh's status (a signal death as
//!    `128 + signal`).
//!
//! The caller exits with the returned status.

use crate::exit_code::shell_exit_code;
use crate::ssh::{self, RemoteProgram, SSH_COMMAND_VAR, SshAddress, SshError, SshMode};
use beamtalk_env::Env;
use std::ffi::OsString;
use std::io;
use std::process::{Command, Stdio};
use std::sync::atomic::{AtomicBool, Ordering};

/// Exit status for an address or remote program refused before `ssh` runs:
/// the usage-error status clap uses for a bad argument.
pub const EXIT_USAGE: i32 = 2;

/// Exit status when the local `ssh` program could not be started.
pub const EXIT_SSH_NOT_STARTED: i32 = 1;

/// What to run remotely: the address as the user wrote it, the
/// `--remote-command` flag, the default remote program name and the mode.
#[derive(Debug, Clone, Copy)]
pub struct RemoteRun<'a> {
    /// The `ssh://` address, unparsed.
    pub address: &'a str,
    /// `--remote-command`, if given.
    pub remote_command: Option<&'a str>,
    /// The remote program when neither the flag nor
    /// [`ssh::REMOTE_COMMAND_VAR`] names one: `beamtalk` or `beamtalk-mcp`.
    pub default_program: &'a str,
    /// How ssh carries the remote program's terminal or stdio.
    pub mode: SshMode,
}

/// The `-C '<dir>'` words for a project directory address: `-C <path>`, or
/// nothing for the remote home directory (where ssh starts anyway).
#[must_use]
pub fn change_dir_args(address: &SshAddress) -> Vec<String> {
    address
        .path()
        .map(|path| vec!["-C".to_string(), path.to_string()])
        .unwrap_or_default()
}

/// Parse `run.address`, build the remote arguments with `remote_args_of`, run `ssh`
/// and return the status the caller should exit with. Every message (a
/// refused address, ssh missing, the 127/255 hint) is printed to stderr here,
/// so both binaries report the same way.
#[must_use]
pub fn run_remote(
    env: &Env,
    run: RemoteRun<'_>,
    remote_args_of: impl FnOnce(&SshAddress) -> Result<Vec<String>, String>,
) -> i32 {
    let prepared = SshAddress::parse(run.address)
        .map_err(|e| e.to_string())
        .and_then(|address| {
            let program = RemoteProgram::resolve(env, run.remote_command, run.default_program)
                .map_err(|e| e.to_string())?;
            let remote_args = remote_args_of(&address)?;
            let words: Vec<&str> = remote_args.iter().map(String::as_str).collect();
            let argv = ssh::ssh_argv(env, &address, &program, &words, run.mode)
                .map_err(|e: SshError| e.to_string())?;
            Ok((address, program, argv))
        });
    let (address, program, argv) = match prepared {
        Ok(prepared) => prepared,
        Err(message) => {
            eprintln!("Error: {message}");
            return EXIT_USAGE;
        }
    };
    tracing::debug!(?argv, "running ssh");
    let (status, interrupted) = match spawn_and_wait(&argv) {
        Ok(waited) => waited,
        Err(e) => {
            let program_name = argv[0].to_string_lossy();
            let (error, hint) = spawn_failure_message(&program_name, &e, env);
            eprintln!("Error: {error}");
            eprintln!("Hint: {hint}");
            return EXIT_SSH_NOT_STARTED;
        }
    };
    // After Ctrl-C the status is the interrupt's (a local ssh without a
    // terminal exits 255 on SIGINT), not a failure to explain.
    if !interrupted && let Some(hint) = ssh::exit_status_hint(status, &address, &program, run.mode)
    {
        eprintln!("Hint: {hint}");
    }
    status
}

/// The error and hint when the local `ssh` program could not be started.
fn spawn_failure_message(program: &str, e: &io::Error, env: &Env) -> (String, String) {
    let from_var = env.var_os(SSH_COMMAND_VAR).is_some_and(|v| !v.is_empty());
    let error = if e.kind() == io::ErrorKind::NotFound {
        format!("cannot run ssh: no `{program}` program on PATH")
    } else {
        format!("cannot run ssh (`{program}`): {e}")
    };
    let hint = if from_var {
        format!("check {SSH_COMMAND_VAR}, which names the ssh program to run")
    } else {
        format!("install the OpenSSH client, or set {SSH_COMMAND_VAR}")
    };
    (error, hint)
}

/// Spawn `argv` with this process's stdio handed over explicitly, and wait
/// for it with Ctrl-C caught (and only recorded) in this process. Returns
/// the child's status and whether Ctrl-C arrived meanwhile.
fn spawn_and_wait(argv: &[OsString]) -> io::Result<(i32, bool)> {
    let (program, rest) = argv
        .split_first()
        .ok_or_else(|| io::Error::new(io::ErrorKind::InvalidInput, "empty ssh command"))?;
    let mut command = Command::new(program);
    command
        .args(rest)
        .stdin(Stdio::inherit())
        .stdout(Stdio::inherit())
        .stderr(Stdio::inherit());
    let watch = InterruptWatch::install();
    let mut child = crate::spawn_gate::spawn(&mut command)?;
    let status = child.wait()?;
    Ok((shell_exit_code(status), watch.interrupted()))
}

/// Set by the Ctrl-C handler [`InterruptWatch`] installs.
static INTERRUPTED: AtomicBool = AtomicBool::new(false);

/// Catches Ctrl-C in this process while it lives, only recording that it
/// came, and restores the previous disposition on drop.
///
/// A *caught* signal, not an ignored one: `exec` resets a caught `SIGINT` to
/// the default in the child, and Windows does not pass a handler routine on
/// to a child either, whereas an ignored `SIGINT` (or a console process's
/// ignore-Ctrl-C attribute) would be inherited and keep Ctrl-C from ending
/// `ssh`. So it is safe to install before the spawn, leaving no window in
/// which Ctrl-C ends this process instead.
struct InterruptWatch {
    #[cfg(unix)]
    previous: libc::sighandler_t,
}

#[cfg(unix)]
extern "C" fn on_sigint(_: libc::c_int) {
    // Async-signal-safe: one atomic store.
    INTERRUPTED.store(true, Ordering::SeqCst);
}

#[cfg(windows)]
unsafe extern "system" fn on_console_ctrl(ctrl_type: u32) -> windows_sys::core::BOOL {
    use windows_sys::Win32::System::Console::{CTRL_BREAK_EVENT, CTRL_C_EVENT};
    if ctrl_type == CTRL_C_EVENT || ctrl_type == CTRL_BREAK_EVENT {
        INTERRUPTED.store(true, Ordering::SeqCst);
        1
    } else {
        0
    }
}

impl InterruptWatch {
    fn install() -> Self {
        INTERRUPTED.store(false, Ordering::SeqCst);
        #[cfg(unix)]
        {
            let handler = on_sigint as extern "C" fn(libc::c_int);
            // SAFETY: the handler only stores to an atomic, which is
            // async-signal-safe; the previous disposition is restored on drop.
            let previous = unsafe { libc::signal(libc::SIGINT, handler as libc::sighandler_t) };
            Self { previous }
        }
        #[cfg(windows)]
        {
            use windows_sys::Win32::System::Console::SetConsoleCtrlHandler;
            // SAFETY: registers a handler that only stores to an atomic;
            // removed on drop.
            unsafe { SetConsoleCtrlHandler(Some(on_console_ctrl), 1) };
            Self {}
        }
        #[cfg(not(any(unix, windows)))]
        {
            Self {}
        }
    }

    /// Whether Ctrl-C arrived since [`InterruptWatch::install`]. Takes the
    /// watch so it is read while the handler is still installed.
    #[expect(clippy::unused_self, reason = "read while the watch is installed")]
    fn interrupted(&self) -> bool {
        INTERRUPTED.load(Ordering::SeqCst)
    }
}

impl Drop for InterruptWatch {
    fn drop(&mut self) {
        #[cfg(unix)]
        // SAFETY: restores the disposition `install` saw.
        unsafe {
            libc::signal(libc::SIGINT, self.previous);
        }
        #[cfg(windows)]
        {
            use windows_sys::Win32::System::Console::SetConsoleCtrlHandler;
            // SAFETY: removes the handler `install` added.
            unsafe { SetConsoleCtrlHandler(Some(on_console_ctrl), 0) };
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn change_dir_args_send_the_path_or_nothing_for_home() {
        let address = SshAddress::parse("ssh://h/src/x").unwrap();
        assert_eq!(change_dir_args(&address), ["-C", "src/x"]);
        let address = SshAddress::parse("ssh://h//srv/x").unwrap();
        assert_eq!(change_dir_args(&address), ["-C", "/srv/x"]);
        let address = SshAddress::parse("ssh://h/").unwrap();
        assert!(change_dir_args(&address).is_empty());
    }

    #[test]
    fn a_refused_address_is_a_usage_error_and_runs_nothing() {
        // A stub that would fail the test if it ran: no such program.
        let env = Env::default().with(SSH_COMMAND_VAR, "/nonexistent/ssh-must-not-run");
        let mut built = false;
        let code = run_remote(
            &env,
            RemoteRun {
                address: "ssh://-oProxyCommand=x/a",
                remote_command: None,
                default_program: "beamtalk",
                mode: SshMode::Stdio,
            },
            |_| {
                built = true;
                Ok(vec![])
            },
        );
        assert_eq!(code, EXIT_USAGE);
        assert!(!built);
    }

    #[test]
    fn a_missing_ssh_program_is_reported_with_a_hint() {
        let env = Env::default().with(SSH_COMMAND_VAR, "/nonexistent/ssh-must-not-run");
        let code = run_remote(
            &env,
            RemoteRun {
                address: "ssh://h/a",
                remote_command: None,
                default_program: "beamtalk",
                mode: SshMode::Stdio,
            },
            |a| Ok(change_dir_args(a)),
        );
        assert_eq!(code, EXIT_SSH_NOT_STARTED);
        let (error, hint) = spawn_failure_message(
            "ssh",
            &io::Error::from(io::ErrorKind::NotFound),
            &Env::default(),
        );
        assert_eq!(error, "cannot run ssh: no `ssh` program on PATH");
        assert_eq!(
            hint,
            "install the OpenSSH client, or set BEAMTALK_SSH_COMMAND"
        );
    }

    #[cfg(unix)]
    #[test]
    fn exits_with_the_status_of_ssh() {
        // `sh -c 'exit 7' sh <ssh argv…>`: the stub ignores its arguments.
        let env = Env::default().with(SSH_COMMAND_VAR, "sh -c 'exit 7' stub");
        let code = run_remote(
            &env,
            RemoteRun {
                address: "ssh://h/a",
                remote_command: None,
                default_program: "beamtalk",
                mode: SshMode::Stdio,
            },
            |a| Ok(change_dir_args(a)),
        );
        assert_eq!(code, 7);
    }
}
