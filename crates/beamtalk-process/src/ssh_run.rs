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
use crate::ssh_stdout_guard::{Fed, JUNK_TIMEOUT, LoginOutput, StdoutGuard};
use beamtalk_env::Env;
use std::ffi::OsString;
use std::io::{self, Read, Write};
use std::process::{Command, Stdio};
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::mpsc::{self, RecvTimeoutError};
use std::time::{Duration, Instant};

/// Exit status for an address or remote program refused before `ssh` runs:
/// the usage-error status clap uses for a bad argument.
pub const EXIT_USAGE: i32 = 2;

/// Exit status when the local `ssh` program could not be started.
pub const EXIT_SSH_NOT_STARTED: i32 = 1;

/// Exit status when the remote login wrote to stdout in front of the MCP
/// server's first message (see [`StdoutGuard`]).
pub const EXIT_LOGIN_OUTPUT: i32 = 1;

/// How a spawned `ssh` ended.
enum Waited {
    /// It exited with this status; whether Ctrl-C arrived meanwhile.
    Exited(i32, bool),
    /// It was stopped because the remote login printed to stdout.
    LoginOutput(LoginOutput),
}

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
    let guard = run.mode == SshMode::Stdio;
    let waited = if guard {
        spawn_and_wait_guarded(&argv, JUNK_TIMEOUT)
    } else {
        spawn_and_wait(&argv)
    };
    let (status, interrupted) = match waited {
        Ok(Waited::Exited(status, interrupted)) => (status, interrupted),
        Ok(Waited::LoginOutput(output)) => {
            eprintln!("{}", output.message());
            return EXIT_LOGIN_OUTPUT;
        }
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
fn spawn_and_wait(argv: &[OsString]) -> io::Result<Waited> {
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
    Ok(Waited::Exited(shell_exit_code(status), watch.interrupted()))
}

/// Like [`spawn_and_wait`], but `ssh`'s stdout goes through a [`StdoutGuard`]
/// until the remote's first MCP message starts: whole junk lines are skipped
/// with a warning, and junk that corrupts or delays the first message stops
/// `ssh` and is reported. Stdin and stderr are handed over as they are.
fn spawn_and_wait_guarded(argv: &[OsString], junk_timeout: Duration) -> io::Result<Waited> {
    let (program, rest) = argv
        .split_first()
        .ok_or_else(|| io::Error::new(io::ErrorKind::InvalidInput, "empty ssh command"))?;
    let mut command = Command::new(program);
    command
        .args(rest)
        .stdin(Stdio::inherit())
        .stdout(Stdio::piped())
        .stderr(Stdio::inherit());
    let watch = InterruptWatch::install();
    let mut child = crate::spawn_gate::spawn(&mut command)?;
    let mut remote_out = child
        .stdout
        .take()
        .ok_or_else(|| io::Error::new(io::ErrorKind::BrokenPipe, "ssh stdout was not captured"))?;
    let (tx, rx) = mpsc::channel::<Vec<u8>>();
    let reader = std::thread::spawn(move || {
        let mut buf = [0u8; 8192];
        loop {
            match remote_out.read(&mut buf) {
                Ok(0) | Err(_) => break,
                Ok(n) => {
                    if tx.send(buf[..n].to_vec()).is_err() {
                        break;
                    }
                }
            }
        }
    });
    let mut guard = StdoutGuard::new();
    let mut stdout = io::stdout();
    let mut failure = None;
    loop {
        let now = Instant::now();
        let next = match rx.recv_timeout(Duration::from_millis(100)) {
            Ok(chunk) => guard.feed(&chunk, now),
            Err(RecvTimeoutError::Timeout) => guard
                .check_timeout(now, junk_timeout)
                .map(|()| Fed::default()),
            Err(RecvTimeoutError::Disconnected) => break,
        };
        match next {
            Ok(fed) => {
                for warning in &fed.warnings {
                    eprintln!("{warning}");
                }
                if !fed.forward.is_empty()
                    && (stdout.write_all(&fed.forward).is_err() || stdout.flush().is_err())
                {
                    // The MCP client went away: end ssh like a closed pipe would.
                    let _ = child.kill();
                    break;
                }
            }
            Err(output) => {
                failure = Some(output);
                let _ = child.kill();
                break;
            }
        }
    }
    let status = child.wait()?;
    // Not joined: a descendant of a killed ssh (a ProxyCommand) can hold the
    // pipe open, and the reader ends on its own once `rx` is gone.
    drop(rx);
    drop(reader);
    Ok(match failure {
        Some(output) => Waited::LoginOutput(output),
        None => Waited::Exited(shell_exit_code(status), watch.interrupted()),
    })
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

    /// A stub `ssh` that runs `body` as a shell script, ignoring ssh's args.
    #[cfg(unix)]
    fn stub_ssh(dir: &tempfile::TempDir, body: &str) -> Env {
        let path = dir.path().join("stub.sh");
        std::fs::write(&path, body).unwrap();
        Env::default().with(SSH_COMMAND_VAR, format!("sh {}", path.display()))
    }

    #[cfg(unix)]
    fn run_stub(env: &Env) -> i32 {
        run_remote(
            env,
            RemoteRun {
                address: "ssh://h/a",
                remote_command: None,
                default_program: "beamtalk-mcp",
                mode: SshMode::Stdio,
            },
            |a| Ok(change_dir_args(a)),
        )
    }

    #[cfg(unix)]
    #[test]
    fn login_output_without_a_newline_fails_fast_instead_of_hanging() {
        // `printf hello` in a login script: glued to the server's first
        // message. The stub would then sleep, as a server awaiting input does.
        let dir = tempfile::tempdir().unwrap();
        let env = stub_ssh(
            &dir,
            "printf hello\nprintf '{\"jsonrpc\":\"2.0\",\"id\":1,\"result\":{}}\\n'\nsleep 60\n",
        );
        let started = Instant::now();
        assert_eq!(run_stub(&env), EXIT_LOGIN_OUTPUT);
        assert!(started.elapsed() < Duration::from_secs(30));
    }

    #[cfg(unix)]
    #[test]
    fn unterminated_login_output_with_no_message_times_out_with_the_hint() {
        let dir = tempfile::tempdir().unwrap();
        let env = stub_ssh(&dir, "printf hello\nsleep 60\n");
        let argv: Vec<OsString> = vec!["sh".into(), dir.path().join("stub.sh").into()];
        drop(env);
        let started = Instant::now();
        let waited = spawn_and_wait_guarded(&argv, Duration::from_millis(300)).unwrap();
        match waited {
            Waited::LoginOutput(output) => assert_eq!(output.first_bytes, "hello"),
            Waited::Exited(..) => panic!("expected the login output to be reported"),
        }
        assert!(started.elapsed() < Duration::from_secs(30));
    }

    #[cfg(unix)]
    #[test]
    fn login_output_with_a_newline_is_skipped_and_the_session_runs() {
        // `echo hello`: documented behaviour is to skip the line with a
        // warning and connect; the stub then exits 0 like a finished server.
        let dir = tempfile::tempdir().unwrap();
        let env = stub_ssh(
            &dir,
            "echo hello\nprintf '{\"jsonrpc\":\"2.0\",\"id\":1,\"result\":{}}\\n'\n",
        );
        assert_eq!(run_stub(&env), 0);
    }
}
