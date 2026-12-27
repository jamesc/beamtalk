// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! The one place the CLI runs `git` (BT-6039).
//!
//! Every production git call in `beamtalk-cli` goes through [`run`] (or
//! [`run_unchecked`] when the caller wants to branch on the exit status). That
//! gives them all the same four guarantees:
//!
//! * **No prompts.** `GIT_TERMINAL_PROMPT=0` (and `GCM_INTERACTIVE=never`) is always set, so a remote
//!   that needs credentials fails instead of waiting on a prompt the user may
//!   never see. The failure says so ([`GitError::Failed`] with `credentials`).
//! * **A deadline.** The child and its pipes are bounded by
//!   [`beamtalk_process::bounded_output::output_within`]. A timeout names the
//!   operation and, for network operations, the remote ([`GitError::TimedOut`]).
//! * **The repository of the directory.** git works in the repository `cwd` is in,
//!   not in one the environment names ([`REPOSITORY_VARIABLES`]).
//! * **One error shape**, [`GitError`], whatever the command.
//!
//! The transport hardening lives here too: [`clone_plan`] is the only place the
//! `clone` argument list (including `protocol.ext.allow=never`) is built, and
//! the plaintext-transport screen ([`check_git_transport`]) is re-exported from
//! here for the callers that need it.
//!
//! `ssh` can still ask for a passphrase on the controlling terminal; the
//! deadline is what bounds that case.
//!
//! **DDD Context:** Build System

use beamtalk_cli::env::Env;
use std::fmt;
use std::io;
use std::path::{Path, PathBuf};
use std::process::{Command, ExitStatus};
use std::time::Duration;

use beamtalk_process::bounded_output::output_within;

pub(crate) use beamtalk_package::manifest::{
    check_git_transport, insecure_git_allowed, redact_url_credentials,
};

/// Deadline for a git command that stays on the local machine.
pub(crate) const LOCAL_TIMEOUT: Duration = Duration::from_mins(2);

/// Deadline for a git command that talks to a remote (clone, fetch, pull, push,
/// ls-remote), unless `BEAMTALK_GIT_TIMEOUT_SECS` overrides it.
pub(crate) const NETWORK_TIMEOUT: Duration = Duration::from_mins(5);

/// Default deadline for a network probe a caller can fall back from (a preflight
/// check whose answer is optional), so an unreachable remote does not stall it
/// for the full [`NETWORK_TIMEOUT`]. [`probe_timeout`] lets the user override it.
const PROBE_TIMEOUT: Duration = Duration::from_secs(30);

/// Environment variable that replaces [`NETWORK_TIMEOUT`], in whole seconds.
pub(crate) const NETWORK_TIMEOUT_ENV: &str = "BEAMTALK_GIT_TIMEOUT_SECS";

/// The deadline for a network probe: [`NETWORK_TIMEOUT_ENV`] if the user set it,
/// otherwise the shorter [`PROBE_TIMEOUT`].
pub(crate) fn probe_timeout(env: &Env) -> Duration {
    env_timeout(env).unwrap_or(PROBE_TIMEOUT)
}

/// [`NETWORK_TIMEOUT_ENV`] as a duration, if it holds a positive number of seconds.
fn env_timeout(env: &Env) -> Option<Duration> {
    env.var(NETWORK_TIMEOUT_ENV)
        .and_then(|v| v.trim().parse::<u64>().ok())
        .filter(|&s| s > 0)
        .map(Duration::from_secs)
}

/// The network deadline: [`NETWORK_TIMEOUT_ENV`] if it holds a positive number
/// of seconds, otherwise [`NETWORK_TIMEOUT`].
pub(crate) fn network_timeout(env: &Env) -> Duration {
    env_timeout(env).unwrap_or(NETWORK_TIMEOUT)
}

/// Subcommands that talk to a remote.
const NETWORK_SUBCOMMANDS: [&str; 5] = ["clone", "fetch", "pull", "push", "ls-remote"];

/// Why a git command did not succeed. The one error shape for every call.
#[derive(Debug)]
pub(crate) enum GitError {
    /// `git` could not be started (missing binary, bad working directory).
    Spawn {
        /// The command, e.g. `git clone`.
        command: String,
        source: io::Error,
    },
    /// The deadline passed. The child was killed.
    TimedOut {
        /// The command, e.g. `git ls-remote`.
        command: String,
        /// The remote, for a network operation.
        remote: Option<String>,
        limit: Duration,
    },
    /// git ran and exited non-zero.
    Failed {
        /// The command, e.g. `git push`.
        command: String,
        /// The remote, for a network operation.
        remote: Option<String>,
        status: ExitStatus,
        stderr: String,
        /// git wanted credentials and was not allowed to prompt for them.
        credentials: bool,
    },
}

impl GitError {
    /// Whether the deadline, not git, ended the command.
    pub(crate) fn is_timeout(&self) -> bool {
        matches!(self, Self::TimedOut { .. })
    }
}

impl fmt::Display for GitError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Spawn { command, source } => write!(f, "Failed to run '{command}': {source}"),
            Self::TimedOut {
                command,
                remote,
                limit,
            } => {
                write!(f, "'{command}'")?;
                if let Some(remote) = remote {
                    write!(f, " on remote '{remote}'")?;
                }
                write!(
                    f,
                    " did not finish within {}s and was stopped.",
                    limit.as_secs().max(1)
                )?;
                // The network hints only make sense for a remote operation; the
                // env override sets the limit of every network command.
                if remote.is_some() {
                    write!(
                        f,
                        " Check your network connection, or raise the limit with \
                         {NETWORK_TIMEOUT_ENV}=<seconds>."
                    )?;
                }
                Ok(())
            }
            Self::Failed {
                command,
                remote,
                status,
                stderr,
                credentials,
            } => {
                write!(f, "'{command}'")?;
                if let Some(remote) = remote {
                    write!(f, " on remote '{remote}'")?;
                }
                write!(f, " failed ({status})")?;
                if *credentials {
                    write!(
                        f,
                        ": the remote needs credentials, and beamtalk does not let git prompt \
                         for them (GIT_TERMINAL_PROMPT=0). Set up a git credential helper or \
                         an SSH key for it."
                    )?;
                }
                let stderr = stderr.trim();
                if !stderr.is_empty() {
                    write!(f, ":\n{stderr}")?;
                }
                Ok(())
            }
        }
    }
}

impl std::error::Error for GitError {
    fn source(&self) -> Option<&(dyn std::error::Error + 'static)> {
        match self {
            Self::Spawn { source, .. } => Some(source),
            _ => None,
        }
    }
}

/// What a git command printed. Output is only ever read as text.
#[derive(Debug, Clone)]
pub(crate) struct GitOutput {
    /// Whether git exited with status 0.
    pub(crate) success: bool,
    /// Standard output, lossily decoded.
    pub(crate) stdout: String,
    /// Standard error, lossily decoded.
    pub(crate) stderr: String,
    status: Option<ExitStatus>,
}

impl GitOutput {
    /// Standard output with surrounding whitespace removed.
    pub(crate) fn stdout_trimmed(&self) -> &str {
        self.stdout.trim()
    }
}

/// What a git invocation does, derived from its arguments for error messages.
struct Operation {
    /// `git <subcommand>`.
    command: String,
    /// The remote it talks to: a URL (credentials redacted) or a remote name.
    remote: Option<String>,
}

fn describe(args: &[&str]) -> Operation {
    // Skip leading `-c key=value` pairs (and other global options).
    let mut it = args.iter().copied().peekable();
    while let Some(&a) = it.peek() {
        if a == "-c" || a == "-C" {
            it.next();
            it.next();
        } else if a.starts_with('-') {
            it.next();
        } else {
            break;
        }
    }
    let Some(sub) = it.next() else {
        return Operation {
            command: "git".to_string(),
            remote: None,
        };
    };
    let rest: Vec<&str> = it.collect();
    let network = NETWORK_SUBCOMMANDS.contains(&sub);
    let remote = if !network {
        None
    } else if sub == "clone" {
        // `clone [options] -- <url> <dest>`: the URL follows the `--`.
        rest.iter()
            .position(|a| *a == "--")
            .and_then(|i| rest.get(i + 1))
            .map(|u| redact_url_credentials(u))
    } else {
        // `<sub> [options] [<remote> ...]`: the first non-option is the remote.
        rest.iter()
            .find(|a| !a.starts_with('-'))
            .map(|r| redact_url_credentials(r))
    };
    Operation {
        command: format!("git {sub}"),
        remote,
    }
}

/// Whether git's stderr says it needed credentials and could not ask for them.
fn wanted_credentials(stderr: &str) -> bool {
    let s = stderr.to_ascii_lowercase();
    s.contains("terminal prompts disabled")
        || s.contains("could not read username")
        || s.contains("could not read password")
        || s.contains("authentication failed")
}

/// The variables that say which repository git works in. git sets them for a hook,
/// so in a hook every call here would act on the repository of the hook, also in a
/// dependency's checkout. git clears them too when it goes to another repository
/// (`git rev-parse --local-env-vars`, which also lists the `GIT_CONFIG*` ones; those
/// are the user's settings and stay).
const REPOSITORY_VARIABLES: [&str; 8] = [
    "GIT_DIR",
    "GIT_WORK_TREE",
    "GIT_COMMON_DIR",
    "GIT_INDEX_FILE",
    "GIT_OBJECT_DIRECTORY",
    "GIT_ALTERNATE_OBJECT_DIRECTORIES",
    "GIT_PREFIX",
    "GIT_SHALLOW_FILE",
];

/// The only `Command::new("git")` in production CLI code.
fn command(args: &[&str], cwd: &Path) -> Command {
    let mut cmd = Command::new("git");
    cmd.args(args)
        .current_dir(cwd)
        // Never wait on a prompt nobody may see.
        .env("GIT_TERMINAL_PROMPT", "0")
        // Git Credential Manager (Windows, some macOS installs) opens a GUI
        // prompt that GIT_TERMINAL_PROMPT does not cover.
        .env("GCM_INTERACTIVE", "never");
    for variable in REPOSITORY_VARIABLES {
        cmd.env_remove(variable);
    }
    cmd
}

/// Run `git args` in `cwd`, giving it at most `timeout`.
///
/// Returns the output whatever git's exit status was; the error cases are only
/// "could not start" and "deadline passed". Use this when a non-zero exit is an
/// answer (`git cat-file -e`), or when the caller words its own failure message.
pub(crate) fn run_unchecked(
    args: &[&str],
    cwd: impl AsRef<Path>,
    timeout: Duration,
) -> Result<GitOutput, GitError> {
    let op = describe(args);
    let mut cmd = command(args, cwd.as_ref());
    let out = output_within(&mut cmd, timeout).map_err(|source| GitError::Spawn {
        command: op.command.clone(),
        source,
    })?;
    let Some(status) = out.status else {
        return Err(GitError::TimedOut {
            command: op.command,
            remote: op.remote,
            limit: timeout,
        });
    };
    Ok(GitOutput {
        success: status.success(),
        stdout: String::from_utf8_lossy(&out.stdout).into_owned(),
        stderr: String::from_utf8_lossy(&out.stderr).into_owned(),
        status: Some(status),
    })
}

/// Run `git args` in `cwd`, giving it at most `timeout`; a non-zero exit is an
/// error. See the module docs for what every call guarantees.
pub(crate) fn run(
    args: &[&str],
    cwd: impl AsRef<Path>,
    timeout: Duration,
) -> Result<GitOutput, GitError> {
    let out = run_unchecked(args, cwd, timeout)?;
    if out.success {
        return Ok(out);
    }
    Err(failed(args, &out))
}

/// The [`GitError::Failed`] for an unsuccessful `out` of `args`.
pub(crate) fn failed(args: &[&str], out: &GitOutput) -> GitError {
    let op = describe(args);
    GitError::Failed {
        command: op.command,
        remote: op.remote,
        status: out.status.unwrap_or_default(),
        credentials: wanted_credentials(&out.stderr),
        stderr: out.stderr.clone(),
    }
}

/// Run a local (no network) git command with [`LOCAL_TIMEOUT`]. A non-zero exit is
/// returned, not raised.
pub(crate) fn run_local_unchecked(
    args: &[&str],
    cwd: impl AsRef<Path>,
) -> Result<GitOutput, GitError> {
    run_unchecked(args, cwd, LOCAL_TIMEOUT)
}

/// Run a network git command with [`network_timeout`]; a non-zero exit is
/// returned, not raised.
pub(crate) fn run_network_unchecked(
    env: &Env,
    args: &[&str],
    cwd: impl AsRef<Path>,
) -> Result<GitOutput, GitError> {
    run_unchecked(args, cwd, network_timeout(env))
}

/// A `git clone` ready to run: its arguments and the directory to run it in.
#[derive(Debug, PartialEq, Eq)]
pub(crate) struct ClonePlan {
    /// Arguments after `git`.
    pub(crate) args: Vec<String>,
    /// Working directory: the parent of the clone destination.
    pub(crate) cwd: PathBuf,
}

/// The one `clone` argument list: `ext::` transport disabled, the URL after
/// `--` so it can never read as an option, and the destination passed relative
/// to an explicit working directory (BT-4016).
///
/// The working directory is `target`'s parent, not the process cwd. The process
/// cwd is global and a child captures it at spawn: if another thread has moved
/// it into a directory it then deletes, the child starts in a vanished
/// directory and git fails with "Unable to read current working directory".
///
/// `depth` makes a shallow clone. Returns `None` if `target` has no final path
/// component to clone into.
pub(crate) fn clone_plan(url: &str, target: &Path, depth: Option<u32>) -> Option<ClonePlan> {
    let dest = target.file_name()?.to_str()?;
    // An empty parent means `target` is a bare relative name, which can only be
    // relative to the process cwd.
    let cwd = target
        .parent()
        .filter(|p| !p.as_os_str().is_empty())
        .unwrap_or_else(|| Path::new("."))
        .to_path_buf();
    let mut args: Vec<String> = ["-c", "protocol.ext.allow=never", "clone", "--quiet"]
        .map(String::from)
        .into();
    if let Some(depth) = depth {
        args.push("--depth".to_string());
        args.push(depth.to_string());
    }
    args.extend(["--".to_string(), url.to_string(), dest.to_string()]);
    Some(ClonePlan { args, cwd })
}

/// Clone `url` into `target` (see [`clone_plan`]) with a deadline of `timeout`.
///
/// # Errors
///
/// [`GitError`] if git cannot start, does not finish in time, or fails. A
/// `target` with no final path component is a [`GitError::Spawn`].
pub(crate) fn clone(
    url: &str,
    target: &Path,
    depth: Option<u32>,
    timeout: Duration,
) -> Result<(), GitError> {
    let Some(plan) = clone_plan(url, target, depth) else {
        return Err(GitError::Spawn {
            command: "git clone".to_string(),
            source: io::Error::new(
                io::ErrorKind::InvalidInput,
                format!("invalid checkout path '{}'", target.display()),
            ),
        });
    };
    let args: Vec<&str> = plan.args.iter().map(String::as_str).collect();
    run(&args, &plan.cwd, timeout).map(|_| ())
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::io::Read;
    use std::net::TcpListener;
    use std::sync::mpsc;
    use std::time::Instant;

    #[test]
    fn describe_names_the_remote_of_network_operations() {
        let op = describe(&["push", "origin", "v1.0.0"]);
        assert_eq!(
            (op.command.as_str(), op.remote.as_deref()),
            ("git push", Some("origin"))
        );
        let op = describe(&["ls-remote", "--tags", "origin", "v1"]);
        assert_eq!(op.remote.as_deref(), Some("origin"));
        // A bare push has no remote named; none is invented.
        assert_eq!(describe(&["push"]).remote, None);
        let op = describe(&["status", "--porcelain"]);
        assert!(op.remote.is_none());
    }

    #[test]
    fn describe_reads_the_clone_url_and_redacts_credentials() {
        let plan = clone_plan(
            "https://user:secret@example.test/r.git",
            Path::new("/p/deps/d"),
            Some(1),
        )
        .unwrap();
        let args: Vec<&str> = plan.args.iter().map(String::as_str).collect();
        let op = describe(&args);
        assert_eq!(op.command, "git clone");
        let remote = op.remote.unwrap();
        assert!(remote.contains("example.test"), "{remote}");
        assert!(!remote.contains("secret"), "{remote}");
    }

    #[test]
    fn clone_plan_is_the_one_clone_argument_list() {
        let plan = clone_plan(
            "file:///repo",
            Path::new("/project/_build/deps/my_dep"),
            None,
        )
        .unwrap();
        assert_eq!(plan.cwd, Path::new("/project/_build/deps"));
        assert_eq!(
            plan.args,
            [
                "-c",
                "protocol.ext.allow=never",
                "clone",
                "--quiet",
                "--",
                "file:///repo",
                "my_dep"
            ]
        );
        let shallow = clone_plan("file:///repo", Path::new("/x/idx"), Some(1)).unwrap();
        assert!(
            shallow.args.windows(2).any(|w| w == ["--depth", "1"]),
            "{:?}",
            shallow.args
        );
        assert_eq!(
            clone_plan("file:///repo", Path::new("my_dep"), None)
                .unwrap()
                .cwd,
            Path::new(".")
        );
        assert!(clone_plan("file:///repo", Path::new("/"), None).is_none());
    }

    #[test]
    fn credentials_failures_are_recognised() {
        assert!(wanted_credentials(
            "fatal: could not read Username for 'https://h': terminal prompts disabled"
        ));
        assert!(!wanted_credentials("fatal: repository not found"));
    }

    /// A remote that accepts the connection and never answers: the clone fails
    /// within the deadline and the error names the operation and the remote.
    /// The stub is a local socket, never a real host.
    #[test]
    fn clone_from_a_remote_that_never_answers_times_out() {
        let listener = TcpListener::bind("127.0.0.1:0").unwrap();
        let port = listener.local_addr().unwrap().port();
        let (stop_tx, stop_rx) = mpsc::channel::<()>();
        let stub = std::thread::spawn(move || {
            // Hold every accepted connection open, silent, until told to stop.
            let mut held = Vec::new();
            listener.set_nonblocking(true).unwrap();
            while stop_rx.try_recv().is_err() {
                if let Ok((conn, _)) = listener.accept() {
                    held.push(conn);
                }
                // sleep: polling a non-blocking accept for the test's stop signal.
                std::thread::sleep(Duration::from_millis(10));
            }
            for mut conn in held {
                let _ = conn.read(&mut [0u8; 1]);
            }
        });

        let dir = tempfile::TempDir::new().unwrap();
        let url = format!("git://127.0.0.1:{port}/never.git");
        let limit = Duration::from_secs(2);
        let started = Instant::now();
        let err = clone(&url, &dir.path().join("dep"), None, limit).unwrap_err();
        let elapsed = started.elapsed();

        let _ = stop_tx.send(());
        stub.join().unwrap();

        assert!(err.is_timeout(), "expected a timeout, got: {err}");
        assert!(
            elapsed < limit + Duration::from_secs(10),
            "took {elapsed:?} for a {limit:?} deadline"
        );
        let msg = err.to_string();
        assert!(msg.contains("git clone"), "{msg}");
        assert!(msg.contains(&url), "{msg}");
    }

    /// A remote that demands credentials fails at once with a message saying
    /// so, instead of prompting. The stub answers 401 on a local socket.
    #[test]
    fn a_remote_that_needs_credentials_fails_without_prompting() {
        use std::io::Write;
        let listener = TcpListener::bind("127.0.0.1:0").unwrap();
        let port = listener.local_addr().unwrap().port();
        let stub = std::thread::spawn(move || {
            // Answer every request with 401 until the client gives up.
            listener.set_nonblocking(false).unwrap();
            for _ in 0..4 {
                let Ok((mut conn, _)) = listener.accept() else {
                    return;
                };
                let _ = conn.read(&mut [0u8; 4096]);
                let _ = conn.write_all(
                    b"HTTP/1.1 401 Unauthorized\r\nWWW-Authenticate: Basic realm=\"x\"\r\n\
                      Content-Length: 0\r\nConnection: close\r\n\r\n",
                );
            }
        });

        let dir = tempfile::TempDir::new().unwrap();
        let url = format!("http://127.0.0.1:{port}/private.git");
        let err = clone(&url, &dir.path().join("dep"), None, Duration::from_mins(1)).unwrap_err();
        // Unblock the stub if git gave up early.
        let _ = std::net::TcpStream::connect(("127.0.0.1", port));

        let msg = err.to_string();
        assert!(!err.is_timeout(), "{msg}");
        assert!(msg.contains("needs credentials"), "{msg}");
        assert!(msg.contains("GIT_TERMINAL_PROMPT"), "{msg}");
        drop(stub);
    }

    #[test]
    fn timeout_hints_are_only_for_remote_operations() {
        let env = &beamtalk_cli::env::Env::from_process();
        let local = GitError::TimedOut {
            command: "git status".to_string(),
            remote: None,
            limit: LOCAL_TIMEOUT,
        };
        assert!(!local.to_string().contains("network"), "{local}");
        let remote = GitError::TimedOut {
            command: "git push".to_string(),
            remote: Some("origin".to_string()),
            limit: network_timeout(env),
        };
        let msg = remote.to_string();
        assert!(
            msg.contains("'origin'") && msg.contains(NETWORK_TIMEOUT_ENV),
            "{msg}"
        );
    }

    #[test]
    fn run_reports_failure_with_one_error_shape() {
        let dir = tempfile::TempDir::new().unwrap();
        let err = run(&["rev-parse", "HEAD"], dir.path(), LOCAL_TIMEOUT).unwrap_err();
        assert!(matches!(err, GitError::Failed { .. }), "{err}");
        assert!(err.to_string().contains("git rev-parse"), "{err}");
        let out = run_unchecked(&["rev-parse", "HEAD"], dir.path(), LOCAL_TIMEOUT).unwrap();
        assert!(!out.success);
    }
}
