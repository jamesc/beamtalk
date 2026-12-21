// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! `ssh://` on `beamtalk repl`, `beamtalk workspace attach` and
//! `beamtalk-mcp --remote` (ADR 0165, BT-6552).
//!
//! Most tests run `ssh` as `tests/fixtures/ssh_stub.sh` (through
//! `BEAMTALK_SSH_COMMAND`): it checks the argument vector, then runs the
//! remote command string here through `sh -c`, as sshd hands it to a login
//! shell. The remote program is this build's binary (`--remote-command` or
//! `BEAMTALK_REMOTE_COMMAND`), so the "remote" half is the real tool.
//!
//! - The argv, hint and refusal tests start no workspace and run in the fast
//!   tier.
//! - The round trips (`repl`, `workspace attach`, `beamtalk-mcp --start`) boot
//!   a workspace, and one test runs against a private, unprivileged `sshd` on
//!   localhost. They are in the slow tier (`slow_cli_test_names` in the
//!   Justfile: `just test-cli-slow`, and `full-env.yml` in CI). The `sshd` test
//!   prints why and passes when no `sshd` is installed.
//!
//! Unix only: the stub is a POSIX shell script, and the remote side of an
//! `ssh://` address must be a POSIX shell (ADR 0165 §2).
#![cfg(unix)]

use crate::cli_common;
use crate::cli_mcp_start::McpClient;

use std::ffi::OsString;
use std::fmt::Write as _;
use std::path::{Path, PathBuf};
use std::time::Duration;

/// The stub `ssh` script.
fn stub_script() -> PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/fixtures/ssh_stub.sh")
}

/// `BEAMTALK_SSH_COMMAND` that runs the stub.
fn stub_ssh_command() -> String {
    format!("sh '{}'", stub_script().display())
}

/// A temp directory holding the stub's argv log; [`StubLog::lines`] reads it.
struct StubLog {
    dir: tempfile::TempDir,
}

impl StubLog {
    fn new() -> Self {
        Self {
            dir: tempfile::tempdir().expect("tempdir"),
        }
    }

    fn path(&self) -> PathBuf {
        self.dir.path().join("argv")
    }

    /// The argv the stub received, or `None` if it never ran.
    fn lines(&self) -> Option<Vec<String>> {
        std::fs::read_to_string(self.path())
            .ok()
            .map(|s| s.lines().map(str::to_string).collect())
    }

    /// The environment that points `ssh` at the stub and logs its argv here.
    fn env(&self) -> Vec<(&'static str, OsString)> {
        vec![
            ("BEAMTALK_SSH_COMMAND", stub_ssh_command().into()),
            ("SSH_STUB_LOG", self.path().into()),
        ]
    }
}

/// The `beamtalk-mcp` built beside this `beamtalk`.
fn beamtalk_mcp_binary() -> PathBuf {
    beamtalk_workspace::resolve_sibling_binary("beamtalk-mcp")
        .expect("beamtalk-mcp binary not found; run `cargo build` first")
}

/// `beamtalk-mcp` with the subprocess-test environment.
fn beamtalk_mcp() -> assert_cmd::Command {
    let mut cmd = assert_cmd::Command::new(beamtalk_mcp_binary());
    cmd.envs(cli_common::test_env()).env_remove("RUST_LOG");
    cmd
}

/// An absolute remote path as an `ssh://` address path: `//abs/dir`.
fn abs_address(host: &str, dir: &Path) -> String {
    format!("ssh://{host}/{}", dir.display())
}

fn stderr_of(out: &std::process::Output) -> String {
    String::from_utf8_lossy(&out.stderr).into_owned()
}

fn both(out: &std::process::Output) -> String {
    format!(
        "--- stdout ---\n{}\n--- stderr ---\n{}",
        String::from_utf8_lossy(&out.stdout),
        stderr_of(out)
    )
}

// --- argv shapes (fast) -------------------------------------------------

/// `beamtalk repl ssh://u@h:2222/src/sicp` sends `-C 'src/sicp' repl` and the
/// options given, with `-T` for a piped stdin.
#[test]
fn repl_address_runs_beamtalk_c_dir_repl_remotely() {
    let log = StubLog::new();
    let out = cli_common::beamtalk()
        .envs(log.env())
        .env("SSH_STUB_EXIT", "0")
        .args(["repl", "ssh://u@h:2222/src/sicp", "--workspace", "w1"])
        .write_stdin("")
        .output()
        .expect("run beamtalk repl ssh://");
    assert_eq!(out.status.code(), Some(0), "{}", both(&out));
    assert_eq!(
        log.lines().expect("the stub ran"),
        [
            "-T",
            "-p",
            "2222",
            "-o",
            "ServerAliveInterval=15",
            "--",
            "u@h",
            "'beamtalk' '-C' 'src/sicp' 'repl' '--workspace' 'w1'",
        ]
    );
}

/// `workspace attach ssh://h/<name>` sends the name after `--`, with no `-C`,
/// and `--remote-command` names the remote program.
#[test]
fn attach_address_runs_workspace_attach_with_the_name_after_double_dash() {
    let log = StubLog::new();
    let out = cli_common::beamtalk()
        .envs(log.env())
        .env("SSH_STUB_EXIT", "0")
        .args([
            "workspace",
            "attach",
            "ssh://build-01/-odd'name",
            "--remote-command",
            "~/.cargo/bin/beamtalk",
        ])
        .write_stdin("")
        .output()
        .expect("run beamtalk workspace attach ssh://");
    assert_eq!(out.status.code(), Some(0), "{}", both(&out));
    assert_eq!(
        log.lines().expect("the stub ran"),
        [
            "-T",
            "-o",
            "ServerAliveInterval=15",
            "--",
            "build-01",
            r#""$HOME"/'.cargo/bin/beamtalk' 'workspace' 'attach' '--' '-odd'\''name'"#,
        ]
    );
}

/// `beamtalk-mcp --remote ssh://h/api --start --allow-outside-project` runs
/// `beamtalk-mcp -C 'api' --start --allow-outside-project` with `-T` and
/// `BatchMode=yes`; `BEAMTALK_REMOTE_COMMAND` names the remote program.
#[test]
fn mcp_remote_runs_beamtalk_mcp_c_dir_with_its_options_in_batch_mode() {
    let log = StubLog::new();
    let out = beamtalk_mcp()
        .envs(log.env())
        .env("SSH_STUB_EXIT", "0")
        .env("BEAMTALK_REMOTE_COMMAND", "/opt/bt/bin/beamtalk-mcp")
        .args([
            "--remote",
            "ssh://me@devbox/api",
            "--start",
            "--allow-outside-project",
        ])
        .write_stdin("")
        .output()
        .expect("run beamtalk-mcp --remote");
    assert_eq!(out.status.code(), Some(0), "{}", both(&out));
    assert_eq!(
        log.lines().expect("the stub ran"),
        [
            "-T",
            "-o",
            "BatchMode=yes",
            "-o",
            "ServerAliveInterval=15",
            "--",
            "me@devbox",
            "'/opt/bt/bin/beamtalk-mcp' '-C' 'api' '--start' '--allow-outside-project'",
        ]
    );
}

// --- refusals and hints (fast) -------------------------------------------

/// A hostile address is refused with the parser's message and status 2, and
/// `ssh` (the stub) never runs, on all three entry points.
#[test]
fn hostile_address_is_refused_before_ssh_runs() {
    let hostile = "ssh://-oProxyCommand=touch${IFS}pwned/a";
    let runs: [(&str, Vec<&str>); 3] = [
        ("repl", vec!["repl", hostile]),
        ("attach", vec!["workspace", "attach", hostile]),
        ("mcp", vec!["--remote", hostile]),
    ];
    for (what, args) in runs {
        let log = StubLog::new();
        let mut cmd = if what == "mcp" {
            beamtalk_mcp()
        } else {
            cli_common::beamtalk()
        };
        let out = cmd
            .envs(log.env())
            .args(&args)
            .write_stdin("")
            .output()
            .expect("run");
        assert_eq!(out.status.code(), Some(2), "{what}: {}", both(&out));
        assert!(
            stderr_of(&out).contains("Error: not a valid ssh address: host may not start with '-'"),
            "{what}: {}",
            both(&out)
        );
        assert_eq!(log.lines(), None, "{what}: the stub ran");
    }
}

/// `beamtalk repl <not ssh://>` is a usage error, not a local REPL.
#[test]
fn repl_positional_that_is_not_ssh_is_refused() {
    let out = cli_common::beamtalk()
        .args(["repl", "devbox:/src/x"])
        .write_stdin("")
        .output()
        .expect("run");
    assert_eq!(out.status.code(), Some(2), "{}", both(&out));
    assert!(
        stderr_of(&out).contains("it must start with ssh://"),
        "{}",
        both(&out)
    );
}

/// `--remote-command` without an `ssh://` name is an error, not ignored.
#[test]
fn attach_remote_command_needs_an_ssh_name() {
    let out = cli_common::beamtalk()
        .args(["workspace", "attach", "local-ws", "--remote-command", "x"])
        .output()
        .expect("run");
    assert!(!out.status.success(), "{}", both(&out));
    assert!(
        stderr_of(&out).contains("only applies to an ssh:// workspace address"),
        "{}",
        both(&out)
    );
}

/// Exit 127 (the remote shell found no program): the remote shell's message,
/// then Beamtalk's hint, and the status passed on.
#[test]
fn remote_program_missing_shows_the_127_hint() {
    let log = StubLog::new();
    let out = cli_common::beamtalk()
        .envs(log.env())
        .args([
            "repl",
            "ssh://stub/x",
            "--remote-command",
            "/nonexistent/bin/beamtalk",
        ])
        .write_stdin("")
        .output()
        .expect("run");
    assert_eq!(out.status.code(), Some(127), "{}", both(&out));
    let stderr = stderr_of(&out);
    let hint = stderr
        .find("Hint: `/nonexistent/bin/beamtalk` was not found on stub (exit 127)")
        .unwrap_or_else(|| panic!("no 127 hint\n{}", both(&out)));
    // The remote shell's own message comes first.
    assert!(
        stderr[..hint].contains("/nonexistent/bin/beamtalk"),
        "{}",
        both(&out)
    );
}

/// Exit 255 (ssh itself failed): the hint, which for MCP mentions `BatchMode`.
#[test]
fn ssh_failure_shows_the_255_hint() {
    let log = StubLog::new();
    let out = cli_common::beamtalk()
        .envs(log.env())
        .env("SSH_STUB_EXIT", "255")
        .args(["workspace", "attach", "ssh://box/w"])
        .write_stdin("")
        .output()
        .expect("run");
    assert_eq!(out.status.code(), Some(255), "{}", both(&out));
    assert!(
        stderr_of(&out).contains(
            "Hint: ssh to box failed (exit 255). Check that `ssh box` connects on its own"
        ),
        "{}",
        both(&out)
    );

    let out = beamtalk_mcp()
        .envs(log.env())
        .env("SSH_STUB_EXIT", "255")
        .args(["--remote", "ssh://box:2200/api"])
        .write_stdin("")
        .output()
        .expect("run");
    assert_eq!(out.status.code(), Some(255), "{}", both(&out));
    assert!(
        stderr_of(&out).contains(
            "Hint: ssh to box failed (exit 255). MCP runs ssh with BatchMode=yes, so \
             connect once with `ssh -p 2200 box`"
        ),
        "{}",
        both(&out)
    );
}

/// No `ssh` program: Beamtalk's own error and hint, before anything runs.
#[test]
fn missing_ssh_program_is_reported() {
    let out = cli_common::beamtalk()
        .env("BEAMTALK_SSH_COMMAND", "/nonexistent/ssh")
        .args(["repl", "ssh://box/x"])
        .write_stdin("")
        .output()
        .expect("run");
    assert_eq!(out.status.code(), Some(1), "{}", both(&out));
    let stderr = stderr_of(&out);
    assert!(
        stderr.contains("Error: cannot run ssh: no `/nonexistent/ssh` program on PATH")
            && stderr.contains("Hint: check BEAMTALK_SSH_COMMAND"),
        "{}",
        both(&out)
    );
}

// --- round trips through the stub (slow) ----------------------------------

/// What the REPL tests pipe: an evaluation, then end of input.
const PIPED_KEYSTROKES: &str = "6 * 7\r";

/// Assert a piped REPL session answered `6 * 7` with 42 on a line of its own
/// and exited 0.
fn assert_answered_42(what: &str, out: &std::process::Output) {
    assert_eq!(out.status.code(), Some(0), "{what}: {}", both(out));
    assert!(
        String::from_utf8_lossy(&out.stdout)
            .lines()
            .any(|l| l.trim() == "42"),
        "{what}: `6 * 7` was not answered with 42\n{}",
        both(out)
    );
}

/// `beamtalk repl ssh://stub//<project>`: the remote `beamtalk -C <project>
/// repl` starts the project's workspace, evaluates piped input and exits 0 at
/// end of input.
#[test]
fn repl_over_stub_ssh_evaluates_and_exits_cleanly() {
    let project = cli_common::fixture_project();
    let _stop = cli_common::WorkspaceStopGuard {
        project_dir: project.path().to_path_buf(),
        name: None,
    };
    let log = StubLog::new();
    let out = cli_common::beamtalk()
        .envs(log.env())
        .env("BEAMTALK_REMOTE_COMMAND", cli_common::beamtalk_binary())
        .args(["repl", &abs_address("stub", project.path())])
        .write_stdin(PIPED_KEYSTROKES)
        .timeout(Duration::from_mins(4))
        .output()
        .expect("run beamtalk repl ssh://");
    assert_answered_42("repl ssh://stub", &out);
}

/// `beamtalk workspace attach ssh://stub/<name>` to a running workspace.
#[test]
fn attach_over_stub_ssh_reaches_a_running_workspace() {
    let project = cli_common::fixture_project();
    let name = format!("sshattach-{}", std::process::id());
    let _stop = cli_common::WorkspaceStopGuard {
        project_dir: project.path().to_path_buf(),
        name: Some(name.clone()),
    };
    let created = cli_common::beamtalk()
        .current_dir(project.path())
        .args(["workspace", "create", &name, "--background"])
        .timeout(Duration::from_mins(3))
        .output()
        .expect("run beamtalk workspace create");
    assert!(created.status.success(), "{}", both(&created));

    let log = StubLog::new();
    let out = cli_common::beamtalk()
        .envs(log.env())
        .env("BEAMTALK_REMOTE_COMMAND", cli_common::beamtalk_binary())
        .args(["workspace", "attach", &format!("ssh://stub/{name}")])
        .write_stdin(PIPED_KEYSTROKES)
        .timeout(Duration::from_mins(2))
        .output()
        .expect("run beamtalk workspace attach ssh://");
    assert_answered_42("workspace attach ssh://stub", &out);
}

/// `beamtalk-mcp --remote ssh://stub//<project> --start`, driven by an MCP
/// client: `initialize`, one `evaluate`, and end of output after stdin closes.
#[test]
fn mcp_remote_over_stub_ssh_answers_a_tool_call() {
    let project = cli_common::fixture_project();
    let _stop = cli_common::WorkspaceStopGuard {
        project_dir: project.path().to_path_buf(),
        name: None,
    };
    let log = StubLog::new();
    let mut env = log.env();
    env.push(("BEAMTALK_REMOTE_COMMAND", beamtalk_mcp_binary().into()));
    // The stub starts the remote command in a directory with no project, as
    // ssh starts it in the home directory: only `-C` puts it in the project.
    let elsewhere = tempfile::tempdir().expect("tempdir");
    env.push(("SSH_STUB_HOME", elsewhere.path().into()));
    let address = abs_address("stub", project.path());
    let bin_dir = cli_common::beamtalk_binary()
        .parent()
        .expect("beamtalk has a parent dir")
        .to_path_buf();
    let mut mcp = McpClient::spawn(
        elsewhere.path(),
        &bin_dir,
        &["--remote", &address, "--start"],
        &env,
    );
    mcp.send(
        r#"{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"2024-11-05","capabilities":{},"clientInfo":{"name":"bt-ssh","version":"0"}}}"#,
    );
    let init = mcp.reply(1, Duration::from_secs(150));
    assert!(init.get("error").is_none(), "initialize failed: {init}");
    mcp.send(r#"{"jsonrpc":"2.0","method":"notifications/initialized"}"#);
    mcp.send(
        r#"{"jsonrpc":"2.0","id":2,"method":"tools/call","params":{"name":"evaluate","arguments":{"code":"6 * 7"}}}"#,
    );
    let eval = mcp.reply(2, Duration::from_mins(1));
    assert_eq!(
        eval["result"]["isError"],
        serde_json::Value::Bool(false),
        "evaluate: {eval}"
    );
    assert!(
        eval["result"]["content"][0]["text"]
            .as_str()
            .unwrap_or_default()
            .contains("42"),
        "unexpected evaluate result: {eval}"
    );
    mcp.close_and_expect_eof(Duration::from_secs(30));
}

// --- a real sshd (slow) ----------------------------------------------------

/// A private `sshd` on a free localhost port, run as the current user with its
/// own host key, client key and `authorized_keys` in a temp directory, so it
/// needs no root and touches nothing in `~/.ssh`. Killed on drop.
struct PrivateSshd {
    dir: tempfile::TempDir,
    port: u16,
    child: std::process::Child,
}

impl PrivateSshd {
    /// The `sshd` binary, or why the test cannot run here.
    fn find() -> Result<PathBuf, String> {
        let candidates = [
            "/usr/sbin/sshd",
            "/usr/local/sbin/sshd",
            "/opt/homebrew/sbin/sshd",
        ];
        let sshd = candidates
            .iter()
            .map(PathBuf::from)
            .find(|p| p.is_file())
            .ok_or_else(|| format!("no sshd at {}", candidates.join(", ")))?;
        for tool in ["ssh", "ssh-keygen"] {
            let found = std::process::Command::new(tool).arg("-V").output().is_ok();
            if !found {
                return Err(format!("no `{tool}` on PATH"));
            }
        }
        Ok(sshd)
    }

    /// Start it. `Err` (a reason to skip) when sshd run as root finds no
    /// privilege separation directory, which only a package's service setup
    /// creates, or (off Linux) exits before it listens.
    fn start(sshd: &Path) -> Result<Self, String> {
        let dir = tempfile::tempdir().expect("tempdir");
        let d = dir.path();
        for key in ["host_key", "client_key"] {
            let status = std::process::Command::new("ssh-keygen")
                .args(["-q", "-t", "ed25519", "-N", "", "-f"])
                .arg(d.join(key))
                .status()
                .expect("run ssh-keygen");
            assert!(status.success(), "ssh-keygen {key}");
        }
        std::fs::copy(d.join("client_key.pub"), d.join("authorized_keys"))
            .expect("write authorized_keys");
        let port = std::net::TcpListener::bind("127.0.0.1:0")
            .and_then(|l| l.local_addr())
            .expect("pick a free port")
            .port();
        let config = format!(
            "Port {port}\nListenAddress 127.0.0.1\nHostKey {d}/host_key\n\
             AuthorizedKeysFile {d}/authorized_keys\nPidFile {d}/sshd.pid\n\
             UsePAM no\nStrictModes no\nPasswordAuthentication no\n\
             KbdInteractiveAuthentication no\nPermitRootLogin prohibit-password\n",
            d = d.display()
        );
        std::fs::write(d.join("sshd_config"), config).expect("write sshd_config");
        let mut child = std::process::Command::new(sshd)
            .args(["-D", "-e", "-f"])
            .arg(d.join("sshd_config"))
            .stderr(std::fs::File::create(d.join("sshd.log")).expect("sshd.log"))
            .spawn()
            .expect("spawn sshd");
        let deadline = std::time::Instant::now() + Duration::from_secs(10);
        while std::net::TcpStream::connect(("127.0.0.1", port)).is_err() {
            let log = || std::fs::read_to_string(d.join("sshd.log")).unwrap_or_default();
            // CI runs this on Linux (full-env.yml), where an sshd that will
            // not start is a failure. Run as root it needs the privilege
            // separation directory only the package's service creates; on
            // macOS a user's sshd may be refused for other local reasons.
            if child.try_wait().ok().flatten().is_some()
                && (log().contains("privilege separation directory") || !cfg!(target_os = "linux"))
            {
                return Err(format!("sshd did not start: {}", log().trim()));
            }
            assert!(
                std::time::Instant::now() < deadline,
                "sshd did not listen on {port}: {}",
                std::fs::read_to_string(d.join("sshd.log")).unwrap_or_default()
            );
            std::thread::sleep(Duration::from_millis(50)); // sleep: wait for sshd to listen
        }
        Ok(Self { dir, port, child })
    }

    /// `BEAMTALK_SSH_COMMAND` for this server: its client key, a throwaway
    /// `known_hosts`, and no user config.
    fn ssh_command(&self) -> String {
        let d = self.dir.path().display();
        format!(
            "ssh -F /dev/null -i '{d}/client_key' -o IdentitiesOnly=yes \
             -o UserKnownHostsFile='{d}/known_hosts' -o StrictHostKeyChecking=accept-new"
        )
    }

    /// A remote program that sets `env` and then runs `program`. A session's
    /// environment is sshd's and the login shell's (`PATH` from its rc files,
    /// not the runner's, so no `erl` from `setup-beam`), so the test
    /// environment travels in the program rather than through sshd.
    fn remote_program(&self, program: &Path, env: &[(&str, OsString)]) -> PathBuf {
        let quote = |s: &str| format!("'{}'", s.replace('\'', r"'\''"));
        let mut script = String::from("#!/bin/sh\n");
        for (name, value) in env {
            let _ = writeln!(script, "export {name}={}", quote(&value.to_string_lossy()));
        }
        let _ = writeln!(script, "exec {} \"$@\"", quote(&program.to_string_lossy()));
        let path = self.dir.path().join("remote-beamtalk");
        std::fs::write(&path, script).expect("write the remote program");
        std::fs::set_permissions(&path, std::os::unix::fs::PermissionsExt::from_mode(0o755))
            .expect("chmod the remote program");
        path
    }

    fn log(&self) -> String {
        std::fs::read_to_string(self.dir.path().join("sshd.log")).unwrap_or_default()
    }
}

impl Drop for PrivateSshd {
    fn drop(&mut self) {
        let _ = self.child.kill();
        let _ = self.child.wait();
    }
}

/// `beamtalk repl ssh://<me>@127.0.0.1:<port>//<project>` against a real
/// `sshd`: an evaluation round trip and a clean exit. Prints why and passes
/// when this machine has no `sshd`.
#[test]
fn repl_over_a_real_sshd_on_localhost() {
    let sshd = match PrivateSshd::find() {
        Ok(sshd) => sshd,
        Err(why) => {
            eprintln!("SKIPPED repl_over_a_real_sshd_on_localhost: {why} (install openssh-server)");
            return;
        }
    };
    let project = cli_common::fixture_project();
    let _stop = cli_common::WorkspaceStopGuard {
        project_dir: project.path().to_path_buf(),
        name: None,
    };
    let server = match PrivateSshd::start(&sshd) {
        Ok(server) => server,
        Err(why) => {
            eprintln!("SKIPPED repl_over_a_real_sshd_on_localhost: {why}");
            return;
        }
    };
    // The account sshd runs as, which is the only one it can log in.
    let id = std::process::Command::new("id")
        .arg("-un")
        .output()
        .expect("run id -un");
    let user = String::from_utf8_lossy(&id.stdout).trim().to_string();
    assert!(
        id.status.success() && !user.is_empty(),
        "`id -un` gave no user name: {}",
        stderr_of(&id)
    );
    // The remote `beamtalk` runs with the test environment and this `PATH`
    // (for `erl`), as the stub-run tests' remote side does.
    let mut env: Vec<(&str, OsString)> = cli_common::test_env();
    env.push(("PATH", std::env::var_os("PATH").unwrap_or_default()));
    if let Some(home) = std::env::var_os("HOME") {
        env.push(("HOME", home));
    }
    let remote = server.remote_program(&cli_common::beamtalk_binary(), &env);
    let address = format!(
        "ssh://{user}@127.0.0.1:{}/{}",
        server.port,
        project.path().display()
    );
    let out = cli_common::beamtalk()
        .env("BEAMTALK_SSH_COMMAND", server.ssh_command())
        .args(["repl", &address, "--remote-command"])
        .arg(&remote)
        .write_stdin(PIPED_KEYSTROKES)
        .timeout(Duration::from_mins(4))
        .output()
        .expect("run beamtalk repl ssh://");
    if out.status.code() != Some(0) {
        eprintln!("--- sshd log ---\n{}", server.log());
    }
    assert_answered_42("repl ssh:// (real sshd)", &out);
}

// --- Ctrl-C while waiting (fast) ------------------------------------------

/// ADR 0165 §2: while ssh runs, the parent ignores `SIGINT`, so Ctrl-C ends
/// only `ssh` and the parent exits with ssh's status. The "ssh" here ignores
/// `SIGINT` itself and exits 255 when told to (as a local ssh without a
/// terminal does on Ctrl-C); a `SIGINT` sent to the parent alone while it
/// waits must not end the parent, and no "ssh failed" hint follows it.
#[test]
fn sigint_to_the_parent_while_ssh_runs_does_not_end_it() {
    let dir = tempfile::tempdir().expect("tempdir");
    let ssh = format!(
        r#"sh -c 'trap "" INT; touch "$0/ready"; while [ ! -e "$0/go" ]; do sleep 0.05; done; exit 255' '{}'"#,
        dir.path().display()
    );
    let mut parent = cli_common::beamtalk_std()
        .env("BEAMTALK_SSH_COMMAND", ssh)
        .args(["repl", "ssh://box/x"])
        .stdin(std::process::Stdio::null())
        .stdout(std::process::Stdio::null())
        .stderr(std::process::Stdio::piped())
        .spawn()
        .expect("spawn beamtalk repl ssh://");
    let deadline = std::time::Instant::now() + Duration::from_secs(30);
    while !dir.path().join("ready").exists() {
        assert!(std::time::Instant::now() < deadline, "ssh never started");
        std::thread::sleep(Duration::from_millis(20)); // sleep: wait for the stand-in ssh to start
    }
    // The parent catches SIGINT from before the spawn, so the handler is in
    // place once the stand-in ssh has started.
    let pid = libc::pid_t::try_from(parent.id()).expect("pid fits");
    // SAFETY: kill(2) takes plain integers; `pid` is our unwaited child.
    let sent = unsafe { libc::kill(pid, libc::SIGINT) };
    assert_eq!(sent, 0, "SIGINT the parent");
    std::thread::sleep(Duration::from_millis(200)); // sleep: give a default SIGINT time to end the parent
    assert!(
        parent.try_wait().expect("try_wait").is_none(),
        "SIGINT ended the parent while ssh was running"
    );
    std::fs::write(dir.path().join("go"), "").expect("write go");
    let out = parent.wait_with_output().expect("wait");
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert_eq!(
        out.status.code(),
        Some(255),
        "the parent exits with ssh's status\n{stderr}"
    );
    assert!(
        !stderr.contains("Hint:"),
        "no failure hint after Ctrl-C\n{stderr}"
    );
}
