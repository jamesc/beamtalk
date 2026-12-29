// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Process management for BEAM node lifecycle.
//!
//! **DDD Context:** REPL — Process Management

use beamtalk_cli::env::{BeamtalkPaths, Env};
use beamtalk_process::outln;
use std::ffi::OsString;
use std::io::{BufRead, BufReader, Read};
use std::path::Path;
use std::process::{Child, Stdio};
use std::sync::mpsc::{Receiver, RecvTimeoutError};
use std::time::{Duration, Instant};

use miette::{Context, IntoDiagnostic, Result, miette};
use tracing::{debug, info, warn};

use beamtalk_cli::repl_startup;

use super::{MAX_CONNECT_RETRIES, RETRY_DELAY_MS, ReplClient};
use crate::commands::cookie_env;
use crate::commands::slow_start::SlowStart;
use beamtalk_repl_protocol::handshake;

/// Start the BEAM node with REPL backend.
///
/// The BEAM node's working directory is `project_root` so that relative file
/// paths (e.g., `File lines: "data.csv"`) resolve correctly; it is spawned
/// outside it and moves in at boot (BT-5756, `repl_startup::ErlSpawnDir`).
#[allow(clippy::too_many_lines)] // BEAM node startup involves many sequential setup steps
pub(crate) fn start_beam_node(
    paths: &BeamtalkPaths,
    env: &Env,
    node_name: Option<&String>,
    project_root: &Path,
    extra_code_paths: &[std::path::PathBuf],
    config: &crate::commands::workspace::WorkspaceConfig<'_>,
) -> Result<ForegroundNode> {
    // ADR 0125 §3.1: the foreground REPL node loads the toolchain's `.beam`
    // files, which do not load below the support window's floor.
    crate::commands::build_stamp::require_usable_toolchain()?;

    // Find runtime directory - try multiple locations
    let repl_startup::DiscoveredRuntime {
        runtime_dir,
        layout,
        paths: beam_paths,
    } = repl_startup::discover_beam_paths()?;
    info!("Using runtime at: {}", runtime_dir.display());

    // Auto-build runtime if not compiled (dev mode only)
    if layout == repl_startup::RuntimeLayout::Dev && !beam_paths.runtime_ebin.exists() {
        info!("Building Beamtalk runtime...");
        let status = crate::commands::build::native::rebar3_tool_command(env)?
            .arg("compile")
            .current_dir(&runtime_dir)
            .status()
            .map_err(|e| miette!("Failed to build runtime: {e}"))?;

        if !status.success() {
            return Err(miette!(
                "Failed to build Beamtalk runtime{}",
                crate::commands::build::native::rebar3_restricted_env_hint()
            ));
        }
    }

    // In installed mode, runtime must already be present
    if layout == repl_startup::RuntimeLayout::Installed && !beam_paths.runtime_ebin.exists() {
        return Err(miette!(
            "Installed runtime not found at {}.\n\
            Reinstall Beamtalk using your original installation method, or set BEAMTALK_RUNTIME_DIR.",
            beam_paths.runtime_ebin.display()
        ));
    }

    // BT-7352: a node of another version would refuse this command.
    crate::commands::runtime_version::require_matching_runtime(env, &beam_paths)?;

    info!(
        "Starting BEAM node with REPL backend on port {}...",
        config.port
    );

    // Warn if stdlib is not compiled (directory may exist without .beam files)
    if !repl_startup::has_beam_files(&beam_paths.stdlib_ebin) {
        warn!("Stdlib not compiled — run `beamtalk build-stdlib` to enable stdlib classes in REPL");
    }

    // Validate the node name, then build the eval command using the shared builder
    if let Some(name) = node_name {
        // Reject names that could break out of the `-name`/`-sname` argument.
        if !name
            .chars()
            .all(|c| c.is_alphanumeric() || c == '_' || c == '-' || c == '@' || c == '.')
        {
            return Err(miette!(
                "Invalid node name '{name}': must contain only alphanumeric characters, underscores, hyphens, dots, or @"
            ));
        }
    }
    // BT-5418: the foreground node applies the project's per-evaluation
    // limits like a detached workspace does.
    let eval_cmd = format!(
        "{}{}",
        repl_startup::project_eval_limits_fragment(project_root),
        repl_startup::build_eval_cmd(
            config.port,
            config.bind_addr,
            config.log_level,
            config.root_package,
            repl_startup::ApplicationBoot {
                app: config.otp_app_name,
                needs: config.hex_dep_names,
                start: config.application,
                log: None
            },
        )
    );

    // Start erl with beamtalk_workspace running
    // The receive loop keeps the BEAM VM alive while REPL is running
    let mut args = repl_startup::beam_pa_args(&beam_paths);
    // Package ebin from auto-compile, as the detached-workspace path adds.
    args.extend(repl_startup::pa_args(extra_code_paths));

    // BT-5066: the console authenticates against `erlang:get_cookie()`, which
    // is the constant `nocookie` on a non-distributed node regardless of
    // `-setcookie`. So the foreground node always runs distributed (with a
    // generated name when none was given) under a per-process random cookie.
    // BT-5126 / BT-5185: the node boots with the cookie from a private
    // cookie home, never from argv (`-setcookie`, `ERL_AFLAGS` and
    // `-args_file` all land in `ps`); see `cookie_env`.
    let cookie = crate::commands::workspace::storage::generate_cookie();
    let cookie_home = cookie_env::CookieHome::new(&cookie)
        .into_diagnostic()
        .wrap_err("Failed to create the private cookie directory")?;
    args.extend(foreground_dist_args(env, node_name)?);

    // BT-5756: spawned outside the project, moving into it first thing (the
    // prelude reads the cwd as the project path); see `ErlSpawnDir`.
    let spawn_dir = repl_startup::ErlSpawnDir::for_project(env, project_root);
    args.push(OsString::from("-eval"));
    args.push(OsString::from(cookie_env::restore_then(&format!(
        "{}{eval_cmd}",
        spawn_dir.enter_fragment()
    ))));

    let mut cmd = beamtalk_process::erl::ErlCommand::node(env, paths.root().ok());
    cookie_home.apply(&mut cmd, env);
    cmd.arg("-noshell")
        .args(&args)
        // Redirect OTP default logger to stderr from boot. The startup
        // prelude removes the default handler, but there's a window between VM
        // start and the -eval code where early events (e.g. application startup
        // failures) would otherwise go to stdout and be parsed as protocol.
        .arg("-kernel")
        .arg("logger")
        .arg(repl_startup::KERNEL_LOGGER_STDERR)
        .current_dir(spawn_dir.cwd())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped());
    beamtalk_process::erl::null_stdin(&mut cmd);

    // Tell the compiler app where to find the compiler port binary and this command.
    // In installed mode, they live next to the beamtalk binary in bin/.
    // In dev mode, they live in target/{debug,release}/.
    beamtalk_cli::compiler_port::pin_node_binaries(&mut cmd, env);

    let (child, tether) = beamtalk_process::tether::spawn_node(&mut cmd)
        .map_err(|e| miette!("{}", beamtalk_process::erl::spawn_failure(env, "erl", &e)))?;

    Ok(ForegroundNode {
        guard: BeamChildGuard {
            child,
            _tether: tether,
        },
        cookie,
        cookie_home,
    })
}

/// A started foreground BEAM node plus the private cookie it was given.
pub(crate) struct ForegroundNode {
    pub(crate) guard: BeamChildGuard,
    /// Per-process random cookie; never `nocookie`.
    pub(crate) cookie: String,
    /// The private directory the node boots its cookie from; it removes it
    /// itself, and this removes whatever is left when the node is dropped.
    pub(crate) cookie_home: cookie_env::CookieHome,
}

/// VM flags that make the foreground node distributed under a private cookie:
/// the node name (generated when the user gave none) and loopback pin.
fn foreground_dist_args(env: &Env, node_name: Option<&String>) -> Result<Vec<OsString>> {
    // Distribution must be alive for the cookie to take effect, so an
    // unnamed node gets a generated name. Naming (and the loopback pin on the
    // distribution listener, BT-5067) is `node_name_args`'s single rule.
    let generated;
    let name = if let Some(name) = node_name {
        name.as_str()
    } else {
        generated = format!(
            "beamtalk_fg_{}_{}",
            std::process::id(),
            rand::random::<u32>()
        );
        generated.as_str()
    };
    node_name_args(env, name)
}

/// `erl` flags naming the foreground REPL node, plus the loopback pin on its
/// distribution listener (BT-5067). Distribution only exists once the node is
/// named, so the pin travels with the name.
fn node_name_args(env: &Env, name: &str) -> Result<Vec<OsString>> {
    let flag = if let Some((local, host)) = name.split_once('@') {
        // Full node name with host — always use -name
        if local.is_empty() || host.is_empty() {
            return Err(miette!(
                "Invalid node name '{name}': expected format 'name@host'"
            ));
        }
        "-name"
    } else if name.contains('.') {
        // FQDN without @ — use -name
        "-name"
    } else {
        // Simple short name — use -sname
        "-sname"
    };
    let mut args = vec![OsString::from(flag), OsString::from(name)];
    args.extend(
        beamtalk_process::erl::loopback_dist_args(env)
            .into_iter()
            .map(OsString::from),
    );
    Ok(args)
}

/// Connect to REPL backend with retries.
pub(crate) fn connect_with_retries(
    workspaces_root: &Path,
    host: &str,
    port: u16,
    cookie: &str,
) -> Result<ReplClient> {
    connect_with_retries_and_delay(
        workspaces_root,
        host,
        port,
        cookie,
        MAX_CONNECT_RETRIES,
        RETRY_DELAY_MS,
    )
}

/// [`connect_with_retries`]'s retry loop, parameterized on attempt count/delay
/// so tests can exhaust retries against a dead/unreachable port without
/// paying `MAX_CONNECT_RETRIES * RETRY_DELAY_MS` of real wall-clock time
/// (mirrors `client.rs`'s `reconnect_with_retries`).
fn connect_with_retries_and_delay(
    workspaces_root: &Path,
    host: &str,
    port: u16,
    cookie: &str,
    max_retries: u32,
    retry_delay_ms: u64,
) -> Result<ReplClient> {
    for attempt in 1..=max_retries {
        match ReplClient::connect(workspaces_root, host, port, cookie) {
            Ok(client) => return Ok(client),
            Err(e) => {
                // Another version stays one (BT-7352).
                let refused = handshake::version_mismatch(&e.to_string()).is_some();
                if refused || attempt == max_retries {
                    return Err(e);
                }
                std::thread::sleep(Duration::from_millis(retry_delay_ms));
            }
        }
    }
    Err(miette!("Failed to connect to REPL backend"))
}

/// Guard to ensure BEAM child process is killed on drop.
pub(crate) struct BeamChildGuard {
    /// The managed BEAM child process.
    pub(crate) child: Child,
    /// Ends it when no drop runs, because this process is killed.
    pub(crate) _tether: beamtalk_process::tether::Tether,
}

impl Drop for BeamChildGuard {
    /// Kill the BEAM child process and reap it to prevent zombies.
    fn drop(&mut self) {
        let _ = self.child.kill();
        // Wait to reap the process and prevent zombies
        let _ = self.child.wait();
    }
}

/// How long a node may take to start. Longer than its compiler has for its first
/// answer (`beamtalk_compiler_port`), so that the node can say that it got none.
const NODE_START_TIMEOUT: Duration = Duration::from_mins(1);

/// Read the port a BEAM node announces on its stdout, as `BEAMTALK_PORT:<port>`,
/// once it has started. A node that ends first or is not ready in time is killed,
/// and the error holds its exit status and the end of what it wrote: its own report
/// (`beamtalk_boot_report:failed/3`) goes to stderr, but some reasons of OTP's, such
/// as an epmd that does not answer, only to stdout. `cookie`, the node's, is left out.
///
/// A `BEAMTALK_NOTICE:` line before it is for the person: why the project's
/// application doesn't run (`beamtalk_workspace_application`, BT-7373).
///
/// Both outputs, if piped, are read until the node ends: with a full pipe, or
/// a closed one, it could not go on. Everything after the port is REPL traffic
/// over TCP.
pub(crate) fn read_port_from_child(child: &mut Child, cookie: &str) -> Result<u16> {
    read_port_within(child, cookie, NODE_START_TIMEOUT)
}

/// [`read_port_from_child`] with the time to wait.
fn read_port_within(child: &mut Child, cookie: &str, limit: Duration) -> Result<u16> {
    let stdout = child
        .stdout
        .take()
        .ok_or_else(|| miette!("Cannot read stdout from BEAM child process"))?;
    let stdout = read_lines(stdout);
    let stderr = drain_child_stderr(child, cookie);

    let deadline = Instant::now() + limit;
    let mut slow = SlowStart::new();
    let mut said = LastLines::default();
    let ended = loop {
        let left = deadline.saturating_duration_since(Instant::now());
        match stdout.recv_timeout(slow.quiet_for().map_or(left, |quiet| quiet.min(left))) {
            Ok(line) => {
                if let Some(notice) = line.strip_prefix("BEAMTALK_NOTICE:") {
                    outln!("{notice}");
                    continue;
                }
                if let Some(port_str) = line.strip_prefix("BEAMTALK_PORT:") {
                    let port = port_str
                        .trim()
                        .parse::<u16>()
                        .map_err(|_| miette!("Invalid port in BEAMTALK_PORT line: {port_str}"))?;
                    info!("BEAM node bound to port {port}");
                    return Ok(port);
                }
                said.push(&line.replace(cookie, HIDDEN_COOKIE));
            }
            Err(RecvTimeoutError::Timeout) if Instant::now() < deadline => {
                slow.waiting_for("the node to start its applications", None);
            }
            Err(RecvTimeoutError::Timeout) => break false,
            Err(RecvTimeoutError::Disconnected) => break true,
        }
    };

    if !ended {
        let _ = child.kill();
    }
    // A program the node had started can hold the pipe open and go on writing, so this
    // ends after a second.
    let deadline = Instant::now() + Duration::from_secs(1);
    let mut stderr_said = LastLines::default();
    if let Some(lines) = &stderr {
        while let Some(left) = deadline.checked_duration_since(Instant::now())
            && let Ok(line) = lines.recv_timeout(left)
        {
            stderr_said.push(&line);
        }
    }
    let what = if ended {
        // Its outputs close just before its status can be read.
        let status = loop {
            match child.try_wait() {
                Ok(None) if Instant::now() < deadline => {
                    std::thread::sleep(Duration::from_millis(5));
                }
                status => break status.ok().flatten(),
            }
        };
        let _ = child.kill();
        let status = status.map_or_else(String::new, |status| format!(" ({status})"));
        format!("ended before it was ready{status}")
    } else {
        format!("was not ready after {} seconds", limit.as_secs())
    };
    let said: Vec<String> = said.0.into_iter().chain(stderr_said.0).collect();
    Err(miette!("The BEAM node {what}.\n{}", said.join("\n")))
}

/// Stands for the cookie in an error message. Put in before a line is cut, so that no
/// part of the cookie is left.
const HIDDEN_COOKIE: &str = "<cookie>";

/// The end of a program's output, short enough for an error message.
#[derive(Default)]
struct LastLines(std::collections::VecDeque<String>);

impl LastLines {
    const LINES: usize = 20;
    const CHARS: usize = 300;

    fn push(&mut self, line: &str) {
        if line.trim().is_empty() {
            return;
        }
        if self.0.len() == Self::LINES {
            self.0.pop_front();
        }
        let cut = line.char_indices().nth(Self::CHARS);
        self.0.push_back(
            cut.map_or_else(|| line.to_string(), |(end, _)| format!("{}…", &line[..end])),
        );
    }
}

/// Read a child's stderr as [`read_lines`] does and log it (`tracing::debug`, so
/// `-v` or `RUST_LOG=debug` shows it): OTP logger output and VM diagnostics go
/// there. The cookie is in neither. `None` when it is not piped.
fn drain_child_stderr(child: &mut Child, cookie: &str) -> Option<Receiver<String>> {
    let stderr = child.stderr.take()?;
    let (tx, rx) = std::sync::mpsc::channel();
    let cookie = cookie.to_string();
    std::thread::spawn(move || {
        for_each_line(stderr, |line| {
            let line = line.replace(&cookie, HIDDEN_COOKIE);
            if !line.is_empty() {
                debug!(target: "beamtalk::beam_stderr", "{}", line);
            }
            let _ = tx.send(line);
        });
    });
    Some(rx)
}

/// The lines of `output`, read by a thread until it closes, also when nobody
/// receives them any more. The channel closes with it.
fn read_lines(output: impl Read + Send + 'static) -> Receiver<String> {
    let (tx, rx) = std::sync::mpsc::channel();
    std::thread::spawn(move || {
        for_each_line(output, |line| {
            let _ = tx.send(line);
        });
    });
    rx
}

/// Call `take` with each line of `output`; bytes that are no UTF-8 do not end it.
fn for_each_line(output: impl Read, mut take: impl FnMut(String)) {
    for line in BufReader::new(output).split(b'\n') {
        let Ok(line) = line else { break };
        take(
            String::from_utf8_lossy(&line)
                .trim_end_matches('\r')
                .to_string(),
        );
    }
}

/// Default REPL port (`0` = OS-assigned ephemeral port).
///
/// Using `0` eliminates port conflicts between multiple workspaces or other
/// services. Override with the `BEAMTALK_REPL_PORT` env var or `--port` flag.
pub(crate) const DEFAULT_REPL_PORT: u16 = 0;

/// Resolve the REPL port from CLI arg and environment variable.
/// Priority: CLI flag > `BEAMTALK_REPL_PORT` env var > default (0 = OS-assigned)
pub(crate) fn resolve_port(env: &Env, port_arg: Option<u16>) -> Result<u16> {
    if let Some(p) = port_arg {
        // CLI flag explicitly set
        Ok(p)
    } else if let Some(env_port) = env.var("BEAMTALK_REPL_PORT") {
        // Use env var if set
        env_port
            .parse()
            .map_err(|_| miette!("Invalid BEAMTALK_REPL_PORT: {env_port}"))
    } else {
        // Use default
        Ok(DEFAULT_REPL_PORT)
    }
}

/// Resolve the node name from CLI arg and environment variable.
/// Priority: CLI flag > `BEAMTALK_NODE_NAME` env var > None
pub(crate) fn resolve_node_name(env: &Env, node_arg: Option<String>) -> Option<String> {
    node_arg.or_else(|| env.var("BEAMTALK_NODE_NAME").map(str::to_string))
}

#[cfg(test)]
#[cfg(unix)]
mod tests {
    #[test]
    fn named_repl_node_pins_distribution_to_loopback() {
        let env = &beamtalk_cli::env::Env::from_process();
        let args: Vec<String> = node_name_args(env, "repl_node")
            .unwrap()
            .iter()
            .map(|a| a.to_string_lossy().into_owned())
            .collect();
        // An operator-exported ERL_EPMD_ADDRESS deliberately opts out.
        if env.var("ERL_EPMD_ADDRESS").is_none() {
            assert_eq!(
                args,
                [
                    "-sname",
                    "repl_node",
                    "-kernel",
                    "inet_dist_use_interface",
                    "{127,0,0,1}"
                ]
            );
        }
    }

    #[test]
    fn node_name_args_rejects_empty_host() {
        let env = &beamtalk_cli::env::Env::from_process();
        assert!(node_name_args(env, "a@").is_err());
    }

    use super::*;

    /// A node that does not get ready is ended, and what it said is in the error, also
    /// when something it started keeps its output open.
    #[cfg(unix)]
    #[test]
    fn a_node_that_is_not_ready_in_time_is_killed_and_says_why() {
        let mut child = std::process::Command::new("sh")
            .args([
                "-c",
                "echo 'no compiler' >&2; \
                 (i=0; while [ $i -lt 50 ]; do echo more; sleep 0.1; i=$((i+1)); done) >&2 & \
                 exec sleep 100",
            ])
            .stdout(Stdio::piped())
            .stderr(Stdio::piped())
            .spawn()
            .expect("spawn failed");

        let started = std::time::Instant::now();
        let err = read_port_within(&mut child, "c00kie", Duration::from_millis(500)).unwrap_err();
        assert!(started.elapsed() < Duration::from_secs(4), "it waited");
        assert!(err.to_string().contains("was not ready"), "got: {err}");
        assert!(err.to_string().contains("no compiler"), "got: {err}");
        let status = child.wait().expect("wait");
        assert_eq!(
            std::os::unix::process::ExitStatusExt::signal(&status),
            Some(libc::SIGKILL)
        );
    }

    /// BT-7115: OTP writes some reasons to stdout only. The error names the exit
    /// status and the end of the output, without the cookie and at a readable length.
    #[cfg(unix)]
    #[test]
    fn a_node_that_ends_at_its_start_says_why_and_with_which_status() {
        let error_of = |script: &str| {
            let mut child = std::process::Command::new("sh")
                .args(["-c", script])
                .stdout(Stdio::piped())
                .stderr(Stdio::piped())
                .spawn()
                .expect("spawn failed");
            read_port_from_child(&mut child, "c00kie")
                .unwrap_err()
                .to_string()
        };
        assert_eq!(
            error_of("echo 'register/listen error: econnrefused, c00kie'; exit 3"),
            "The BEAM node ended before it was ready (exit status: 3).\n\
             register/listen error: econnrefused, <cookie>"
        );
        assert!(error_of("kill -TERM $$").contains("signal: 15"));
        // The cookie lies across the place where a long line is cut.
        let cut = error_of("printf '%0297dc00kie' 0");
        assert!(!cut.contains("c00"), "{cut}");

        let long = error_of(
            "i=0; while [ $i -lt 99 ]; do echo \"line $i\"; i=$((i+1)); done; printf '%0999d' 0 >&2",
        );
        assert!(
            !long.contains("line 78\n") && long.contains("line 79\n"),
            "{long}"
        );
        assert!(
            long.contains("line 98\n0") && long.chars().count() < 600,
            "{long}"
        );
    }

    /// Otherwise a compiler that never answers would only ever show as a node that was
    /// not ready.
    #[test]
    fn a_node_may_start_for_longer_than_its_compiler_may_answer() {
        let source = include_str!(
            "../../../../../runtime/apps/beamtalk_compiler/src/beamtalk_compiler_port.erl"
        );
        let limit = source
            .split_once("-define(PORT_TIMEOUT_MS, ")
            .and_then(|(_, rest)| rest.split_once(')'))
            .and_then(|(ms, _)| ms.parse().ok())
            .map(Duration::from_millis)
            .expect("the limit in beamtalk_compiler_port.erl");
        assert!(NODE_START_TIMEOUT >= limit + Duration::from_secs(15));
    }

    /// What it returns is what it logs, and `-v` shows that (BT-7375).
    #[test]
    fn drain_child_stderr_hides_the_cookie() {
        let mut child = std::process::Command::new("sh")
            .args(["-c", "echo 'args: -setcookie c00kie' >&2"])
            .stderr(Stdio::piped())
            .spawn()
            .expect("Failed to spawn test child");

        let lines = drain_child_stderr(&mut child, "c00kie").expect("piped");
        assert_eq!(
            lines.iter().collect::<Vec<_>>(),
            [format!("args: -setcookie {HIDDEN_COOKIE}")]
        );
        let _ = child.wait();
    }

    #[test]
    fn drain_child_stderr_returns_none_without_pipe() {
        // Child with no stderr pipe → drain returns None.
        let mut child = std::process::Command::new("true")
            .stderr(Stdio::null())
            .spawn()
            .expect("Failed to spawn test child");

        assert!(drain_child_stderr(&mut child, "c00kie").is_none());
        let _ = child.wait();
    }

    #[test]
    fn read_port_from_child_parses_happy_path() {
        let mut child = std::process::Command::new("sh")
            .arg("-c")
            .arg("echo 'BEAMTALK_PORT:12345'")
            .stdout(Stdio::piped())
            .spawn()
            .expect("spawn failed");

        let port = read_port_from_child(&mut child, "c00kie").expect("should parse port");
        assert_eq!(port, 12345);
        let _ = child.wait();
    }

    #[test]
    fn read_port_from_child_skips_non_matching_lines() {
        // Port line appears after unrelated startup lines.
        let mut child = std::process::Command::new("sh")
            .arg("-c")
            .arg("printf 'some startup line\\nother line\\nBEAMTALK_PORT:8080\\n'")
            .stdout(Stdio::piped())
            .spawn()
            .expect("spawn failed");

        let port = read_port_from_child(&mut child, "c00kie")
            .expect("should parse port after non-matching lines");
        assert_eq!(port, 8080);
        let _ = child.wait();
    }

    #[test]
    fn read_port_from_child_rejects_invalid_port_number() {
        // The prefix matches but the port is not a valid u16 — must return an error.
        let mut child = std::process::Command::new("sh")
            .arg("-c")
            .arg("echo 'BEAMTALK_PORT:not_a_port'")
            .stdout(Stdio::piped())
            .spawn()
            .expect("spawn failed");

        let result = read_port_from_child(&mut child, "c00kie");
        let err = result.expect_err("expected error for non-numeric port");
        assert!(
            err.to_string()
                .contains("Invalid port in BEAMTALK_PORT line: not_a_port"),
            "got: {err}"
        );
        let _ = child.wait();
    }

    #[test]
    fn read_port_from_child_rejects_out_of_range_port() {
        // A number too large for u16 must also fail.
        let mut child = std::process::Command::new("sh")
            .arg("-c")
            .arg("echo 'BEAMTALK_PORT:99999'")
            .stdout(Stdio::piped())
            .spawn()
            .expect("spawn failed");

        let result = read_port_from_child(&mut child, "c00kie");
        let err = result.expect_err("expected error for out-of-range port");
        assert!(
            err.to_string()
                .contains("Invalid port in BEAMTALK_PORT line: 99999"),
            "got: {err}"
        );
        let _ = child.wait();
    }

    #[test]
    fn read_port_from_child_fails_without_stdout_pipe() {
        // When stdout is not piped, take() returns None → function returns an error.
        let mut child = std::process::Command::new("true")
            .stdout(Stdio::null())
            .spawn()
            .expect("spawn failed");

        let result = read_port_from_child(&mut child, "c00kie");
        let err = result.expect_err("expected error when stdout is not piped");
        assert!(err.to_string().contains("Cannot read stdout"), "got: {err}");
        let _ = child.wait();
    }

    #[test]
    fn resolve_port_uses_explicit_arg() {
        // CLI flag wins regardless of environment.
        let result = resolve_port(&Env::default(), Some(4242));
        assert_eq!(result.expect("should succeed"), 4242);
    }

    #[test]
    fn resolve_port_uses_env_var() {
        // Uses BEAMTALK_REPL_PORT=9090 when no CLI flag is given.
        let env = Env::from_pairs([("BEAMTALK_REPL_PORT", "9090")]);
        let result = resolve_port(&env, None);
        assert_eq!(result.expect("should succeed"), 9090);
    }

    #[test]
    fn resolve_port_rejects_invalid_env_var() {
        // Non-numeric BEAMTALK_REPL_PORT must produce an error.
        let env = Env::from_pairs([("BEAMTALK_REPL_PORT", "not_a_port")]);
        let result = resolve_port(&env, None);
        let err = result.expect_err("expected parse error for invalid env port");
        assert!(
            err.to_string()
                .contains("Invalid BEAMTALK_REPL_PORT: not_a_port"),
            "got: {err}"
        );
    }

    #[test]
    fn resolve_port_returns_default_without_arg_or_env() {
        // With no CLI flag and no env var, must return the OS-assigned sentinel (0).
        let result = resolve_port(&Env::default(), None);
        assert_eq!(result.expect("should succeed"), DEFAULT_REPL_PORT);
    }

    #[test]
    fn resolve_node_name_returns_explicit_arg() {
        let result = resolve_node_name(&Env::default(), Some("mynode".to_string()));
        assert_eq!(result, Some("mynode".to_string()));
    }

    #[test]
    fn resolve_node_name_falls_back_to_env_var() {
        let env = Env::from_pairs([("BEAMTALK_NODE_NAME", "envnode")]);
        let result = resolve_node_name(&env, None);
        assert_eq!(result, Some("envnode".to_string()));
    }

    #[test]
    fn resolve_node_name_returns_none_when_nothing_set() {
        let result = resolve_node_name(&Env::default(), None);
        assert_eq!(result, None);
    }

    #[test]
    fn resolve_node_name_prefers_explicit_arg_over_env() {
        let env = Env::from_pairs([("BEAMTALK_NODE_NAME", "envnode")]);
        let result = resolve_node_name(&env, Some("clinode".to_string()));
        assert_eq!(result, Some("clinode".to_string()));
    }

    #[test]
    fn foreground_dist_args_generates_name() {
        let env = &beamtalk_cli::env::Env::from_process();
        let args = foreground_dist_args(env, None).unwrap();
        assert_eq!(args[0], OsString::from("-sname"));
        assert!(args[1].to_string_lossy().starts_with("beamtalk_fg_"));
        // The cookie never travels in these args (BT-5126).
        assert!(!args.iter().any(|a| a == "-setcookie" || a == "-args_file"));
    }

    /// BT-5126, real node: the foreground REPL node boots (it can only serve
    /// the console after adopting its cookie), and neither `ps` nor
    /// `/proc/<pid>/cmdline` shows that cookie.
    #[cfg(unix)]
    #[test]
    #[ignore = "integration test — requires Erlang/OTP runtime"]
    fn foreground_node_cookie_not_visible_in_ps() {
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let env = &crate::commands::test_support::node_env();
        let project = crate::commands::test_support::stable_project_dir();
        let config = crate::commands::workspace::WorkspaceConfig {
            port: 0,
            bind_addr: Some(std::net::Ipv4Addr::LOCALHOST),
            auto_cleanup: false,
            max_idle_seconds: None,
            log_level: "error",
            otp_app_name: None,
            root_package: None,
            hex_dep_names: &[],
            application: repl_startup::ApplicationStart::Optional,
            caller_env: false,
            pass_env: &[],
        };
        let ForegroundNode {
            mut guard,
            cookie,
            cookie_home: _cookie_home,
        } = start_beam_node(paths, env, None, &project, &[], &config).unwrap();
        let port = read_port_from_child(&mut guard.child, "c00kie");
        let pid = guard.child.id();
        let checked = std::panic::catch_unwind(|| {
            beamtalk_workspace::test_argv::assert_not_in_argv(pid, &cookie);
        });
        drop(guard);
        port.expect("foreground node must report its port");
        checked.unwrap();
    }

    #[test]
    fn foreground_dist_args_keeps_explicit_node_name() {
        let env = &beamtalk_cli::env::Env::from_process();
        let n = "ws@host.example.com".to_string();
        let args = foreground_dist_args(env, Some(&n)).unwrap();
        assert_eq!(args[0], OsString::from("-name"));
        assert_eq!(args[1], OsString::from("ws@host.example.com"));
    }

    // --- connect_with_retries_and_delay ---

    #[test]
    fn connect_with_retries_exhausts_and_returns_last_error() {
        // `closed_port` never has a listener (BT-4058), so every connect
        // attempt fails fast (connection refused) rather than timing out —
        // with no bind/drop window for a parallel test to steal the port
        // through. Small retry count/delay so the exhausted-retries branch
        // is exercised without paying MAX_CONNECT_RETRIES * RETRY_DELAY_MS
        // of real wall-clock time (mirrors client.rs's
        // reconnect_with_retries_exhausts_* tests).
        let result = connect_with_retries_and_delay(
            &crate::commands::test_support::empty_workspaces_root(),
            "127.0.0.1",
            crate::commands::test_support::closed_port(),
            "cookie",
            2,
            5,
        );
        let Err(err) = result else {
            panic!("expected connection failure to propagate");
        };
        // The last attempt's own error propagates, not the loop's generic
        // fallback message.
        assert!(
            !err.to_string()
                .contains("Failed to connect to REPL backend"),
            "got: {err}"
        );
    }

    /// BT-7352: another version stays one, so there is no second try.
    #[test]
    fn connect_with_retries_ends_at_the_first_version_mismatch() {
        use crate::commands::test_support::{
            OTHER_VERSION, empty_workspaces_root, spawn_counting_auth_error_server,
        };

        let (port, refused) = spawn_counting_auth_error_server(OTHER_VERSION);
        let root = empty_workspaces_root();
        let result = connect_with_retries_and_delay(&root, "127.0.0.1", port, "cookie", 5, 5);
        let Err(err) = result else {
            panic!("a node of another version refuses the connection");
        };
        assert!(err.to_string().contains("Version mismatch"), "got: {err}");
        assert_eq!(refused.load(std::sync::atomic::Ordering::SeqCst), 1);
    }
}
