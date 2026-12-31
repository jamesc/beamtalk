// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! End-to-end test framework for Beamtalk language features.
//!
//! This module provides a test harness that validates the complete compilation
//! and execution pipeline by connecting to the REPL via TCP socket.
//!
//! # Test Case Format
//!
//! Test cases are `.btscript` files with expected output annotations. Each expression
//! is followed by a comment showing the expected result:
//!
//! ```text
//! 3 + 4
//! // => 7
//!
//! [:x | x + 1] value: 5
//! // => 6
//! ```
//!
//! # Running Tests
//!
//! This test is `#[ignore]` by default due to slow startup (~50s).
//!
//! ```bash
//! # Recommended: Use Just
//! just test-repl-protocol
//!
//! # Or run with cargo (must pass --ignored)
//! cargo test --test repl_protocol -- --ignored
//!
//! # Run with verbose output
//! cargo test --test repl_protocol -- --ignored --nocapture
//! ```

#[path = "cli_common/mod.rs"]
mod cli_common;

use beamtalk_cli::assertion_pattern::{has_wildcard_underscore, matches_pattern};
use beamtalk_cli::repl_startup;
use beamtalk_core::source_analysis::{entry_line, is_input_complete, leaves_string_open};
use beamtalk_core::unparse::escape_string_literal;
use beamtalk_repl_protocol::{
    CommandAnswer, CommandRequest, ReplResponse, RequestBuilder, Warning, handshake,
};
use serial_test::serial;
use std::env;
use std::fmt::Write as _;
use std::fs;
use std::io::{BufRead, BufReader};
use std::net::TcpStream;
use std::path::{Path, PathBuf};
use std::process::{Child, Command, Stdio};
use std::sync::mpsc;
use std::time::{Duration, SystemTime};
use tungstenite::WebSocket;

/// Explicit cookie for E2E test BEAM nodes.
/// Both the `erl` process and the WebSocket client use this value so that
/// authentication succeeds regardless of whether `~/.erlang.cookie` exists.
/// The value can be overridden at compile time via the `E2E_COOKIE` environment
/// variable to avoid a single, predictable repo-wide cookie.
const E2E_COOKIE: &str = match option_env!("E2E_COOKIE") {
    Some(v) => v,
    None => "beamtalk_e2e_test_cookie",
};

/// Timeout for REPL operations.
/// Cover-instrumented BEAM is slower; `E2E_COVER` bumps this to 120s.
fn repl_timeout() -> Duration {
    let secs = if env::var("E2E_COVER").is_ok() {
        120
    } else {
        30
    };
    Duration::from_secs(secs)
}

fn workspace_root() -> PathBuf {
    beamtalk_workspace::cargo_workspace_root!()
}

/// Find the runtime directory.
fn runtime_dir() -> PathBuf {
    workspace_root().join("runtime")
}

/// Find the E2E test cases directory.
fn test_cases_dir() -> PathBuf {
    workspace_root().join("tests/repl-protocol/cases")
}

/// Session name used for E2E test isolation.
const E2E_SESSION_NAME: &str = "e2e-test";

/// A test case parsed from a `.btscript` file.
#[derive(Debug)]
struct TestCase {
    /// The expression to evaluate.
    expression: String,
    /// The expected result (from `// =>` comment).
    expected: String,
    /// Line number in the source file.
    line: usize,
}

/// Expected error from loading a file (from `// @load-error` directives).
#[derive(Debug)]
struct LoadErrorCase {
    /// Path to the file to load.
    path: String,
    /// Substring expected in the error message.
    expected_error: String,
    /// Line number in the test file.
    line: usize,
}

/// Parsed test file with metadata.
#[derive(Debug)]
struct ParsedTestFile {
    /// Files to load before running tests (from `// @load` directives).
    load_files: Vec<String>,
    /// Files expected to fail loading (from `// @load-error` directives).
    load_error_cases: Vec<LoadErrorCase>,
    /// Test cases to run.
    cases: Vec<TestCase>,
    /// Warnings about expressions without assertions.
    warnings: Vec<String>,
}

/// Collect continuation lines for a multi-line expression using `is_input_complete()`
/// to detect unclosed delimiters, trailing operators, etc.
/// Each line is added as the REPL adds it ([`entry_line`]): trimmed, except
/// for whitespace inside an open string literal (BT-5836). Inside an open
/// string, a blank line or a `//` line other than the `// =>` assertion is
/// string content, as in the REPL, so it does not end the expression.
fn collect_continuation_lines(lines: &[&str], i: &mut usize, expression_lines: &mut Vec<String>) {
    while *i < lines.len() && !is_input_complete(&expression_lines.join("\n")) {
        let entry_so_far = expression_lines.join("\n");
        let next_line = lines[*i].trim();
        // The `// =>` assertion always ends the expression, so a case can
        // check the error for a string with no closing quote.
        if next_line.starts_with("// =>")
            || (!leaves_string_open(&entry_so_far)
                && (next_line.is_empty() || next_line.starts_with("//")))
        {
            break;
        }
        expression_lines.push(entry_line(&entry_so_far, lines[*i]).to_string());
        *i += 1;
    }
}

/// Parse test cases from a `.btscript` file.
///
/// Test format:
/// ```text
/// // @load path/to/file.bt
/// // @load-error path/to/bad.bt => expected error substring
///
/// expression
/// // => expected_result
///
/// spawn_expression
/// // => _
/// ```
///
/// Directives:
/// - `// @load <path>` - Load a file before running tests (relative to workspace root)
/// - `// @load-error <path> => <error>` - Load a file and expect compilation to fail with error containing `<error>`
/// - `// => _` - Wildcard: run expression but don't check result (useful for spawn, side effects)
fn parse_test_file(content: &str) -> ParsedTestFile {
    let mut cases = Vec::new();
    let mut load_files = Vec::new();
    let mut load_error_cases = Vec::new();
    let mut warnings = Vec::new();
    let lines: Vec<&str> = content.lines().collect();
    let mut i = 0;

    while i < lines.len() {
        let line = lines[i].trim();

        // Check for @load-error directive (must be checked before @load)
        if let Some(rest) = line.strip_prefix("// @load-error") {
            let rest = rest.trim();
            if rest.is_empty() {
                warnings.push(format!(
                    "Line {}: Malformed @load-error directive (expected `// @load-error path.bt => error substring`): {line}",
                    i + 1
                ));
            } else if let Some((path, expected)) = rest.split_once("=>") {
                let path = path.trim();
                let expected = expected.trim();
                if path.is_empty() || expected.is_empty() {
                    warnings.push(format!(
                        "Line {}: Malformed @load-error directive (expected `// @load-error path.bt => error substring`): {line}",
                        i + 1
                    ));
                } else {
                    load_error_cases.push(LoadErrorCase {
                        path: path.to_string(),
                        expected_error: expected.to_string(),
                        line: i + 1,
                    });
                }
            } else {
                warnings.push(format!(
                    "Line {}: Malformed @load-error directive (expected `// @load-error path.bt => error substring`): {line}",
                    i + 1
                ));
            }
            i += 1;
            continue;
        }

        // Check for @load directive
        if let Some(path) = line.strip_prefix("// @load") {
            let path = path.trim();
            if !path.is_empty() {
                load_files.push(path.to_string());
            }
            i += 1;
            continue;
        }

        // Skip empty lines and standalone comments
        if line.is_empty() || (line.starts_with("//") && !line.starts_with("// =>")) {
            i += 1;
            continue;
        }

        // Skip lines that are just "// =>" markers (they belong to previous expression)
        if line.starts_with("// =>") {
            i += 1;
            continue;
        }

        // This should be an expression — possibly spanning multiple lines.
        let mut expression_lines = vec![entry_line("", lines[i]).to_string()];
        let expr_line = i + 1;
        i += 1;
        collect_continuation_lines(&lines, &mut i, &mut expression_lines);
        let expression = expression_lines.join("\n");

        // Look for the expected result on the current line
        if i < lines.len() {
            let next_line = lines[i].trim();
            if let Some(expected) = next_line.strip_prefix("// =>") {
                cases.push(TestCase {
                    expression,
                    expected: expected.trim().to_string(),
                    line: expr_line,
                });
                i += 1; // Consume the assertion line
            } else {
                // Warn about expression without assertion
                // Don't increment i - the next line might be another expression
                warnings.push(format!(
                    "Line {expr_line}: Expression will not be executed (missing // => assertion): {expression}"
                ));
            }
        } else {
            // End of file without assertion
            warnings.push(format!(
                "Line {expr_line}: Expression will not be executed (missing // => assertion): {expression}"
            ));
        }
    }

    ParsedTestFile {
        load_files,
        load_error_cases,
        cases,
        warnings,
    }
}

/// Manages the BEAM process for tests.
struct ProcessManager {
    beam_process: Option<Child>,
    #[cfg_attr(not(unix), allow(dead_code))]
    cover: Option<CoverFiles>,
    /// The OS-assigned port on which the REPL TCP server is listening.
    port: u16,
    /// Dedicated, empty project dir for the workspace (so repo fixtures stay
    /// out-of-project / non-flushable). Removed on `stop`.
    project_dir: PathBuf,
}

/// Where a cover-instrumented node exports its coverdata and which file it
/// polls for its shutdown signal.
///
/// Keyed by workspace name so every cover node alive at the same time has its
/// own pair. `e2e_distribution_tests` runs a primary and a peer node together;
/// when both shared one signal file and one `e2e.coverdata.tmp`, stopping the
/// primary made both nodes export into the same temp file at once, and the
/// interleaved writes left an `e2e.coverdata` that `cover:import/1` rejects.
struct CoverFiles {
    export: PathBuf,
    signal: PathBuf,
}

impl CoverFiles {
    fn for_workspace(runtime: &std::path::Path, workspace_name: &str) -> Self {
        let dir = runtime.join("_build/test/cover");
        // The primary node keeps the `e2e.coverdata` name `just coverage-e2e`
        // checks for; other nodes get their own file, which `coverage-all`
        // merges via its `*.coverdata` glob.
        let stem = if workspace_name == E2E_SESSION_NAME {
            "e2e".to_string()
        } else {
            format!("e2e_{workspace_name}")
        };
        Self {
            export: dir.join(format!("{stem}.coverdata")),
            signal: dir.join(format!(".{stem}_stop")),
        }
    }
}

/// Build the `-eval` command for the BEAM node.
///
/// When `cover` is true, instruments runtime modules with Erlang cover and
/// polls for a signal file to trigger graceful shutdown with cover export.
/// The export is written to `<export>.tmp` and renamed into place, so a BEAM
/// killed mid-export can never leave a truncated file at `<export>` (BT-3785).
/// The non-cover path delegates to the shared `repl_startup` module
/// so the E2E startup matches production exactly.
fn beam_eval_cmd(cover: bool, cover_dirs: &[&Path], signal: &str, export: &str) -> String {
    if cover {
        // Cover mode wraps instrumentation BEFORE starting the workspace.
        // Cover-compiling must happen before the workspace supervisor spawns
        // the acceptor process, otherwise spawned closures use uninstrumented code.
        // Port 0 = OS-assigned ephemeral port; actual port is reported on stdout.
        let prelude = repl_startup::startup_prelude(0, None, "info");
        let compile_dirs = cover_dirs
            .iter()
            .enumerate()
            .fold(String::new(), |mut out, (i, dir)| {
            let dir = dir.display();
            let _ = write!(
                out,
                "case cover:compile_beam_directory(\"{dir}\") of \
                     {{error, R{i}}} -> io:format(standard_error, \"Cover compile of {dir} failed: ~p~n\", [R{i}]), halt(1); \
                     _ -> ok \
                 end, "
            );
            out
        });
        format!(
            "cover:start(), \
             {compile_dirs}\
             {prelude}, \
             {{ok, ActualPort}} = beamtalk_repl_server:get_port(), \
             io:format(\"BEAMTALK_PORT:~B~n\", [ActualPort]), \
             WaitFun = fun Wait() -> \
                 case filelib:is_file(\"{signal}\") of \
                     true -> ok; \
                     false -> timer:sleep(200), Wait() \
                 end \
             end, \
             WaitFun(), \
             case cover:export(\"{export}.tmp\") of \
                 ok -> \
                     case file:rename(\"{export}.tmp\", \"{export}\") of \
                         ok -> ok; \
                         RenErr -> io:format(standard_error, \"Cover export rename failed: ~p~n\", [RenErr]), halt(1) \
                     end; \
                 ExpErr -> io:format(standard_error, \"Cover export failed: ~p~n\", [ExpErr]), halt(1) \
             end, \
             cover:stop(), \
             init:stop().",
        )
    } else {
        // Port 0 = OS-assigned ephemeral port; build_eval_cmd already prints BEAMTALK_PORT.
        repl_startup::build_eval_cmd(0, None, "info", None, repl_startup::ApplicationBoot::NONE)
    }
}

/// Read the OS-assigned REPL port from the BEAM child's stdout.
///
/// The BEAM node prints `BEAMTALK_PORT:<port>` on stdout after binding.
/// Blocks until the announcement is received or `repl_timeout()` elapses.
/// After discovering the port, the reader thread **continues draining stdout**
/// for the lifetime of the BEAM process so the pipe never fills and stalls the
/// node. When `E2E_DEBUG` is set, all stdout lines are echoed to stderr.
/// Panics (after killing the child) if the timeout expires.
fn read_port_from_beam(child: &mut Child) -> u16 {
    let stdout = child.stdout.take().expect("stdout must be piped");
    let (tx, rx) = mpsc::channel::<u16>();
    let debug_output = env::var("E2E_DEBUG").is_ok();

    std::thread::spawn(move || {
        let reader = BufReader::new(stdout);
        let mut port_sent = false;
        // Always drain every line to prevent the pipe buffer from filling and
        // stalling the BEAM node after the port has been discovered.
        for line in reader.lines().map_while(Result::ok) {
            if debug_output {
                eprintln!("E2E BEAM: {line}");
            }
            if !port_sent
                && let Some(port_str) = line.strip_prefix("BEAMTALK_PORT:")
                && let Ok(port) = port_str.trim().parse::<u16>()
            {
                let _ = tx.send(port); // receiver may have already timed out; keep draining
                port_sent = true;
            }
        }
    });

    // Use repl_timeout() so startup and read timeouts stay consistent (120s
    // for cover mode, 30s otherwise).
    if let Ok(port) = rx.recv_timeout(repl_timeout()) {
        return port;
    }

    // Timeout: kill the child to avoid leaving an orphaned erl process.
    let _ = child.kill();
    let _ = child.wait();
    panic!("E2E: Timed out waiting for BEAM node to report its port (BEAMTALK_PORT line not seen)");
}

impl ProcessManager {
    /// Start the BEAM REPL backend with an OS-assigned ephemeral port, under
    /// the standard `-sname beamtalk_e2e_test` fixture identity.
    ///
    /// Spawns the BEAM node with `tcp_port => 0` so the OS picks a free port,
    /// then reads the actual port from the node's stdout (`BEAMTALK_PORT:<n>`).
    /// This eliminates port conflicts between parallel test runs or other services.
    fn start() -> Self {
        Self::start_named("beamtalk_e2e_test", E2E_SESSION_NAME)
    }

    /// Like [`Self::start`], but with an explicit `-sname` and workspace
    /// name — the two-node distribution fixture (ADR 0126, BT-3605 Phase 7)
    /// boots a **second**, fully independent workspace node this way
    /// (`e2e_distribution_tests`) so `Counter` can be loaded there too (a
    /// remote spawn resolves its class by name on the *target* node, ADR
    /// 0126 §3) — reusing this exact startup path rather than a second,
    /// narrower one (AGENTS.md "No duplicate implementations"), since a
    /// two-node distribution test needs a real second REPL-capable
    /// workspace, not just a bare `beamtalk_runtime` node.
    ///
    /// `sname` is just the short-name part — the node is always registered
    /// as `sname@localhost` (BT-3618), never `sname@<hostname>`: on a
    /// GitHub Actions runner the machine hostname resolves to the VM's
    /// private, non-loopback IP, where nothing answers epmd (`just`
    /// pins `ERL_EPMD_ADDRESS=127.0.0.1` for every recipe, so an epmd this
    /// node starts is loopback-bound only). `Node named: #'sname@<hostname>'
    /// connect` from another node then can't reach it and answers `false` —
    /// the same root cause `beamtalk_dist_test_helper.erl`'s
    /// `unique_node_name/1` documents and fixes for the `EUnit` two-node
    /// harness (BT-3609), and the same convention production workspace
    /// nodes already use (`build_detached_node_command`'s
    /// `beamtalk_workspace_{id}@localhost`).
    fn start_named(sname: &str, workspace_name: &str) -> Self {
        // Check if debug output is requested via environment variable
        let debug_output = env::var("E2E_DEBUG").is_ok();

        // Start the BEAM node with REPL backend
        eprintln!("E2E: Starting BEAM REPL backend...");
        let runtime = runtime_dir();
        let paths = repl_startup::beam_paths(&runtime);

        // Build runtime if needed
        if !paths.runtime_ebin.exists() {
            eprintln!("E2E: Building runtime...");
            let status = Command::new("rebar3")
                .arg("compile")
                .current_dir(&runtime)
                .status()
                .expect("Failed to run rebar3 compile");

            assert!(status.success(), "Failed to build runtime");
        }

        // When E2E_COVER=1, instrument all runtime modules with Erlang's cover
        // tool and export coverdata on shutdown via a signal file.
        let cover_enabled = env::var("E2E_COVER").is_ok();
        let cover_files = CoverFiles::for_workspace(&runtime, workspace_name);
        let cover_export_path = &cover_files.export;
        let cover_signal_path = &cover_files.signal;
        if cover_enabled {
            // Ensure cover directory exists (may not after `just clean`)
            let _ = fs::create_dir_all(runtime.join("_build/test/cover"));
            eprintln!(
                "E2E: Cover mode enabled, will export to {}",
                cover_export_path.display()
            );
        }
        let _ = fs::remove_file(cover_signal_path);
        let eval_cmd = beam_eval_cmd(
            cover_enabled,
            &repl_startup::cover_ebin_dirs(&paths),
            cover_signal_path
                .to_str()
                .expect("signal path must be UTF-8"),
            cover_export_path
                .to_str()
                .expect("export path must be UTF-8"),
        );

        let mut pa_args = repl_startup::beam_pa_args(&paths);
        pa_args.push("-eval".into());
        pa_args.push(eval_cmd.into());

        // Stdout is always piped so we can read the BEAMTALK_PORT announcement.
        // Stderr is optionally inherited for debug output.
        let stderr_cfg = if debug_output {
            Stdio::inherit()
        } else {
            Stdio::null()
        };

        // Run the e2e workspace with a dedicated, empty project directory rather
        // than the repo root. The read-only fixtures live in the repo (loaded by
        // repo-relative `@load`, with cwd still the repo root), so they fall
        // OUTSIDE the project tree and are therefore non-flushable — a
        // `Workspace flush` in one btscript can no longer write a patched method
        // back into a shared fixture and corrupt it for later btscripts
        // (method patches are correctly flushable, so this scenario
        // surfaces). `TMPDIR` is pointed at the same dir so the flush
        // round-trip test's own temp files (created via `File tempDirectory`)
        // stay INSIDE the project and remain flushable.
        let e2e_project_dir =
            std::env::temp_dir().join(format!("bt_e2e_project_{sname}_{}", std::process::id()));
        std::fs::create_dir_all(&e2e_project_dir).expect("create e2e project dir");

        let mut beam_child =
            beamtalk_process::erl::ErlCommand::probe(&beamtalk_cli::env::Env::from_process())
                .arg("-noshell")
                .arg("-sname")
                .arg(format!("{sname}@localhost"))
                .arg("-setcookie")
                .arg(E2E_COOKIE)
                .args(&pa_args)
                .current_dir(workspace_root())
                .env("BEAMTALK_WORKSPACE", workspace_name)
                .env("BEAMTALK_NO_FILE_LOG", "1")
                .env("BEAMTALK_NO_FOREGROUND_PRUNE", "1")
                .env("BEAMTALK_WORKSPACE_PROJECT_PATH", &e2e_project_dir)
                .env("TMPDIR", &e2e_project_dir)
                .stdout(Stdio::piped())
                .stderr(stderr_cfg)
                .spawn()
                .expect("Failed to start BEAM node");

        // Discover the OS-assigned port from the BEAM node's stdout.
        let port = read_port_from_beam(&mut beam_child);
        eprintln!("E2E: REPL ready on port {port}");

        Self {
            beam_process: Some(beam_child),
            cover: cover_enabled.then_some(cover_files),
            port,
            project_dir: e2e_project_dir,
        }
    }

    /// Boot a workspace node for a *library project* (BT-3662): `root_package`
    /// is recorded exactly as `beamtalk repl` does (`build_eval_cmd`'s
    /// `root_package` argument), the project's built `_build/dev/ebin` is on the
    /// code path, and the workspace's project path / cwd is `project_dir`.
    ///
    /// The project directory is owned by the caller (a `tempfile::TempDir`), so
    /// `stop` never removes it.
    fn start_library_project(
        project_dir: &std::path::Path,
        root_package: &str,
        extra_ebins: &[PathBuf],
    ) -> Self {
        let debug_output = env::var("E2E_DEBUG").is_ok();
        eprintln!("E2E: Starting library-project BEAM REPL (package {root_package})...");
        let runtime = runtime_dir();
        let paths = repl_startup::beam_paths(&runtime);
        if !paths.runtime_ebin.exists() {
            let status = Command::new("rebar3")
                .arg("compile")
                .current_dir(&runtime)
                .status()
                .expect("Failed to run rebar3 compile");
            assert!(status.success(), "Failed to build runtime");
        }

        let eval_cmd = repl_startup::build_eval_cmd(
            0,
            None,
            "info",
            Some(root_package),
            repl_startup::ApplicationBoot::NONE,
        );
        let mut pa_args = repl_startup::beam_pa_args(&paths);
        pa_args.push("-pa".into());
        pa_args.push(project_dir.join("_build/dev/ebin").into_os_string());
        for ebin in extra_ebins {
            pa_args.push("-pa".into());
            pa_args.push(ebin.clone().into_os_string());
        }
        pa_args.push("-eval".into());
        pa_args.push(eval_cmd.into());

        let stderr_cfg = if debug_output {
            Stdio::inherit()
        } else {
            Stdio::null()
        };
        let mut beam_child =
            beamtalk_process::erl::ErlCommand::probe(&beamtalk_cli::env::Env::from_process())
                .arg("-noshell")
                .arg("-sname")
                .arg(format!("bt_e2e_lib_{}@localhost", std::process::id()))
                .arg("-setcookie")
                .arg(E2E_COOKIE)
                .args(&pa_args)
                .current_dir(project_dir)
                // The compiler port binary is normally found relative to the cwd;
                // this node's cwd is the temp project, so point at it explicitly
                // (as the `beamtalk repl` launcher does). The file name carries the
                // platform suffix: on Windows `filelib:is_regular/1` rejects a path
                // without `.exe`, and the run-only recipes (BT-6089) no longer run the
                // binary under `cargo test`, whose PATH had hidden that (BT-6156).
                .env(
                    "BEAMTALK_COMPILER_PORT_BIN",
                    std::path::Path::new(env!("CARGO_BIN_EXE_beamtalk"))
                        .with_file_name(beamtalk_cli::compiler_port::compiler_port_file_name()),
                )
                // A sync builds changed dependencies with the binary under test.
                .env(
                    beamtalk_cli::compiler_port::CLI_BIN_ENV,
                    env!("CARGO_BIN_EXE_beamtalk"),
                )
                // It runs that binary through the helper beside it, which every node the
                // CLI starts is told about (BT-7118).
                .env(
                    beamtalk_process::erl::EXEC_PORT_BIN_ENV,
                    std::path::Path::new(env!("CARGO_BIN_EXE_beamtalk"))
                        .with_file_name(format!("beamtalk-exec{}", std::env::consts::EXE_SUFFIX)),
                )
                .env("BEAMTALK_WORKSPACE", "e2e-library-project")
                .env("BEAMTALK_NO_FILE_LOG", "1")
                .env("BEAMTALK_NO_FOREGROUND_PRUNE", "1")
                .env("BEAMTALK_WORKSPACE_PROJECT_PATH", project_dir)
                .stdout(Stdio::piped())
                .stderr(stderr_cfg)
                .spawn()
                .expect("Failed to start library-project BEAM node");

        let port = read_port_from_beam(&mut beam_child);
        eprintln!("E2E: library-project REPL ready on port {port}");
        Self {
            beam_process: Some(beam_child),
            cover: None,
            port,
            // Nonexistent sentinel: `stop`'s remove_dir_all is a no-op; the
            // caller's TempDir owns the real directory.
            project_dir: project_dir.join(".bt_e2e_no_cleanup"),
        }
    }

    /// Start a `mode => release, console => true` BEAM node (ADR 0125
    /// §1.5/§1.6, BT-3575's release-console fixture) with an OS-assigned
    /// ephemeral port. Unlike [`Self::start`], starts no project — a
    /// release-mode test fixture has no `_build/` to scan and no working
    /// tree, by design (ADR 0125 §1.4).
    ///
    /// A distinct `-sname` (not `beamtalk_e2e_test`) and no cover
    /// instrumentation: this fixture exists only to exercise the wire-level
    /// refusals/reachability `#[serial(e2e)]` callers assert on, not to
    /// double as a second coverage-instrumented node.
    fn start_release(include_compiler: bool) -> Self {
        let debug_output = env::var("E2E_DEBUG").is_ok();
        eprintln!(
            "E2E: Starting release-mode BEAM console (include_compiler={include_compiler})..."
        );
        let runtime = runtime_dir();
        let paths = repl_startup::beam_paths(&runtime);

        if !paths.runtime_ebin.exists() {
            let status = Command::new("rebar3")
                .arg("compile")
                .current_dir(&runtime)
                .status()
                .expect("Failed to run rebar3 compile");
            assert!(status.success(), "Failed to build runtime");
        }

        let eval_cmd =
            repl_startup::build_release_console_eval_cmd(0, None, "info", include_compiler);

        let mut pa_args = repl_startup::beam_pa_args(&paths);
        pa_args.push("-eval".into());
        pa_args.push(eval_cmd.into());

        let stderr_cfg = if debug_output {
            Stdio::inherit()
        } else {
            Stdio::null()
        };

        let sname = format!("beamtalk_e2e_release_{}", std::process::id());
        let e2e_project_dir =
            std::env::temp_dir().join(format!("bt_e2e_release_project_{}", std::process::id()));
        std::fs::create_dir_all(&e2e_project_dir).expect("create e2e release project dir");

        let mut beam_child =
            beamtalk_process::erl::ErlCommand::probe(&beamtalk_cli::env::Env::from_process())
                .arg("-noshell")
                .arg("-sname")
                .arg(&sname)
                .arg("-setcookie")
                .arg(E2E_COOKIE)
                .args(&pa_args)
                .current_dir(workspace_root())
                .env("BEAMTALK_NO_FILE_LOG", "1")
                .env("BEAMTALK_NO_FOREGROUND_PRUNE", "1")
                .stdout(Stdio::piped())
                .stderr(stderr_cfg)
                .spawn()
                .expect("Failed to start release-mode BEAM node");

        let port = read_port_from_beam(&mut beam_child);
        eprintln!("E2E: release-mode console ready on port {port}");

        Self {
            beam_process: Some(beam_child),
            cover: None,
            port,
            project_dir: e2e_project_dir,
        }
    }

    /// Build a **real** `beamtalk release` artifact — `[application]
    /// supervisor`, `[release] console = true` — and boot it from its own
    /// generated `.rel`/`start.boot`/`sys.config` via `erl -boot
    /// … -boot_var RELEASE_DIR …`, exactly as a deployed release boots
    /// (ADR 0125 §1.3/§1.4). Unlike [`Self::start_release`], which starts
    /// `beamtalk_workspace_sup:start_link/1` directly by hand (BT-3575's
    /// wire-level fixture — see that method's doc), this exercises the
    /// real `beamtalk_workspace_app:start/2` app-env-driven start path and
    /// `.app` module activation end to end (BT-3576).
    ///
    /// There is no `[release] port` manifest key (ADR 0125 §1.2 lists only
    /// `console`/`bind`), so an operator who wants a specific console port
    /// sets it via a `[release] sys-config` overlay file — the documented
    /// "last one wins" merge (`assembly::generate_sys_config`'s doc
    /// comment). This fixture uses that same mechanism to request an
    /// OS-assigned port (`{tcp_port, 0}`), matching every other fixture
    /// here.
    fn start_real_release() -> Self {
        eprintln!("E2E: Building and booting a real console-enabled release...");

        let project_dir = std::env::temp_dir().join(format!(
            "bt_e2e_release_smoke_project_{}",
            std::process::id()
        ));
        std::fs::create_dir_all(project_dir.join("src")).expect("mkdir release-smoke src");
        std::fs::create_dir_all(project_dir.join("config")).expect("mkdir release-smoke config");

        std::fs::write(
            project_dir.join("beamtalk.toml"),
            "# Copyright 2026 James Casey\n\
             # SPDX-License-Identifier: Apache-2.0\n\
             \n\
             [package]\n\
             name = \"release_smoke_fixture\"\n\
             version = \"0.1.0\"\n\
             \n\
             [application]\n\
             supervisor = \"ReleaseSmokeSup\"\n\
             \n\
             [release]\n\
             console = true\n\
             sys-config = \"config/sys.config\"\n\
             \n\
             [dependencies]\n",
        )
        .expect("write release-smoke beamtalk.toml");

        std::fs::write(
            project_dir.join("src/ReleaseSmokeSup.bt"),
            "// Copyright 2026 James Casey\n\
             // SPDX-License-Identifier: Apache-2.0\n\
             \n\
             Supervisor subclass: ReleaseSmokeSup\n\
             \n\
             \x20\x20childSpecs => #()\n",
        )
        .expect("write src/ReleaseSmokeSup.bt");

        std::fs::write(
            project_dir.join("src/ReleaseSmoke.bt"),
            "// Copyright 2026 James Casey\n\
             // SPDX-License-Identifier: Apache-2.0\n\
             \n\
             /// Dispatched via `:run-entry` (ADR 0125 §1.5/§1.7) — the\n\
             /// no-compiler-required path a console-enabled release always\n\
             /// answers on.\n\
             Object subclass: ReleaseSmoke\n\
             \n\
             \x20\x20class ping => 42\n",
        )
        .expect("write src/ReleaseSmoke.bt");

        // No `[release] port` key exists — this overlay is the documented
        // way to set one (see this method's doc comment). `0` is the
        // OS-assigned-port convention every other fixture here uses.
        std::fs::write(
            project_dir.join("config/sys.config"),
            "[{beamtalk_workspace, [{tcp_port, 0}]}].\n",
        )
        .expect("write release-smoke config/sys.config");

        Self::start_release_of(project_dir)
    }

    /// Release the project in `project_dir` (version 0.1.0) and boot it as
    /// [`Self::start_real_release`] says. The directory goes with the node.
    fn start_release_of(project_dir: PathBuf) -> Self {
        let debug_output = env::var("E2E_DEBUG").is_ok();
        let output_dir = project_dir.join("dist");
        cli_common::beamtalk()
            .current_dir(&project_dir)
            .args(["release", "--output"])
            .arg(&output_dir)
            .timeout(Duration::from_mins(3))
            .assert()
            .success();

        let rel_dir = output_dir.join("releases").join("0.1.0");
        let boot_path = rel_dir.join("start");
        let sys_config_noext = rel_dir.join("sys");
        let release_dir_for_boot_var = beamtalk_cli::path_util::to_forward_slash(
            output_dir
                .to_str()
                .expect("release output dir must be UTF-8"),
        );

        let stderr_cfg = if debug_output {
            Stdio::inherit()
        } else {
            Stdio::null()
        };

        // `-sname` is required, not cosmetic: `erlang:get_cookie/0` (what
        // the console's auth check compares the client's cookie against)
        // returns `nocookie` on a non-distributed node regardless of
        // `-setcookie` — distribution has to actually be alive for the
        // cookie to take effect, exactly as `start_release`'s own fixture
        // already does above.
        let sname = format!("beamtalk_e2e_release_smoke_{}", std::process::id());

        // A release with a compiler has to use its own: this one, first on `PATH`, is none.
        let decoy = project_dir.join("decoy");
        std::fs::create_dir_all(&decoy).expect("mkdir decoy");
        let program = decoy.join(beamtalk_cli::compiler_port::compiler_port_file_name());
        std::fs::write(&program, "not a compiler").expect("write the decoy");
        #[cfg(unix)]
        std::fs::set_permissions(
            &program,
            std::os::unix::fs::PermissionsExt::from_mode(0o755),
        )
        .expect("make the decoy executable");
        let path = env::join_paths(
            std::iter::once(decoy)
                .chain(env::split_paths(&env::var_os("PATH").unwrap_or_default())),
        )
        .expect("PATH with the decoy");

        let mut beam_child =
            beamtalk_process::erl::ErlCommand::probe(&beamtalk_cli::env::Env::from_process())
                .arg("-noshell")
                .arg("-noinput")
                .arg("-sname")
                .arg(&sname)
                .arg("-boot")
                .arg(&boot_path)
                .arg("-boot_var")
                .arg("RELEASE_DIR")
                .arg(&release_dir_for_boot_var)
                .arg("-config")
                .arg(&sys_config_noext)
                .arg("-setcookie")
                .arg(E2E_COOKIE)
                .arg("-eval")
                .arg(
                    "GetPort = fun GP() -> \
                     try beamtalk_repl_server:get_port() of \
                         {ok, ActualPort} -> ActualPort \
                     catch \
                         exit:{noproc, _} -> timer:sleep(50), GP() \
                     end \
                 end, \
                 ActualPort = GetPort(), \
                 io:format(\"BEAMTALK_PORT:~B~n\", [ActualPort]), \
                 receive stop -> ok end.",
                )
                .env_remove(beamtalk_cli::compiler_port::COMPILER_PORT_BIN_ENV)
                .env("PATH", path)
                .env("BEAMTALK_NO_FILE_LOG", "1")
                .env("BEAMTALK_NO_FOREGROUND_PRUNE", "1")
                .stdout(Stdio::piped())
                .stderr(stderr_cfg)
                .spawn()
                .expect("spawn erl to boot the release-smoke release");

        let port = read_port_from_beam(&mut beam_child);
        eprintln!("E2E: release-smoke console ready on port {port}");

        Self {
            beam_process: Some(beam_child),
            cover: None,
            port,
            project_dir,
        }
    }

    /// Stop the BEAM if we started it.
    ///
    /// Uses SIGTERM first for graceful shutdown, then SIGKILL if needed.
    #[cfg(unix)]
    #[expect(
        clippy::cast_possible_wrap,
        reason = "PIDs are always positive and fit in i32 on Unix"
    )]
    fn stop(&mut self) {
        if let Some(ref mut child) = self.beam_process {
            if let Some(cover) = &self.cover {
                // Signal the BEAM to export cover data and shut down gracefully
                // by creating the signal file it polls for.
                let signal = &cover.signal;
                eprintln!("E2E: Signaling cover export...");
                let _ = fs::write(signal, "stop");
                // Wait for BEAM to export and call init:stop(); the export is slow
                // on a loaded runner, so use the cover-mode timeout (120s).
                let deadline = std::time::Instant::now() + repl_timeout();
                let mut clean_exit = false;
                loop {
                    match child.try_wait() {
                        Ok(Some(_)) => {
                            clean_exit = true;
                            break;
                        }
                        Ok(None) if std::time::Instant::now() < deadline => {
                            std::thread::sleep(Duration::from_millis(200));
                        }
                        _ => {
                            eprintln!("E2E: Cover export timed out, force killing BEAM");
                            let _ = child.kill();
                            let _ = child.wait();
                            break;
                        }
                    }
                }
                let _ = fs::remove_file(signal);
                if clean_exit {
                    eprintln!("E2E: Cover data exported.");
                } else {
                    // A force-killed BEAM may have died mid-export. The export goes to a
                    // temp file and is renamed only when complete, so drop the temp file
                    // and any stale export; the merge step then never sees a partial file.
                    let export = &cover.export;
                    let _ = fs::remove_file(export.with_extension("coverdata.tmp"));
                    let _ = fs::remove_file(export);
                    eprintln!(
                        "E2E: Warning - BEAM was force-killed before cover export finished; \
                         discarded the partial E2E coverdata."
                    );
                }
            } else {
                eprintln!("E2E: Stopping BEAM...");
                // SAFETY: libc::kill with SIGTERM is safe to call on any pid.
                // If pid doesn't exist, it returns an error which we ignore.
                unsafe {
                    libc::kill(child.id() as i32, libc::SIGTERM);
                }
                std::thread::sleep(Duration::from_millis(200));
                let _ = child.kill();
                let _ = child.wait();
            }
        }
        // Remove the dedicated project dir now the workspace has stopped.
        let _ = fs::remove_dir_all(&self.project_dir);
    }

    #[cfg(not(unix))]
    fn stop(&mut self) {
        // Cover mode signal-file shutdown is handled by the unix path.
        // On non-unix, force-kill is the only option.
        if let Some(ref mut child) = self.beam_process {
            eprintln!("E2E: Stopping BEAM...");
            let _ = child.kill();
            let _ = child.wait();
        }
        // Remove the dedicated project dir now the workspace has stopped.
        let _ = fs::remove_dir_all(&self.project_dir);
    }
}

impl Drop for ProcessManager {
    fn drop(&mut self) {
        self.stop();
    }
}

/// Client for communicating with the REPL via WebSocket.
struct ReplClient {
    ws: WebSocket<TcpStream>,
    /// The session this connection is bound to (`session-started`), for `join`.
    session_id: String,
    /// Last warnings from evaluation, each with its hint (for WARNING: assertions)
    last_warnings: Vec<Warning>,
    /// Last loaded path for :reload support (path, `is_directory`)
    last_loaded_path: Option<(String, bool)>,
    /// `:raw-mfa` render option of this client (BT-4821); a render choice made
    /// here, never sent to the node.
    raw_mfa: bool,
    /// Frames of the last error reply (BT-4819), for `:error-frames`.
    last_error_frames: Option<Vec<beamtalk_repl_protocol::StackFrameInfo>>,
}

impl ReplClient {
    /// Connect to the REPL via WebSocket with cookie auth.
    ///
    /// Frame recognition/construction for the auth handshake (`auth-required`
    /// → `auth` → `auth_ok`/`auth_error` → `session-started`) goes through the
    /// shared `beamtalk_repl_protocol::handshake` module
    /// rather than re-matching JSON fields here — see that module's doc
    /// comment for why. This is the one caller that exercises the handshake
    /// against a real, live BEAM node (`just test-repl-protocol`).
    fn connect(port: u16) -> Result<Self, std::io::Error> {
        Self::connect_with(port, None)
    }

    /// Connect by **joining** the live session `session` (BT-5768). A refusal
    /// is `Err` carrying the node's `auth_error` message.
    fn connect_joined(port: u16, session: &str) -> Result<Self, std::io::Error> {
        Self::connect_with(port, Some(session))
    }

    fn connect_with(port: u16, join: Option<&str>) -> Result<Self, std::io::Error> {
        let tcp = TcpStream::connect(format!("127.0.0.1:{port}"))?;
        tcp.set_read_timeout(Some(repl_timeout()))?;
        tcp.set_write_timeout(Some(repl_timeout()))?;

        let url = format!("ws://127.0.0.1:{port}/ws");
        let (mut ws, _response) = tungstenite::client(&url, tcp)
            .map_err(|e| std::io::Error::new(std::io::ErrorKind::ConnectionRefused, e))?;

        // Read auth-required message (pre-auth, no session yet)
        let auth_required = ws.read().map_err(std::io::Error::other)?;
        if let tungstenite::Message::Text(text) = auth_required {
            let parsed: serde_json::Value = serde_json::from_str(&text).unwrap_or_default();
            if !handshake::is_auth_required(&parsed) {
                return Err(std::io::Error::new(
                    std::io::ErrorKind::InvalidData,
                    format!("Expected auth-required, got: {text}"),
                ));
            }
        }

        // Send cookie auth handshake (uses the same E2E_COOKIE passed via -setcookie).
        // `client: repl` mirrors the real CLI repl client so sessions created here
        // carry the same origin metadata (`Session current kind` => "repl").
        // Versions come from this test binary's own toolchain build (BT-4327);
        // both sides are built from this checkout, so the gate passes.
        let mut auth_msg = handshake::auth_request(
            E2E_COOKIE,
            "repl",
            None,
            handshake::beamtalk_version(),
            handshake::PROTOCOL_VERSION,
        );
        if let Some(session) = join {
            auth_msg["join"] = serde_json::Value::String(session.to_string());
        }
        ws.send(tungstenite::Message::Text(auth_msg.to_string().into()))
            .map_err(std::io::Error::other)?;

        // Read auth response — must be auth_ok
        let auth_response = ws.read().map_err(std::io::Error::other)?;
        if let tungstenite::Message::Text(text) = auth_response {
            let parsed: serde_json::Value = serde_json::from_str(&text).unwrap_or_default();
            match handshake::parse_auth_ack(&parsed) {
                Some(handshake::AuthAck::Ok) => {}
                Some(handshake::AuthAck::Error { message }) => {
                    return Err(std::io::Error::new(
                        std::io::ErrorKind::PermissionDenied,
                        message.unwrap_or_else(|| "Cookie authentication failed".to_string()),
                    ));
                }
                None => {
                    return Err(std::io::Error::new(
                        std::io::ErrorKind::InvalidData,
                        format!("Expected auth_ok, got: {text}"),
                    ));
                }
            }
        }

        // Read session-started message (sent after successful auth)
        let session_started = ws.read().map_err(std::io::Error::other)?;
        let mut session_id = String::new();
        if let tungstenite::Message::Text(text) = &session_started {
            let parsed: serde_json::Value = serde_json::from_str(text).unwrap_or_default();
            if !handshake::is_session_started(&parsed) {
                return Err(std::io::Error::new(
                    std::io::ErrorKind::InvalidData,
                    format!("Expected session-started, got: {text}"),
                ));
            }
            session_id = handshake::session_id(&parsed).unwrap_or_default();
        }

        Ok(Self {
            ws,
            session_id,
            last_warnings: Vec::new(),
            last_loaded_path: None,
            raw_mfa: false,
            last_error_frames: None,
        })
    }

    /// Read the next text message from the WebSocket, skipping push messages.
    fn read_text(&mut self) -> Result<String, String> {
        loop {
            match self.ws.read() {
                Ok(tungstenite::Message::Text(text)) => {
                    // Skip push messages (e.g. Transcript push, actor lifecycle events)
                    if let Ok(parsed) = serde_json::from_str::<serde_json::Value>(&text)
                        && (parsed.get("push").is_some()
                            || parsed
                                .get("type")
                                .and_then(|t| t.as_str())
                                .is_some_and(|t| t == "push"))
                    {
                        continue;
                    }
                    return Ok(text.to_string());
                }
                Ok(tungstenite::Message::Close(_)) => {
                    return Err("WebSocket connection closed".to_string());
                }
                Ok(_) => {} // Skip ping/pong/binary
                Err(e) => return Err(format!("WebSocket read error: {e}")),
            }
        }
    }

    /// Read and parse the next response into a typed `ReplResponse`.
    fn read_repl_response(&mut self) -> Result<ReplResponse, String> {
        let response_line = self.read_text()?;
        serde_json::from_str(&response_line)
            .map_err(|e| format!("Failed to parse response: {e}\nRaw: {response_line}"))
    }

    /// Send a JSON message over WebSocket.
    fn write_json(&mut self, value: &serde_json::Value) -> Result<(), String> {
        self.ws
            .send(tungstenite::Message::Text(value.to_string().into()))
            .map_err(|e| format!("Failed to send WebSocket message: {e}"))
    }

    /// Evaluate an expression and return the result.
    fn eval(&mut self, expression: &str) -> Result<String, String> {
        let request = RequestBuilder::eval(expression);
        self.write_json(&request)?;

        // Read and parse response using shared protocol types
        let response = self.read_repl_response()?;

        // Extract warnings if present
        self.last_warnings = response.warning_entries();

        if response.is_error() {
            let message = response.error_message().unwrap_or("Unknown error");
            self.last_error_frames.clone_from(&response.frames);
            return Err(message.to_string());
        }

        Ok(match &response.value {
            None => "null".to_string(),
            Some(serde_json::Value::String(s)) => s.clone(),
            Some(v) => v.to_string(),
        })
    }

    /// `:raw-mfa [on|off]` (BT-4821, ADR 0139 decision 4): the REPL's per-session
    /// render option. Like the real REPL it is a choice of this client; nothing
    /// is sent to the node. A bare `:raw-mfa` toggles. Answers the new state.
    fn set_raw_mfa(&mut self, arg: &str) -> Result<String, String> {
        self.raw_mfa = match arg.trim() {
            "" => !self.raw_mfa,
            "on" => true,
            "off" => false,
            other => return Err(format!("Usage: :raw-mfa [on|off] (got `{other}`)")),
        };
        Ok(format!(
            "raw-mfa {}",
            if self.raw_mfa { "on" } else { "off" }
        ))
    }

    /// `:error-frames`: what the REPL prints under the last error, exactly as
    /// `beamtalk repl` renders it for this client's `:raw-mfa` state (the shared
    /// `render_repl_error_frames`), one line per `\n`. Errors when the last error
    /// reply carried no frames.
    fn error_frames(&self) -> Result<String, String> {
        match &self.last_error_frames {
            Some(frames) => Ok(beamtalk_repl_protocol::render_repl_error_frames(
                frames,
                self.raw_mfa,
            )
            .join("\n")),
            None => Err("the last error reply carried no frames".to_string()),
        }
    }

    /// Clear REPL bindings between tests.
    fn clear_bindings(&mut self) -> Result<(), String> {
        self.clear_and_report(":clear").map(|_| ())
    }

    /// Load a Beamtalk file (for actor/class definitions).
    ///
    /// This compiles the file and loads its classes into the REPL session,
    /// making them available for spawning and messaging.
    ///
    /// Routes through `Workspace load: "path"` evaluation rather than
    /// the deprecated `load-file` protocol op (which has been removed). The
    /// returned value is a Beamtalk list of class objects which renders as a
    /// JSON array of class-name strings.
    fn load_file(&mut self, path: &str) -> Result<Vec<String>, String> {
        let escaped = escape_string_literal(path);
        let expr = format!("Workspace load: \"{escaped}\"");
        self.write_json(&RequestBuilder::eval(&expr))?;

        let response = self.read_repl_response()?;

        // Extract warnings from load response (class collision warnings)
        self.last_warnings = response.warning_entries();

        if response.is_error() {
            let message = response.error_message().unwrap_or("Unknown error");
            return Err(message.to_string());
        }

        // The eval value is a JSON array of class name strings (e.g. ["Counter"]).
        // Fail loudly on unexpected response shapes so future protocol
        // drift surfaces in the test suite rather than being papered over by an
        // empty Vec.
        match response.value {
            Some(serde_json::Value::Array(items)) => Ok(items
                .into_iter()
                .filter_map(|v| v.as_str().map(str::to_owned))
                .collect()),
            Some(other) => Err(format!(
                "Workspace load: expected array result, got {other}"
            )),
            None => Err("Workspace load: missing result value".to_string()),
        }
    }

    /// Get help for an Erlang module or function via the erlang-help op.
    fn get_erlang_help(&mut self, module: &str, function: Option<&str>) -> Result<String, String> {
        self.send_docs_request(&RequestBuilder::erlang_help(module, function))
    }

    /// Evaluate an expression and return the result as a string.
    fn eval_to_string(&mut self, expr: &str) -> Result<String, String> {
        self.write_json(&RequestBuilder::eval(expr))?;

        let response = self.read_repl_response()?;

        if response.is_error() {
            let message = response.error_message().unwrap_or("Unknown error");
            return Err(message.to_string());
        }

        Ok(response.value_string())
    }

    /// The requests the workspace gives for a `:` line (`command` op, BT-7358),
    /// which the real REPL sends too.
    fn command_requests(&mut self, line: &str) -> Result<Vec<CommandRequest>, String> {
        let response = self.send_op(&RequestBuilder::command(line))?;
        if let Some(message) = response.error_message() {
            return Err(message.to_string());
        }
        match serde_json::from_value(response.value.unwrap_or_default()) {
            Ok(CommandAnswer::Run { requests, .. }) => Ok(requests),
            other => Err(format!("`{line}` asks for nothing to send: {other:?}")),
        }
    }

    /// What `line` evaluates, which is the last of its requests.
    fn command_code(&mut self, line: &str) -> Result<String, String> {
        match self.command_requests(line)?.pop() {
            Some(CommandRequest::Eval { code }) => Ok(code),
            other => Err(format!("`{line}` evaluates nothing: {other:?}")),
        }
    }

    /// `:help <topic>`: the text, without the Transcript the REPL prints it by.
    fn help(&mut self, line: &str) -> Result<String, String> {
        match self.command_requests(line)?.pop() {
            Some(CommandRequest::ErlangHelp { module, function }) => {
                self.get_erlang_help(&module, function.as_deref())
            }
            Some(CommandRequest::Eval { code }) => self.eval_to_string(&code),
            other => Err(format!("`{line}` is no help: {other:?}")),
        }
    }

    /// Send a docs/erlang-help request and parse the response.
    fn send_docs_request(&mut self, request: &serde_json::Value) -> Result<String, String> {
        self.write_json(request)?;

        let response = self.read_repl_response()?;

        if response.is_error() {
            let message = response.error_message().unwrap_or("Unknown error");
            return Err(message.to_string());
        }

        response
            .docs
            .ok_or_else(|| "No docs field in response".to_string())
    }

    /// Send a generic op request and return the typed response.
    fn send_op(&mut self, request: &serde_json::Value) -> Result<ReplResponse, String> {
        self.write_json(request)?;

        let response = self.read_repl_response()?;

        if response.is_error() {
            let message = response.error_message().unwrap_or("Unknown error");
            return Err(message.to_string());
        }

        Ok(response)
    }

    /// Send the `flush` operation and return its summary as the REPL shows it.
    fn flush_op(
        &mut self,
        scope: beamtalk_repl_protocol::FlushScope<'_>,
        confirm_destructive: bool,
    ) -> Result<String, String> {
        let response = self.send_op(&RequestBuilder::flush(scope, confirm_destructive))?;
        let value = response.value.unwrap_or(serde_json::Value::Null);
        let report = beamtalk_repl_protocol::format::format_flush_result(&value);
        if report.has_conflicts {
            Err(report.text)
        } else {
            Ok(report.text)
        }
    }

    /// Send a refactor meta-command's op (BT-5802) and return the line the
    /// REPL prints for it (`ReplRefactor::summary`); a refusal is the error.
    fn refactor_op(
        &mut self,
        refactor: &beamtalk_cli::repl_meta_commands::ReplRefactor,
    ) -> Result<String, String> {
        let response = self.send_op(&refactor.request())?;
        Ok(refactor.summary(response.value.as_ref()))
    }

    /// Clear the session's local bindings and return "ok".
    ///
    /// ADR 0081 Phase 6: the `clear` op was removed; this evaluates
    /// `Session current clear` (mirrors the `:clear` CLI command).
    fn clear_and_report(&mut self, line: &str) -> Result<String, String> {
        let code = self.command_code(line)?;
        let response = self.send_op(&RequestBuilder::eval(&code))?;
        if response.is_error() {
            return Err(response
                .error_message()
                .unwrap_or("clear failed")
                .to_string());
        }
        // `Session current clear` evaluates to nil; report a stable "ok" so the
        // command reads the same as the old `clear` op (which had no value).
        let value = response.value_string();
        Ok(if value.is_empty() || value == "nil" {
            "ok".to_string()
        } else {
            value
        })
    }

    /// Get the session's local binding names as a sorted, newline-joined string.
    ///
    /// The result `value` of what `:bindings` evaluates is a list of
    /// binding-name symbols.
    fn get_bindings(&mut self, line: &str) -> Result<String, String> {
        let code = self.command_code(line)?;
        let response = self.send_op(&RequestBuilder::eval(&code))?;
        let names = response
            .value
            .and_then(|v| v.as_array().cloned())
            .unwrap_or_default();
        if names.is_empty() {
            return Ok("No bindings".to_string());
        }
        let mut entries: Vec<String> = names
            .iter()
            .map(|n| {
                if n.is_string() {
                    n.as_str().unwrap().to_string()
                } else {
                    n.to_string()
                }
            })
            .collect();
        entries.sort();
        Ok(entries.join("\n"))
    }

    /// Get list of running actors formatted as a readable string.
    fn get_actors(&mut self) -> Result<String, String> {
        let response = self.send_op(&RequestBuilder::actors())?;
        let actors = response.actors.unwrap_or_default();
        if actors.is_empty() {
            return Ok("No actors".to_string());
        }
        let entries: Vec<String> = actors
            .iter()
            .map(|a| {
                beamtalk_repl_protocol::format::format_actor_summary(
                    a,
                    beamtalk_repl_protocol::format::OutputMode::Plain,
                )
            })
            .map(|summary| summary.to_string())
            .collect();
        Ok(entries.join("\n"))
    }

    /// Get the list of active REPL sessions (`sessions` op) — always
    /// available, in every mode including a release with no compiler
    /// (ADR 0125 §1.5), so a release-mode fixture uses this to prove the
    /// listener answers ordinary, non-compiling ops.
    fn get_sessions(&mut self) -> Result<String, String> {
        let response = self.send_op(&RequestBuilder::sessions())?;
        let sessions = response.sessions.unwrap_or_default();
        Ok(format!("{} session(s)", sessions.len()))
    }

    /// Dispatch a `run-entry` op (`Class selector [args]`, no source — ADR
    /// 0125 §1.5/§1.7) and return the result as a string, the same
    /// compile-free path `bin/<name> eval|rpc` and connected-mode
    /// `beamtalk run --connect` use. Always available, including on a
    /// release with no compiler — this is how a no-compiler release-mode
    /// fixture reaches `Beamtalk releaseInfo`/`shapeManifest`
    /// (both `class` methods, dispatched to the class itself).
    fn run_entry(
        &mut self,
        class: &str,
        selector: &str,
        args: &[String],
    ) -> Result<String, String> {
        let response = self.send_op(&RequestBuilder::run_entry(class, selector, args))?;
        Ok(match &response.value {
            None => "null".to_string(),
            Some(serde_json::Value::String(s)) => s.clone(),
            Some(v) => v.to_string(),
        })
    }

    /// Request completions for `code` (cursor at end) and return a comma-separated
    /// sorted list of completion strings.  Returns an empty string for no completions.
    ///
    /// A trailing space is appended to `code` to simulate pressing TAB after the
    /// last token — the btscript parser trims trailing whitespace, but chain
    /// resolution requires the space to distinguish "complete methods on
    /// the *result* of `size`" from "complete String methods *starting with* `size`".
    fn get_completions(&mut self, code: &str) -> Result<String, String> {
        let code_with_space = format!("{code} ");
        let cursor = code_with_space.len();
        let response = self.send_op(&RequestBuilder::complete_with_cursor(
            &code_with_space,
            cursor,
        ))?;
        let mut completions = response.completions.unwrap_or_default();
        completions.sort();
        Ok(completions.join(","))
    }

    /// Sync the project (load-project op) and return a summary string.
    ///
    /// Uses the `tests/repl-protocol/fixtures/incremental_project` fixture which has a
    /// `beamtalk.toml` and `src/` with `.bt` files.
    fn sync_project(&mut self) -> Result<String, String> {
        let root = workspace_root();
        let project_path = root.join("tests/repl-protocol/fixtures/incremental_project");
        let response = self.send_op(&RequestBuilder::load_project(
            &project_path.to_string_lossy(),
            false,
        ))?;
        Ok(response.summary.unwrap_or_else(|| "Synced".to_string()))
    }

    /// Load a file or directory and return a formatted string for test assertions.
    fn load_and_report(&mut self, path: &str) -> Result<String, String> {
        self.load_and_report_with_verb(path, "Loaded")
    }

    /// Load a file or directory with a custom verb for the output message.
    fn load_and_report_with_verb(&mut self, path: &str, verb: &str) -> Result<String, String> {
        let root = workspace_root();
        let path = path.trim();
        let path = path
            .strip_prefix('"')
            .and_then(|p| p.strip_suffix('"'))
            .or_else(|| path.strip_prefix('\'').and_then(|p| p.strip_suffix('\'')))
            .unwrap_or(path);
        let full_path = root.join(path);

        if full_path.is_dir() {
            self.load_directory_and_report(&full_path, path, verb)
        } else {
            let classes = self.load_file(path)?;
            if classes.is_empty() {
                Ok(verb.to_string())
            } else {
                Ok(format!("{verb}: {}", classes.join(", ")))
            }
        }
    }

    fn load_directory_and_report(
        &mut self,
        full_path: &std::path::Path,
        display_path: &str,
        verb: &str,
    ) -> Result<String, String> {
        let mut files = Vec::new();
        Self::discover_bt_files(full_path, &mut files)
            .map_err(|e| format!("Error reading directory {display_path}: {e}"))?;
        files.sort();

        if files.is_empty() {
            return Ok(format!("No .bt files found in {display_path}"));
        }

        let mut loaded: usize = 0;
        let mut failed: Vec<String> = Vec::new();

        for file in &files {
            let file_str = file.to_string_lossy().to_string();
            match self.load_file(&file_str) {
                Ok(_) => loaded += 1,
                Err(e) => {
                    let file_name = file
                        .file_name()
                        .map_or_else(|| file_str.clone(), |n| n.to_string_lossy().to_string());
                    eprintln!("  Error in {file_name}: {e}");
                    failed.push(file_name);
                }
            }
        }

        if failed.is_empty() {
            let word = if loaded == 1 { "file" } else { "files" };
            Ok(format!("{verb} {loaded} {word} from {display_path}"))
        } else {
            let mut parts = Vec::new();
            if loaded > 0 {
                let word = if loaded == 1 { "file" } else { "files" };
                parts.push(format!("{loaded} {word} loaded"));
            }
            let word = if failed.len() == 1 { "file" } else { "files" };
            parts.push(format!(
                "{} {word} failed ({})",
                failed.len(),
                failed.join(", ")
            ));
            Ok(parts.join(", "))
        }
    }

    /// Recursively discover `.bt` files under a directory.
    fn discover_bt_files(dir: &std::path::Path, files: &mut Vec<PathBuf>) -> std::io::Result<()> {
        let mut entries: Vec<_> = std::fs::read_dir(dir)?
            .filter_map(std::result::Result::ok)
            .collect();
        entries.sort_by_key(std::fs::DirEntry::file_name);

        for entry in entries {
            let name = entry.file_name();
            if name.to_string_lossy().starts_with('.') {
                continue;
            }
            let path = entry.path();
            let file_type = entry.file_type()?;
            if file_type.is_dir() {
                Self::discover_bt_files(&path, files)?;
            } else if file_type.is_file() && path.extension().is_some_and(|ext| ext == "bt") {
                files.push(path);
            }
        }
        Ok(())
    }

    /// Inspect an actor's state by PID string.
    fn inspect_actor(&mut self, pid_str: &str) -> Result<String, String> {
        let response = self.send_op(&RequestBuilder::inspect(pid_str))?;
        let state = response.state.unwrap_or(serde_json::Value::Null);
        match state {
            serde_json::Value::String(s) => Ok(s),
            other => Ok(other.to_string()),
        }
    }

    /// Kill an actor by PID string.
    fn kill_actor(&mut self, pid_str: &str) -> Result<String, String> {
        self.send_op(&RequestBuilder::kill(pid_str))?;
        Ok("ok".to_string())
    }

    /// Unload a module by name.
    fn unload_module(&mut self, module: &str) -> Result<String, String> {
        self.send_op(&RequestBuilder::unload(module))?;
        Ok("ok".to_string())
    }

    /// Send an interrupt op to cancel a running evaluation.
    fn send_interrupt(&mut self) -> Result<String, String> {
        self.send_op(&RequestBuilder::interrupt())?;
        Ok("Interrupt sent.".to_string())
    }

    /// Get the PID of the first actor of a given class from the actors list.
    /// Note: actor ordering from the server is non-deterministic (map-based).
    /// This is acceptable for E2E tests where we need any valid actor of a class.
    fn get_first_actor_pid(&mut self, class_name: &str) -> Result<String, String> {
        let response = self.send_op(&RequestBuilder::actors())?;
        let actors = response.actors.unwrap_or_default();
        for actor in &actors {
            if actor.class == class_name {
                return Ok(actor.pid.clone());
            }
        }
        Err(format!("No actor of class {class_name} found"))
    }
}

/// Run a single test file.
///
/// Note: Bindings are cleared at the start of each file, but NOT between
/// individual test cases within the same file. This allows testing variable
/// persistence across expressions (stateful tests). If you need isolated tests,
/// put them in separate files.
///
/// If the file contains `// @load <path>` directives, those files are loaded
/// before any test cases run, making their classes available for spawning.
fn run_test_file(path: &PathBuf, client: &mut ReplClient) -> (usize, Vec<String>) {
    run_test_file_opts(path, client, true)
}

/// Like [`run_test_file`], but with `clear_bindings` as an explicit knob:
/// the default release-mode fixture (ADR 0125 §1.5, BT-3575) has no
/// compiler, and `client.clear_bindings()` is itself an `eval`
/// (`Session current clear`) — always refused there. Its own case file
/// passes `false` so a `release_mode_no_compiler` refusal on setup doesn't
/// abort the whole file before a single case runs; the `include-compiler`
/// fixture, where `eval` works, passes `true` via the plain `run_test_file`
/// wrapper, matching every other case file.
#[expect(
    clippy::too_many_lines,
    reason = "Test runner handles many assertion types"
)]
fn run_test_file_opts(
    path: &PathBuf,
    client: &mut ReplClient,
    clear_bindings: bool,
) -> (usize, Vec<String>) {
    let content = fs::read_to_string(path).expect("Failed to read test file");
    let test_file = parse_test_file(&content);

    let file_name = path.file_name().unwrap().to_string_lossy();
    let mut failures = Vec::new();
    let mut pass_count = 0;

    // Treat warnings as test failures
    for warning in &test_file.warnings {
        eprintln!("⚠️  {file_name}: {warning}");
        failures.push(format!("{file_name}: {warning}"));
    }

    // Clear bindings before running file
    if clear_bindings && let Err(e) = client.clear_bindings() {
        failures.push(format!("{file_name}: Failed to clear bindings: {e}"));
        return (0, failures);
    }

    // Load any required files (relative to workspace root)
    let root = workspace_root();
    for load_path in &test_file.load_files {
        let full_path = root.join(load_path);
        let full_path_str = full_path.to_string_lossy();
        match client.load_file(&full_path_str) {
            Ok(classes) => {
                eprintln!(
                    "E2E: Loaded {} (classes: {})",
                    load_path,
                    classes.join(", ")
                );
            }
            Err(e) => {
                failures.push(format!("{file_name}: Failed to load {load_path}: {e}"));
                return (0, failures);
            }
        }
    }

    // Test files expected to fail loading (from @load-error directives)
    for load_error in &test_file.load_error_cases {
        let full_path = root.join(&load_error.path);
        let full_path_str = full_path.to_string_lossy();
        match client.load_file(&full_path_str) {
            Ok(classes) => {
                failures.push(format!(
                    "{file_name}:{}: @load-error `{}` expected error containing `{}`, but load succeeded (classes: {})",
                    load_error.line, load_error.path, load_error.expected_error, classes.join(", ")
                ));
            }
            Err(e) => {
                if e.contains(&load_error.expected_error) {
                    pass_count += 1;
                    eprintln!(
                        "E2E: @load-error {} correctly failed with: {}",
                        load_error.path,
                        e.chars().take(100).collect::<String>()
                    );
                } else {
                    failures.push(format!(
                        "{file_name}:{}: @load-error `{}` expected error containing `{}`, got error `{}`",
                        load_error.line, load_error.path, load_error.expected_error, e
                    ));
                }
            }
        }
    }

    for case in &test_file.cases {
        // Route REPL commands through their proper protocol ops
        let eval_result = if case.expression.starts_with(":help ")
            || case.expression.starts_with(":h ")
        {
            client.help(&case.expression)
        } else if case.expression == ":raw-mfa" || case.expression.starts_with(":raw-mfa ") {
            client.set_raw_mfa(case.expression.strip_prefix(":raw-mfa").unwrap())
        } else if case.expression == ":error-frames" {
            client.error_frames()
        } else if case.expression == ":clear" {
            client.clear_and_report(":clear")
        } else if case.expression == ":bindings" {
            client.get_bindings(":bindings")
        } else if case.expression == ":actors" {
            client.get_actors()
        } else if case.expression == ":sessions" {
            client.get_sessions()
        } else if case.expression.starts_with(":run-entry ") {
            // `:run-entry Class selector [arg1 arg2 …]` — the release-mode
            // fixture's own directive (ADR 0125 §1.5/§1.7): word-split
            // args, same shape `bin/<name> eval|rpc` and `run-entry`
            // itself take.
            let rest = case.expression.strip_prefix(":run-entry ").unwrap().trim();
            let mut words = rest.split_whitespace();
            match (words.next(), words.next()) {
                (Some(class), Some(selector)) => {
                    let args: Vec<String> = words.map(str::to_string).collect();
                    client.run_entry(class, selector, &args)
                }
                _ => Err("Usage: :run-entry <Class> <selector> [args...]".to_string()),
            }
        } else if case.expression == ":sync" || case.expression == ":s" {
            client.sync_project()
        } else if case.expression.starts_with(":load ") || case.expression.starts_with(":l ") {
            let path = case
                .expression
                .strip_prefix(":load ")
                .or_else(|| case.expression.strip_prefix(":l "))
                .unwrap()
                .trim();
            let normalized_path = path.trim_end_matches('/').to_string();
            client.last_loaded_path =
                Some((normalized_path.clone(), std::path::Path::new(path).is_dir()));
            client.load_and_report(path)
        } else if case.expression == ":reload" || case.expression == ":r" {
            // :reload (no arg) → reload the last loaded path
            if let Some((path, _)) = &client.last_loaded_path.clone() {
                client.load_and_report_with_verb(path, "Reloaded")
            } else {
                Err("No file or directory loaded yet. Use :load <path> first.".to_string())
            }
        } else if case.expression.starts_with(":reload ") || case.expression.starts_with(":r ") {
            let class_name = case
                .expression
                .strip_prefix(":reload ")
                .or_else(|| case.expression.strip_prefix(":r "))
                .unwrap()
                .trim();
            // :reload Counter → Counter reload
            client.eval(&format!("{class_name} reload"))
        } else if matches!(case.expression.split(' ').next(), Some(":test" | ":t")) {
            // Only the tests: a case loads its own files.
            client
                .command_code(&case.expression)
                .and_then(|code| client.eval(&code))
        } else if case.expression.starts_with(":inspect ") {
            let arg = case.expression.strip_prefix(":inspect ").unwrap().trim();
            if arg.starts_with('<') {
                // Direct PID string like <0.123.0>
                client.inspect_actor(arg)
            } else {
                // Class name — find first actor of that class
                match client.get_first_actor_pid(arg) {
                    Ok(pid) => client.inspect_actor(&pid),
                    Err(e) => Err(e),
                }
            }
        } else if case.expression.starts_with(":kill ") {
            let arg = case.expression.strip_prefix(":kill ").unwrap().trim();
            if arg.starts_with('<') {
                client.kill_actor(arg)
            } else {
                match client.get_first_actor_pid(arg) {
                    Ok(pid) => client.kill_actor(&pid),
                    Err(e) => Err(e),
                }
            }
        } else if case.expression == ":interrupt" || case.expression == ":int" {
            client.send_interrupt()
        } else if case.expression.starts_with(":unload ") {
            let module = case.expression.strip_prefix(":unload ").unwrap().trim();
            client.unload_module(module)
        } else if case.expression.starts_with(":complete ") {
            let code = case.expression.strip_prefix(":complete ").unwrap();
            client.get_completions(code)
        } else if case.expression == ":flush" {
            // ADR 0082 Phase 3: `:flush` sends the `flush` operation (BT-5206),
            // as the real REPL dispatch does.
            client.flush_op(beamtalk_repl_protocol::FlushScope::All, false)
        } else if case.expression.starts_with(":flush ") {
            // `:flush <scope>`, via the same `flush_scope_for` the real REPL
            // dispatch calls (`beamtalk_cli::repl_meta_commands`) — not a
            // hand-copied mirror, so this harness can't drift from production.
            let selector = case.expression.strip_prefix(":flush ").unwrap();
            match beamtalk_cli::repl_meta_commands::flush_scope_for(selector) {
                Some(scope) => client.flush_op(scope.as_scope(), false),
                None => Err("Usage: :flush [<Class>|#kind|#{ #file => \"path\" }]".to_string()),
            }
        } else if case.expression == ":changes" {
            // ADR 0082 Phase 3: `:changes` → `Workspace changes`.
            client.eval("Workspace changes")
        } else if case.expression == ":dirty" {
            // ADR 0082 Phase 3: `:dirty` → `Workspace changes notEmpty`.
            client.eval("Workspace changes notEmpty")
        } else if case.expression == ":recheck image" {
            // ADR 0105 Phase 3: `:recheck image` → `Workspace recheckImage`.
            client.eval("Workspace recheckImage")
        } else if case.expression.starts_with(":remove-method ") {
            // ADR 0112 Phase 4: `:remove-method <Class> <selector>` sends the
            // `remove-method` op (BT-5802), parsed by the same
            // `remove_method_for` the real REPL dispatch calls
            // (`beamtalk_cli::repl_meta_commands`) — not a hand-copied mirror.
            let arg = case.expression.strip_prefix(":remove-method ").unwrap();
            match beamtalk_cli::repl_meta_commands::remove_method_for(arg) {
                Some(refactor) => client.refactor_op(&refactor),
                None => Err("Usage: :remove-method <Class> <selector>".to_string()),
            }
        } else if case.expression.starts_with(":remove-class ") {
            // ADR 0113 Phase 4: `:remove-class <Class>` sends the
            // `remove-class` op, via the same `remove_class_for` the real REPL
            // dispatch calls. The real dispatch also prompts for `y/N`
            // terminal confirmation first; this harness talks to the protocol
            // directly (no terminal), so it exercises the request and its
            // reply only, same as `:remove-method`/`:flush` above.
            let arg = case.expression.strip_prefix(":remove-class ").unwrap();
            match beamtalk_cli::repl_meta_commands::remove_class_for(arg) {
                Some(refactor) => client.refactor_op(&refactor),
                None => Err("Usage: :remove-class <Class>".to_string()),
            }
        } else if case.expression == ":flush-destructive" {
            // ADR 0113 Phase 4: bare `:flush-destructive` → the unscoped `flush`
            // operation with `confirm_destructive`.
            client.flush_op(beamtalk_repl_protocol::FlushScope::All, true)
        } else if case.expression.starts_with(":flush-destructive ") {
            // `:flush-destructive <scope>`, via the same `flush_scope_for` the
            // real REPL dispatch calls.
            let selector = case.expression.strip_prefix(":flush-destructive ").unwrap();
            match beamtalk_cli::repl_meta_commands::flush_scope_for(selector) {
                Some(scope) => client.flush_op(scope.as_scope(), true),
                None => Err(
                    "Usage: :flush-destructive [<Class>|#kind|#{ #file => \"path\" }]".to_string(),
                ),
            }
        } else if case.expression.starts_with(":rename-class ") {
            // ADR 0114 Phase 5: `:rename-class <Class> <NewName>` sends the
            // `rename-class` op, via the same `rename_class_for` the real REPL
            // dispatch calls (no terminal prompt here, as for `:remove-class`).
            let arg = case.expression.strip_prefix(":rename-class ").unwrap();
            match beamtalk_cli::repl_meta_commands::rename_class_for(arg) {
                Some(refactor) => client.refactor_op(&refactor),
                None => Err("Usage: :rename-class <Class> <NewName>".to_string()),
            }
        } else if case.expression.starts_with(":rename-method ") {
            // ADR 0114 Phase 5: `:rename-method <Class> <selector>
            // <newSelector>` sends the `rename-method` op, via the same
            // `rename_method_for` the real REPL dispatch calls.
            let arg = case.expression.strip_prefix(":rename-method ").unwrap();
            match beamtalk_cli::repl_meta_commands::rename_method_for(arg) {
                Some(refactor) => client.refactor_op(&refactor),
                None => Err("Usage: :rename-method <Class> <selector> <newSelector>".to_string()),
            }
        } else {
            client.eval(&case.expression)
        };
        match eval_result {
            Ok(result) => {
                // Check if this is a WARNING assertion
                if case.expected.starts_with("WARNING:") {
                    // WARNING:<msg> [HINT:<hint>] — some warning's message
                    // contains <msg> and, when given, that same warning's
                    // hint contains <hint> (BT-4449).
                    let spec = case.expected.strip_prefix("WARNING:").unwrap();
                    let (expected_warning, expected_hint) = match spec.split_once(" HINT:") {
                        Some((msg, hint)) => (msg.trim(), Some(hint.trim())),
                        None => (spec.trim(), None),
                    };
                    if client.last_warnings.iter().any(|w| {
                        w.message.contains(expected_warning)
                            && expected_hint
                                .is_none_or(|h| w.hint.as_deref().is_some_and(|wh| wh.contains(h)))
                    }) {
                        pass_count += 1;
                    } else {
                        failures.push(format!(
                            "{file_name}:{}: `{}` expected warning containing `{}`{}, got warnings: {:?}",
                            case.line,
                            case.expression,
                            expected_warning,
                            expected_hint
                                .map(|h| format!(" with hint containing `{h}`"))
                                .unwrap_or_default(),
                            client.last_warnings
                        ));
                    }
                } else if case.expected.starts_with("NO-WARNING:") {
                    // NO-WARNING:<substr> — assert no warning contains <substr>.
                    // Guards against spurious diagnostics surviving a successful
                    // eval (e.g. the recurring `Unresolved class Workspace`).
                    let banned = case.expected.strip_prefix("NO-WARNING:").unwrap().trim();
                    if let Some(hit) = client
                        .last_warnings
                        .iter()
                        .find(|w| w.message.contains(banned))
                    {
                        failures.push(format!(
                            "{file_name}:{}: `{}` expected NO warning containing `{}`, got: {hit:?}",
                            case.line, case.expression, banned
                        ));
                    } else {
                        pass_count += 1;
                    }
                } else if let Some(needle) = case.expected.strip_prefix("CONTAINS:") {
                    // CONTAINS:<text> -- the result contains <text> verbatim
                    // (no `_` wildcards), for multi-line results such as
                    // `:error-frames`.
                    let needle = needle.trim();
                    if result.contains(needle) {
                        pass_count += 1;
                    } else {
                        failures.push(format!(
                            "{file_name}:{}: `{}` expected result to contain `{}`, got `{}`",
                            case.line, case.expression, needle, result
                        ));
                    }
                } else if let Some(needle) = case.expected.strip_prefix("NOT-CONTAINS:") {
                    // NOT-CONTAINS:<text> -- the result does not contain <text>.
                    let needle = needle.trim();
                    if result.contains(needle) {
                        failures.push(format!(
                            "{file_name}:{}: `{}` expected result not to contain `{}`, got `{}`",
                            case.line, case.expression, needle, result
                        ));
                    } else {
                        pass_count += 1;
                    }
                } else if case.expected.starts_with("INCLUDES:") {
                    // INCLUDES:<item> — comma-separated result must contain the item
                    let expected_item = case.expected.strip_prefix("INCLUDES:").unwrap().trim();
                    let items: Vec<&str> = result.split(',').map(str::trim).collect();
                    if items.contains(&expected_item) {
                        pass_count += 1;
                    } else {
                        failures.push(format!(
                            "{file_name}:{}: `{}` expected completions to include `{}`, got `{}`",
                            case.line, case.expression, expected_item, result
                        ));
                    }
                } else if matches_pattern(&case.expected, &result) {
                    pass_count += 1;
                } else {
                    failures.push(format!(
                        "{file_name}:{}: `{}` expected `{}`, got `{}`",
                        case.line, case.expression, case.expected, result
                    ));
                }
            }
            Err(e) => {
                // Check if the error message matches expected (for error tests)
                if case.expected.starts_with("ERROR:") {
                    let expected_error = case.expected.strip_prefix("ERROR:").unwrap().trim();
                    if e.contains(expected_error) {
                        pass_count += 1;
                    } else {
                        failures.push(format!(
                            "{file_name}:{}: `{}` expected error containing `{}`, got error `{}`",
                            case.line, case.expression, expected_error, e
                        ));
                    }
                } else if case.expected == "_" || has_wildcard_underscore(&case.expected) {
                    // Wildcard/pattern means "run but don't check result" - errors are still failures
                    // because we want to know if spawn or other side-effect operations fail
                    failures.push(format!(
                        "{file_name}:{}: `{}` (wildcard) failed with error: {}",
                        case.line, case.expression, e
                    ));
                } else {
                    failures.push(format!(
                        "{file_name}:{}: `{}` failed with error: {}",
                        case.line, case.expression, e
                    ));
                }
            }
        }
    }

    (pass_count, failures)
}

/// Main E2E test entry point.
/// Uses `#[serial(e2e)]` to prevent parallel E2E test runs that compile
/// Beamtalk files and run escript, which can conflict with shared build artifacts.
///
/// Note: Ignored by default due to slow execution (~50s for 316 test cases).
/// Class definition + trailing expressions in one eval block.
///
/// When a class definition and method calls are submitted as a single `evaluate` call
/// (as happens with MCP/REPL multi-line submission), the trailing expressions must be
/// evaluated and their result returned — not the class name.
///
/// Verify that a project's OTP supervision tree can be started during
/// BEAM node boot via `application:ensure_all_started`.
///
/// This test validates the OTP application infrastructure end-to-end:
/// 1. Creates a temp project with `beamtalk.toml` containing `[application] supervisor`
/// 2. Builds it using the beamtalk compiler (generates `.app` + `.beam` files)
/// 3. Starts a BEAM node with the project ebin on the code path and
///    `application:ensure_all_started(e2e_otp_test)` in the eval command
/// 4. Verifies the OTP application appears in `which_applications()` via stdout
///
/// Note: the eval command is constructed manually (not via `build_eval_cmd`
/// with `otp_app_name`) because the compiler port binary is unavailable in
/// the isolated test environment. The automatic `otp_app_name` → eval command
/// generation is covered by unit tests in `repl_startup.rs`.
#[test]
#[ignore = "slow test - run with `just test-repl-protocol`"]
#[serial(e2e)]
fn e2e_repl_starts_otp_application_from_manifest() {
    let runtime = runtime_dir();
    let paths = repl_startup::beam_paths(&runtime);

    // Ensure runtime is built
    if !paths.runtime_ebin.exists() {
        eprintln!("E2E: Building runtime for OTP app test...");
        let status = Command::new("rebar3")
            .arg("compile")
            .current_dir(&runtime)
            .status()
            .expect("Failed to run rebar3 compile");
        assert!(status.success(), "Failed to build runtime");
    }

    // Create temp project directory
    let tmp_dir = tempfile::tempdir().expect("Failed to create temp directory");
    let project_dir = tmp_dir.path();

    // Write beamtalk.toml with [application] supervisor
    let manifest = "\
[package]\n\
name = \"e2e_otp_test\"\n\
version = \"0.1.0\"\n\
\n\
[application]\n\
supervisor = \"E2EOtpRootSup\"\n";
    fs::write(project_dir.join("beamtalk.toml"), manifest).expect("Failed to write manifest");

    // Create src/ directory and supervisor class
    let src_dir = project_dir.join("src");
    fs::create_dir_all(&src_dir).expect("Failed to create src dir");

    // Write a minimal Supervisor subclass.
    // No children — the test just verifies the OTP application starts.
    let supervisor_src = "\
// Copyright 2026 James Casey\n\
// SPDX-License-Identifier: Apache-2.0\n\
\n\
Supervisor subclass: E2EOtpRootSup\n\
  childSpecs -> List => #()\n";
    fs::write(src_dir.join("e2eotp_root_sup.bt"), supervisor_src)
        .expect("Failed to write supervisor source");

    // Build the project using the beamtalk binary
    let build_status = Command::new(env!("CARGO_BIN_EXE_beamtalk"))
        .args(["build", "."])
        .current_dir(project_dir)
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .status()
        .expect("Failed to run beamtalk build");
    assert!(
        build_status.success(),
        "beamtalk build failed for test project"
    );

    // Verify build artefacts exist
    let ebin_dir = project_dir.join("_build/dev/ebin");
    assert!(ebin_dir.exists(), "ebin dir not created by build");

    // Build a custom eval command that starts the OTP app and then prints
    // the running applications to stdout, which needs no REPL client.
    let prelude = repl_startup::startup_prelude(0, None, "info");
    let eval_cmd = format!(
        "{prelude}, \
         {{ok, _}} = application:ensure_all_started(e2e_otp_test), \
         RunningApps = [atom_to_list(A) || {{A, _, _}} <- application:which_applications()], \
         io:format(\"RUNNING_APPS:~p~n\", [RunningApps]), \
         {{ok, ActualPort}} = beamtalk_repl_server:get_port(), \
         io:format(\"BEAMTALK_PORT:~B~n\", [ActualPort]), \
         receive stop -> ok end."
    );

    let mut pa_args = repl_startup::beam_pa_args(&paths);
    // Add the project's ebin to the code path
    pa_args.push("-pa".into());
    pa_args.push(ebin_dir.as_os_str().to_os_string());
    pa_args.push("-eval".into());
    pa_args.push(eval_cmd.into());

    let mut beam_child =
        beamtalk_process::erl::ErlCommand::probe(&beamtalk_cli::env::Env::from_process())
            .arg("-noshell")
            .arg("-sname")
            .arg(format!(
                "bt_e2e_otp_{}",
                std::time::SystemTime::now()
                    .duration_since(std::time::UNIX_EPOCH)
                    .unwrap_or_default()
                    .as_millis()
                    % 100_000
            ))
            .arg("-setcookie")
            .arg(E2E_COOKIE)
            .args(&pa_args)
            .current_dir(project_dir)
            .env(
                "BEAMTALK_COMPILER_PORT_BIN",
                std::path::Path::new(env!("CARGO_BIN_EXE_beamtalk"))
                    .with_file_name(beamtalk_cli::compiler_port::compiler_port_file_name()),
            )
            .env("BEAMTALK_WORKSPACE", "e2e-otp-test")
            .env("BEAMTALK_NO_FILE_LOG", "1")
            .env("BEAMTALK_NO_FOREGROUND_PRUNE", "1")
            .stdout(Stdio::piped())
            .stderr(Stdio::piped())
            .spawn()
            .expect("Failed to start BEAM node for OTP app test");

    // Read stdout lines looking for RUNNING_APPS and BEAMTALK_PORT.
    // The eval command prints RUNNING_APPS before BEAMTALK_PORT.
    let stdout = beam_child.stdout.take().expect("stdout must be piped");
    let (tx, rx) = mpsc::channel::<String>();

    std::thread::spawn(move || {
        let reader = BufReader::new(stdout);
        for line in reader.lines() {
            match line {
                Ok(line) => {
                    if tx.send(line).is_err() {
                        break;
                    }
                }
                Err(_) => break,
            }
        }
    });

    let deadline = std::time::Instant::now() + Duration::from_secs(15);
    let mut found_app = false;
    loop {
        let remaining = deadline.saturating_duration_since(std::time::Instant::now());
        if remaining.is_zero() {
            break;
        }
        match rx.recv_timeout(remaining) {
            Ok(line) => {
                if let Some(apps_str) = line.strip_prefix("RUNNING_APPS:") {
                    eprintln!("E2E OTP: Running applications: {apps_str}");
                    found_app = apps_str.contains("e2e_otp_test");
                }
                if line.starts_with("BEAMTALK_PORT:") {
                    // We've seen everything we need
                    break;
                }
            }
            Err(_) => break,
        }
    }

    assert!(
        found_app,
        "OTP application 'e2e_otp_test' should be in the running applications list"
    );
    eprintln!("E2E OTP: Verified e2e_otp_test application is running ✓");

    // Clean up: kill the BEAM node
    let _ = beam_child.kill();
    let _ = beam_child.wait();
}

/// A library project (no `[application]`) booted with `root_package` set
/// (BT-3662): `Program package` answers the root `Package`, `Package named:
/// <root>` succeeds, and a class added to the project shows up in `Package
/// classes` once the workspace syncs (which refreshes the loaded `.app`'s class
/// list — `beamtalk build` is otherwise its only writer).
///
/// The aggregate `e2e_language_tests` session is a bare REPL with no project, so
/// it can only cover the no-package context (`program_package.btscript`).
#[test]
#[ignore = "slow test - run with `just test-repl-protocol`"]
#[serial(e2e)]
fn e2e_library_project_program_package_and_sync() {
    let tmp_dir = tempfile::tempdir().expect("Failed to create temp directory");
    let project_dir = tmp_dir.path();
    let package = "e2e_lib_pkg";

    fs::write(
        project_dir.join("beamtalk.toml"),
        format!("[package]\nname = \"{package}\"\nversion = \"0.1.0\"\n"),
    )
    .expect("Failed to write manifest");
    let src_dir = project_dir.join("src");
    fs::create_dir_all(&src_dir).expect("Failed to create src dir");
    fs::write(
        src_dir.join("lib_thing.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         Object subclass: LibThing\n\
         \x20 answer -> Integer => 42\n",
    )
    .expect("Failed to write library source");

    let build_status = Command::new(env!("CARGO_BIN_EXE_beamtalk"))
        .args(["build", "."])
        .current_dir(project_dir)
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .status()
        .expect("Failed to run beamtalk build");
    assert!(build_status.success(), "beamtalk build failed for library");
    assert!(
        project_dir
            .join(format!("_build/dev/ebin/{package}.app"))
            .exists(),
        "build did not produce the library .app"
    );

    let manager = ProcessManager::start_library_project(project_dir, package, &[]);
    let mut client = ReplClient::connect(manager.port).expect("Could not connect to REPL");

    // `Program package` answers the root Package; `Package named:` succeeds.
    // BT-4167: package names are Strings, so they display quoted.
    assert_eq!(
        client
            .eval("Program package name")
            .expect("Program package"),
        format!("\"{package}\"")
    );
    assert_eq!(
        client
            .eval(&format!("(Package named: \"{package}\") name"))
            .expect("Package named:"),
        format!("\"{package}\"")
    );
    let classes = client
        .eval("Program package classes")
        .expect("Program package classes");
    assert!(
        classes.contains("LibThing"),
        "built class listed: {classes}"
    );
    assert!(!classes.contains("LibAdded"), "not yet defined: {classes}");

    // Add a class to the project's src/ and sync (`load-project`): `Package
    // classes` must list it without a rebuild.
    fs::write(
        src_dir.join("lib_added.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         Object subclass: LibAdded\n\
         \x20 answer -> Integer => 7\n",
    )
    .expect("Failed to write added class source");
    let sync = client
        .send_op(&RequestBuilder::load_project(
            &project_dir.to_string_lossy(),
            false,
        ))
        .expect("sync failed");
    assert!(!sync.is_error(), "sync errored: {sync:?}");
    let classes = client
        .eval("Program package classes")
        .expect("Program package classes after sync");
    assert!(
        classes.contains("LibAdded") && classes.contains("LibThing"),
        "synced class listed alongside built class: {classes}"
    );
}

/// BT-4940: modules built by `beamtalk build` embed a package-relative source
/// path; the runtime must still map a loaded class back to its file. In a
/// built project: `sourceFile` is absolute and exists, `reload` after an edit
/// runs the new code and keeps `sourceFile`, and a workspace re-sync
/// (`load-project`, the path file changes go through) does the same.
#[test]
#[ignore = "slow test - run with `just test-repl-protocol`"]
#[serial(e2e)]
fn e2e_built_project_source_path_survives_reload_and_sync() {
    let tmp_dir = tempfile::tempdir().expect("Failed to create temp directory");
    let project_dir = tmp_dir.path();
    let package = "e2e_reload_pkg";
    fs::write(
        project_dir.join("beamtalk.toml"),
        format!("[package]\nname = \"{package}\"\nversion = \"0.1.0\"\n"),
    )
    .expect("Failed to write manifest");
    let src_dir = project_dir.join("src");
    fs::create_dir_all(&src_dir).expect("Failed to create src dir");
    let source = |n: u32| {
        format!(
            "// Copyright 2026 James Casey\n// SPDX-License-Identifier: Apache-2.0\n\n\
             Value subclass: ReloadThing\n\x20 answer -> Integer => {n}\n"
        )
    };
    let file = src_dir.join("reload_thing.bt");
    fs::write(&file, source(1)).expect("Failed to write source");

    let status = Command::new(env!("CARGO_BIN_EXE_beamtalk"))
        .args(["build", "."])
        .current_dir(project_dir)
        .status()
        .expect("Failed to run beamtalk build");
    assert!(status.success(), "beamtalk build failed");

    let manager = ProcessManager::start_library_project(project_dir, package, &[]);
    let mut client = ReplClient::connect(manager.port).expect("Could not connect to REPL");

    let expected_file = fs::canonicalize(&file).expect("canonicalize source");
    let source_file = |client: &mut ReplClient| {
        let shown = client.eval("ReloadThing sourceFile").expect("sourceFile");
        let path = PathBuf::from(shown.trim_matches('"'));
        assert!(path.is_absolute(), "sourceFile must be absolute: {shown}");
        assert_eq!(
            fs::canonicalize(&path).expect("sourceFile must exist"),
            expected_file,
            "sourceFile must name the project's file"
        );
    };
    assert_eq!(client.eval("ReloadThing new answer").unwrap(), "1");
    source_file(&mut client);

    // Edit + `reload`: the new code runs, the file mapping is unchanged.
    fs::write(&file, source(2)).expect("edit source");
    client.eval("ReloadThing reload").expect("reload");
    assert_eq!(client.eval("ReloadThing new answer").unwrap(), "2");
    source_file(&mut client);

    // Edit + workspace sync (`load-project`): same.
    fs::write(&file, source(3)).expect("edit source");
    let sync = client
        .send_op(&RequestBuilder::load_project(
            &project_dir.to_string_lossy(),
            false,
        ))
        .expect("sync failed");
    assert!(!sync.is_error(), "sync errored: {sync:?}");
    assert_eq!(client.eval("ReloadThing new answer").unwrap(), "3");
    source_file(&mut client);
}

/// A package `name` at `dir`: its manifest, with `dependencies` as the lines of that
/// table, and `files`.
fn write_package(dir: &std::path::Path, name: &str, dependencies: &str, files: &[(&str, String)]) {
    let manifest = format!(
        "[package]\nname = \"{name}\"\nversion = \"0.1.0\"\n\n[dependencies]\n{dependencies}"
    );
    for (file, text) in files
        .iter()
        .map(|(file, text)| (*file, text.as_str()))
        .chain([("beamtalk.toml", manifest.as_str())])
    {
        let path = dir.join(file);
        fs::create_dir_all(path.parent().expect("parent")).expect("create package directory");
        fs::write(path, text).expect("write package file");
    }
}

/// `beamtalk build` in `project_dir`.
fn build_project(project_dir: &std::path::Path) {
    let status = Command::new(env!("CARGO_BIN_EXE_beamtalk"))
        .args(["build", "."])
        .current_dir(project_dir)
        .status()
        .expect("Failed to run beamtalk build");
    assert!(status.success(), "beamtalk build failed");
}

/// `load-project` for `project_dir`: the summary, or the error's message.
fn sync(client: &mut ReplClient, project_dir: &std::path::Path) -> Result<String, String> {
    let response = client.send_op(&RequestBuilder::load_project(
        &project_dir.to_string_lossy(),
        false,
    ))?;
    assert!(response.errors.is_empty(), "sync: {:?}", response.errors);
    Ok(response.summary.expect("summary"))
}

fn git(repo: &std::path::Path, args: &[&str]) {
    let status = Command::new("git")
        .args([
            "-c",
            "user.name=Test",
            "-c",
            "user.email=test@example.com",
            "-c",
            "commit.gpgsign=false",
        ])
        .args(args)
        .current_dir(repo)
        .status()
        .expect("run git");
    assert!(status.success(), "git {args:?}");
}

fn create_repository(repo: &std::path::Path) {
    fs::create_dir_all(repo).expect("create repository");
    git(repo, &["init", "-q"]);
}

/// Commit all files of `repo` and tag them `v{version}`.
fn tag_release(repo: &std::path::Path, version: u32) {
    git(repo, &["add", "."]);
    git(repo, &["commit", "-q", "-m", "release"]);
    git(repo, &["tag", "-m", "release", &format!("v{version}")]);
}

fn file_url(path: &std::path::Path) -> String {
    let path = path.to_string_lossy().replace('\\', "/");
    format!("file:///{}", path.trim_start_matches('/'))
}

/// BT-7240: a sync checks each changed file against the new version of the others, as `beamtalk
/// build` does, although it loads them one by one. Code of a file that did not change follows a
/// class that became another kind, and the message for a file that does not compile says which
/// version stays.
#[test]
#[ignore = "slow test - run with `just test-repl-protocol`"]
#[serial(e2e)]
fn e2e_sync_checks_files_against_each_others_new_version() {
    let tmp_dir = tempfile::tempdir().expect("Failed to create temp directory");
    let project = tmp_dir.path();
    let write = |files: &[(&str, &str)]| {
        let files: Vec<(&str, String)> = files
            .iter()
            .map(|(file, text)| (*file, (*text).to_string()))
            .collect();
        write_package(project, "e2e_batch", "", &files);
    };
    write(&[
        (
            "src/walk.bt",
            "typed Object subclass: Walk\n  class go -> Integer => 1\n",
        ),
        (
            "src/outcome.bt",
            "typed Actor subclass: Outcome\n  state: n :: Integer = 5\n  n -> Integer => self.n\n",
        ),
        (
            "src/asker.bt",
            "Object subclass: Asker\n  \
             class is: x => x match: [_ :: Outcome -> \"outcome\"; _ -> \"other\"]\n",
        ),
    ]);
    build_project(project);
    let manager = ProcessManager::start_library_project(project, "e2e_batch", &[]);
    let mut client = ReplClient::connect(manager.port).expect("Could not connect to REPL");
    assert_eq!(
        client
            .eval("[:o | r := Asker is: o. o stop. r] value: Outcome spawn")
            .unwrap(),
        "\"outcome\""
    );
    // Held at the prompt while the class changes.
    client.eval("start := [Outcome spawn]").unwrap();
    client
        .eval("[:o | r := o n. o stop. r] value: start value")
        .unwrap();

    let load = |client: &mut ReplClient| {
        client
            .send_op(&RequestBuilder::load_project(
                &project.to_string_lossy(),
                false,
            ))
            .expect("sync")
    };
    write(&[
        (
            "src/walk.bt",
            "typed Object subclass: Walk\n  class go -> String => (Outcome from: 1) label\n  \
             class name: n :: Integer -> String => \"r{n}\"\n",
        ),
        (
            "src/outcome.bt",
            "typed Value subclass: Outcome\n  field: n :: Integer = 0\n  \
             class from: n :: Integer -> Outcome => self n: n\n  \
             label -> String => Walk name: self.n\n",
        ),
    ]);
    let response = load(&mut client);
    assert!(response.errors.is_empty(), "sync: {:?}", response.errors);
    assert_eq!(response.warnings.unwrap_or_default(), Vec::<String>::new());
    assert_eq!(client.eval("Walk go").unwrap(), "\"r1\"");
    assert_eq!(
        client.eval("Asker is: (Outcome from: 2)").unwrap(),
        "\"outcome\""
    );
    let refused = client.eval("start value").unwrap_err();
    assert!(refused.contains(" has no "), "{refused}");

    write(&[
        (
            "src/walk.bt",
            "typed Object subclass: Walk\n  class go -> String => Outcome other\n  \
             class name: n :: Integer -> String => \"r{n}\"\n",
        ),
        (
            "src/outcome.bt",
            "typed Value subclass: Outcome\n  class other -> String => missing\n",
        ),
    ]);
    let response = load(&mut client);
    let errors = format!("{:?}", response.errors);
    assert!(
        errors.contains("The old version of Outcome stays loaded"),
        "{errors}"
    );
    assert_eq!(client.eval("(Outcome from: 3) label").unwrap(), "\"r3\"");
}

/// An actor of a dependency, which answers `version`.
fn counter_actor(class: &str, version: u32) -> String {
    format!(
        "Actor subclass: {class}\n  state: count :: Integer = 0\n\n  \
         increment -> Integer =>\n    self.count := self.count + 1\n    self.count\n\n  \
         version -> Integer => {version}\n"
    )
}

/// BT-6888: a sync builds and loads a changed path dependency before the project,
/// with the one it depends on: classes, protocols and `native/` modules. An actor of
/// the dependency keeps its state over two changes, unsaved edits of a project class
/// and protocol stay, and a class the dependency no longer has goes, as does the old
/// module of one that moved, when nothing uses it.
#[test]
#[ignore = "slow test - run with `just test-repl-protocol`"]
#[serial(e2e)]
fn e2e_sync_reloads_changed_dependency() {
    let tmp_dir = tempfile::tempdir().expect("Failed to create temp directory");
    let app = tmp_dir.path().join("app");
    let greets = |word: &str| {
        format!(
            "Protocol define: BaseGreets\n  baseName -> String\n\n  \
             baseGreeting -> String => \"{word}\"\n"
        )
    };
    let native = |version: u32| {
        format!("-module(e2e_base_native).\n-export([version/0]).\nversion() -> {version}.\n")
    };
    let gone = tmp_dir.path().join("base/src/base_gone.bt");
    let write_base = |version: u32, word: &str| {
        write_package(
            &tmp_dir.path().join("base"),
            "e2e_base",
            "",
            &[
                ("src/base_greets.bt", greets(word)),
                ("native/e2e_base_native.erl", native(version)),
            ],
        );
    };
    let write_lib = |counter: String| {
        write_package(
            &tmp_dir.path().join("lib"),
            "e2e_lib",
            "e2e_base = { path = \"../base\" }\n",
            &[("src/lib_counter.bt", counter)],
        );
    };
    write_base(1, "one");
    fs::write(
        &gone,
        "Object subclass: BaseGone\n  class here -> Integer => 1\n",
    )
    .expect("write");
    write_lib(counter_actor("LibCounter", 1));
    write_package(
        &app,
        "e2e_app",
        "e2e_lib = { path = \"../lib\" }\ne2e_base = { path = \"../base\" }\n",
        &[
            (
                "src/app_main.bt",
                "Value subclass: AppMain\n  uses: BaseGreets\n\n  baseName -> String => \"app\"\n\n  \
                 nativeVersion -> Integer => (Erlang e2e_base_native) version\n"
                    .to_string(),
            ),
            (
                "src/app_edited.bt",
                "Value subclass: AppEdited\n  answer -> String => \"1\"\n  word -> String => \"café\"\n"
                    .to_string(),
            ),
            (
                "src/app_greets.bt",
                "Protocol define: AppGreets\n  appName -> String\n\n  \
                 appGreeting -> String => \"disk\"\n"
                    .to_string(),
            ),
            (
                "src/app_greeter.bt",
                "Value subclass: AppGreeter\n  uses: AppGreets\n\n  appName -> String => \"app\"\n"
                    .to_string(),
            ),
        ],
    );
    let turned = app.join("src/app_turned.bt");
    fs::write(
        &turned,
        "Protocol define: AppWasProtocol\n  name -> String\n",
    )
    .expect("write");
    build_project(&app);

    let manager = ProcessManager::start_library_project(&app, "e2e_app", &[]);
    let mut client = ReplClient::connect(manager.port).expect("Could not connect to REPL");
    let state = |client: &mut ReplClient| {
        [
            "c increment",
            "c version",
            "AppMain new nativeVersion",
            "AppMain new baseGreeting",
            "AppEdited new answer",
            "AppEdited new word",
            "AppGreeter new appGreeting",
        ]
        .map(|send| client.eval(send).expect(send))
    };
    client.eval("c := LibCounter spawn").expect("spawn");
    let (arrow, word, live) = ("\"→\"", "\"café\"", "\"live →\"");
    assert_eq!(
        state(&mut client),
        ["1", "1", "1", "\"one\"", "\"1\"", word, "\"disk\""]
    );
    assert_eq!(client.eval("BaseGone here").unwrap(), "1");
    // BT-6925: the prompt knows a dependency's `native/` module.
    client
        .eval("(Erlang e2e_base_native) version")
        .expect("call a dependency's native module");
    assert_eq!(format!("{:?}", client.last_warnings), "[]");
    let summary = sync(&mut client, &app).expect("sync without a change");
    assert_eq!(summary, "Reloaded 0 of 5 files (5 unchanged)");

    // BT-7365: no file of the project looks up the class that changed.
    write_lib(counter_actor("LibCounter", 0));
    let summary = sync(&mut client, &app).expect("sync a class that no file uses");
    assert_eq!(
        summary,
        "Reloaded 0 of 5 files (5 unchanged); dependencies reloaded: e2e_lib"
    );
    assert_eq!(client.eval("c version").unwrap(), "0");

    client
        .eval("AppEdited >> answer => \"→\"")
        .expect("edit a project class in the workspace");
    client
        .eval("AppGreets >> appGreeting => \"live →\"")
        .expect("edit a project protocol in the workspace");
    write_base(2, "two");
    fs::remove_file(&gone).expect("remove class");
    write_lib(counter_actor("LibCounter", 2));
    let summary = sync(&mut client, &app).expect("sync the first change");
    assert_eq!(
        summary,
        "Reloaded 5 of 5 files; dependencies reloaded: e2e_base, e2e_lib"
    );
    assert_eq!(
        state(&mut client),
        ["2", "2", "2", "\"two\"", arrow, word, live]
    );
    client
        .eval("BaseGone here")
        .expect_err("the class is gone with its file");

    // A class in the file that had a protocol: the next change of a dependency must
    // not bring the protocol back.
    fs::write(
        &turned,
        "Value subclass: AppTurned\n  number -> Integer => 2\n",
    )
    .expect("write");
    sync(&mut client, &app).expect("sync the changed project file");
    assert_eq!(client.eval("AppTurned new number").unwrap(), "2");

    // The dependency does not compile: the error names it, and the change in the one
    // it depends on is not loaded either.
    write_base(3, "three");
    write_lib("Actor subclass: LibCounter\n  version -> Integer => ((\n".to_string());
    let error = sync(&mut client, &app).expect_err("sync a broken dependency");
    assert!(error.contains("dependency 'e2e_lib'"), "{error}");
    assert_eq!(
        state(&mut client),
        ["3", "2", "2", "\"two\"", arrow, word, live]
    );

    write_lib(counter_actor("LibCounter", 3));
    sync(&mut client, &app).expect("sync the mended dependency");
    assert_eq!(client.eval("AppTurned new number").unwrap(), "2");
    assert_eq!(
        state(&mut client),
        ["4", "3", "3", "\"three\"", arrow, word, live]
    );

    // BT-7365: the class is in another module, since its file moved. The actor runs the old one.
    let lib_src = tmp_dir.path().join("lib/src");
    fs::remove_file(lib_src.join("lib_counter.bt")).expect("move class");
    fs::create_dir(lib_src.join("folder")).expect("folder");
    fs::write(
        lib_src.join("folder/lib_counter.bt"),
        counter_actor("LibCounter", 4),
    )
    .expect("move class");
    sync(&mut client, &app).expect("sync the moved class");
    assert_eq!(
        state(&mut client),
        ["5", "3", "3", "\"three\"", arrow, word, live]
    );
    client.eval("d := LibCounter spawn").expect("spawn");
    assert_eq!(client.eval("d version").unwrap(), "4");
    let is_loaded = "(Erlang erlang) module_loaded: #'bt@e2e_lib@folder@lib_counter'";
    assert_eq!(client.eval(is_loaded).unwrap(), "true");

    // It moves back: the first actor gets the new code, and nothing uses the other module.
    client.eval("d stop").expect("stop");
    fs::remove_dir_all(lib_src.join("folder")).expect("move class back");
    write_lib(counter_actor("LibCounter", 5));
    sync(&mut client, &app).expect("sync the class that moved back");
    assert_eq!(
        state(&mut client),
        ["6", "5", "3", "\"three\"", arrow, word, live]
    );
    assert_eq!(client.eval(is_loaded).unwrap(), "false");
}

/// BT-7221: a package that the project does not name is raised, because one of the
/// dependencies now needs a higher version. The sync loads that version and says so,
/// and an actor of the package keeps its state.
#[test]
#[ignore = "slow test - run with `just test-repl-protocol`"]
#[serial(e2e)]
fn e2e_sync_reports_a_raised_dependency() {
    let mut registry = cli_common::registry::Registry::with_releases(&[]);
    for (version, answer) in [("0.1.0", 1), ("0.1.1", 2)] {
        let source = counter_actor("RaisedCounter", answer);
        registry.publish_source("raised", version, "", "src/raised_counter.bt", &source);
    }
    let tmp_dir = tempfile::tempdir().expect("Failed to create temp directory");
    let app = tmp_dir.path().join("app");
    let write_lib = |name: &str, raised: &str| {
        let class = if name == "e2e_low" {
            "LowLib"
        } else {
            "HighLib"
        };
        write_package(
            &tmp_dir.path().join(name),
            name,
            &format!("raised = \"{raised}\"\n"),
            &[(
                &format!("src/{class}.bt"),
                format!("Object subclass: {class}\n"),
            )],
        );
    };
    write_lib("e2e_low", "0.1.0");
    write_lib("e2e_high", "0.1.0");
    write_package(
        &app,
        "e2e_app",
        &format!(
            "e2e_low = {{ path = \"../e2e_low\" }}\n\
             e2e_high = {{ path = \"../e2e_high\" }}\n\n[registry]\nurl = \"{}\"\n",
            cli_common::file_url(&registry.index())
        ),
        &[("src/app_main.bt", "Object subclass: AppMain\n".to_string())],
    );
    build_project(&app);

    let manager = ProcessManager::start_library_project(&app, "e2e_app", &[]);
    let mut client = ReplClient::connect(manager.port).expect("Could not connect to REPL");
    client.eval("c := RaisedCounter spawn").expect("spawn");
    assert_eq!(client.eval("c increment").unwrap(), "1");
    assert_eq!(client.eval("c version").unwrap(), "1");

    write_lib("e2e_high", "0.1.1");
    let load = RequestBuilder::load_project(&app.to_string_lossy(), false);
    let response = client.send_op(&load).expect("sync");
    assert!(response.errors.is_empty(), "{:?}", response.errors);
    let warnings = format!("{:?}", response.warning_entries());
    assert!(
        warnings
            .contains("Dependency versions: raised 0.1.0 -> 0.1.1 (e2e_high 0.1.0 needs 0.1.1)"),
        "{warnings}"
    );
    assert_eq!(client.eval("c version").unwrap(), "2");
    assert_eq!(client.eval("c increment").unwrap(), "2");

    // It is said once.
    let response = client.send_op(&load).expect("sync again");
    let warnings = format!("{:?}", response.warning_entries());
    assert!(!warnings.contains("Dependency versions"), "{warnings}");

    // An override takes the running workspace back.
    let manifest = std::fs::read_to_string(app.join("beamtalk.toml")).expect("manifest");
    std::fs::write(
        app.join("beamtalk.toml"),
        format!("{manifest}\n[overrides]\nraised = \"0.1.0\"\n"),
    )
    .expect("write manifest");
    let response = client.send_op(&load).expect("sync with an override");
    assert!(response.errors.is_empty(), "{:?}", response.errors);
    let warnings = format!("{:?}", response.warning_entries());
    assert!(
        warnings
            .contains("Dependency versions: raised 0.1.0 (override; e2e_high 0.1.0 needs 0.1.1)"),
        "{warnings}"
    );
    assert_eq!(client.eval("c version").unwrap(), "1");
    assert_eq!(client.eval("c increment").unwrap(), "3");
}

/// BT-6949: two dependencies with a protocol of the same name. Every user has the
/// provisions of the package that `beamtalk build` takes for it, after a compile in
/// the workspace too, and a change in one package leaves the other's protocol alone.
#[test]
#[ignore = "slow test - run with `just test-repl-protocol`"]
#[serial(e2e)]
fn e2e_same_protocol_name_in_two_dependencies() {
    let tmp_dir = tempfile::tempdir().expect("Failed to create temp directory");
    let app = tmp_dir.path().join("app");
    let user = |name: &str, used: &str, version: u32| {
        format!(
            "Value subclass: {name}\n  uses: {used}\n\n  greeterName -> String => \"v{version}\"\n"
        )
    };
    // `e2e_second` depends on `e2e_first`, so the build compiles `e2e_first` before
    // it, and that is where a plain `uses: E2eGreets` of the project comes from.
    let write_dependency = |name: &str, dependencies: &str, (file, class), word: &str| {
        write_package(
            &tmp_dir.path().join(name),
            name,
            dependencies,
            &[
                (
                    "src/greets.bt",
                    format!(
                        "Protocol define: E2eGreets\n  greeterName -> String\n\n  \
                         greeting -> String => \"{word}\"\n"
                    ),
                ),
                (file, user(class, "E2eGreets", 1)),
            ],
        );
    };
    let write_first = |word: &str| {
        write_dependency("e2e_first", "", ("src/first_user.bt", "FirstUser"), word);
    };
    let write_second = |word: &str| {
        write_dependency(
            "e2e_second",
            "e2e_first = { path = \"../e2e_first\" }\n",
            ("src/second_user.bt", "SecondUser"),
            word,
        );
    };
    let write_app = |first: &str, version: u32| {
        write_package(
            &app,
            "e2e_app",
            "e2e_first = { path = \"../e2e_first\" }\n\
             e2e_second = { path = \"../e2e_second\" }\n",
            &[
                ("src/app_first.bt", user("AppFirst", first, version)),
                (
                    "src/app_second.bt",
                    user("AppSecond", "e2e_second@E2eGreets", version),
                ),
                ("src/app_plain.bt", user("AppPlain", "E2eGreets", version)),
            ],
        );
    };
    write_first("first");
    write_second("second");
    write_app("e2e_first@E2eGreets", 1);
    build_project(&app);

    let manager = ProcessManager::start_library_project(&app, "e2e_app", &[]);
    let mut client = ReplClient::connect(manager.port).expect("Could not connect to REPL");
    // The version of the project's code, and the greeting of those that take the
    // protocol of `e2e_first` and of `e2e_second`, a dependency's class last.
    let state = |client: &mut ReplClient| {
        let mut send = |class: &str, selector: &str| {
            let expression = format!("{class} new {selector}");
            client.eval(&expression).expect(&expression)
        };
        [
            send("AppFirst", "greeterName"),
            send("AppFirst", "greeting"),
            send("AppPlain", "greeting"),
            send("FirstUser", "greeting"),
            send("AppSecond", "greeting"),
            send("SecondUser", "greeting"),
        ]
    };
    // An edit in the workspace does not reach a dependency's class.
    let edited = |version: &str, first: &str, second: &str, built: &str| {
        [version, first, first, first, second, built].map(|text| format!("\"{text}\""))
    };
    let expected =
        |version: &str, first: &str, second: &str| edited(version, first, second, second);
    assert_eq!(state(&mut client), expected("v1", "first", "second"));

    // The workspace compiles the project's files.
    write_app("e2e_first@E2eGreets", 2);
    sync(&mut client, &app).expect("sync the project's changed files");
    assert_eq!(state(&mut client), expected("v2", "first", "second"));

    // So does the prompt.
    client
        .eval("Value subclass: PromptUser\n  uses: e2e_first@E2eGreets\n\n  greeterName -> String => \"p\"")
        .expect("define a class at the prompt");
    assert_eq!(client.eval("PromptUser new greeting").unwrap(), "\"first\"");

    // An edit by name is about the protocol that the name stands for in the image,
    // which was loaded last.
    client
        .eval("E2eGreets >> greeting => \"live\"")
        .expect("edit a protocol in the workspace");
    assert_eq!(state(&mut client), edited("v2", "first", "live", "second"));

    // New code of one package.
    // The edit of the other's protocol is still a pending change, and the name still
    // stands for that one.
    write_first("first again");
    sync(&mut client, &app).expect("sync the changed dependency");
    assert_eq!(
        state(&mut client),
        edited("v2", "first again", "live", "second")
    );
    assert_eq!(client.eval("(Workspace changes) size").unwrap(), "1");
    client
        .eval("E2eGreets >> greeting => \"live 2\"")
        .expect("edit the same protocol again");
    assert_eq!(
        state(&mut client),
        edited("v2", "first again", "live 2", "second")
    );

    // Of both at once.
    write_first("first 3");
    write_second("second 3");
    sync(&mut client, &app).expect("sync both changed dependencies");
    assert_eq!(state(&mut client), expected("v2", "first 3", "second 3"));
    assert_eq!(
        client.eval("PromptUser new greeting").unwrap(),
        "\"first 3\""
    );

    // One package has the protocol no more: its name finds nothing there, and the
    // other's goes on.
    fs::remove_file(tmp_dir.path().join("e2e_first/src/greets.bt")).expect("remove protocol");
    fs::write(
        tmp_dir.path().join("e2e_first/src/first_user.bt"),
        "Value subclass: FirstUser\n  greeting -> String => \"own\"\n",
    )
    .expect("write class");
    write_app("e2e_first@E2eGreets", 4);
    let response = client
        .send_op(&RequestBuilder::load_project(&app.to_string_lossy(), false))
        .expect("sync a use of the protocol that is gone");
    let errors = format!("{:?}", response.errors);
    assert!(errors.contains("e2e_first@E2eGreets"), "{errors}");
    // As a file does not load, the protocol stays, and the class from the prompt is up to date
    // (BT-7464).
    let stale = "PromptUser still has the methods of the old E2eGreets; fix it and load it again";
    assert!(!errors.contains(stale), "{errors}");
    // The mended project's sync removes it. The class goes on with the old methods until it is
    // defined again.
    write_app("e2e_second@E2eGreets", 4);
    let response = client
        .send_op(&RequestBuilder::load_project(&app.to_string_lossy(), false))
        .expect("sync the mended project");
    let errors = format!("{:?}", response.errors);
    assert!(errors.contains(stale), "{errors}");
    assert!(!errors.contains("app_first"), "{errors}");
    client
        .eval("Value subclass: PromptUser\n  uses: e2e_second@E2eGreets\n\n  greeterName -> String => \"p\"")
        .expect("define the class again");
    sync(&mut client, &app).expect("sync with the class defined again");
    for class in [
        "AppFirst",
        "AppPlain",
        "AppSecond",
        "SecondUser",
        "PromptUser",
    ] {
        let expression = format!("{class} new greeting");
        assert_eq!(client.eval(&expression).unwrap(), "\"second 3\"", "{class}");
    }
}

/// BT-6949: which of two dependencies a plain `uses: Name` of the project takes
/// follows the build's order. A sync compiles the project again when a dependency that
/// comes first is added, and when only the order has changed.
#[test]
#[ignore = "slow test - run with `just test-repl-protocol`"]
#[serial(e2e)]
fn e2e_plain_protocol_use_follows_the_dependency_order() {
    let tmp_dir = tempfile::tempdir().expect("Failed to create temp directory");
    let app = tmp_dir.path().join("app");
    let write_dependency = |name: &str, dependencies: &str| {
        write_package(
            &tmp_dir.path().join(name),
            name,
            dependencies,
            &[(
                "src/greets.bt",
                format!("Protocol define: E2eGreets\n  greeting -> String => \"{name}\"\n"),
            )],
        );
    };
    let on = |name: &str| format!("{name} = {{ path = \"../{name}\" }}\n");
    let write_app = |dependencies: &str| {
        write_package(
            &app,
            "e2e_app",
            dependencies,
            &[(
                "src/app_plain.bt",
                "Value subclass: AppPlain\n  uses: E2eGreets\n".to_string(),
            )],
        );
    };
    write_dependency("e2e_one", "");
    write_dependency("e2e_two", &on("e2e_one"));
    write_app(&on("e2e_one"));
    build_project(&app);

    let manager = ProcessManager::start_library_project(&app, "e2e_app", &[]);
    let mut client = ReplClient::connect(manager.port).expect("Could not connect to REPL");
    let expect_greeting = |client: &mut ReplClient, name: &str| {
        assert_eq!(
            client.eval("AppPlain new greeting").unwrap(),
            format!("\"{name}\"")
        );
    };
    expect_greeting(&mut client, "e2e_one");

    // Added behind the first.
    write_app(&(on("e2e_one") + &on("e2e_two")));
    sync(&mut client, &app).expect("sync the added dependency");
    expect_greeting(&mut client, "e2e_one");

    // The other way round, with the same code in both.
    write_dependency("e2e_two", "");
    write_dependency("e2e_one", &on("e2e_two"));
    let summary = sync(&mut client, &app).expect("sync the other order");
    assert_eq!(summary, "Reloaded 1 of 1 files");
    expect_greeting(&mut client, "e2e_two");
    let summary = sync(&mut client, &app).expect("sync without a change");
    assert_eq!(summary, "Reloaded 0 of 1 files (1 unchanged)");

    // Added in front of both.
    write_dependency("e2e_zero", "");
    write_dependency("e2e_two", &on("e2e_zero"));
    write_app(&(on("e2e_one") + &on("e2e_two") + &on("e2e_zero")));
    sync(&mut client, &app).expect("sync the dependency in front");
    expect_greeting(&mut client, "e2e_zero");
}

/// BT-6949: what the workspace knows of a file's protocols is what the file declares
/// now, also when a dependency is in another directory, and when a file that had a
/// protocol has another one or a class. The name then finds the next package's.
#[test]
#[ignore = "slow test - run with `just test-repl-protocol`"]
#[serial(e2e)]
fn e2e_protocols_follow_their_files() {
    let tmp_dir = tempfile::tempdir().expect("Failed to create temp directory");
    // The dependencies are in the project, which has two names: the build notes the one
    // without the link in their code (BT-7025).
    #[cfg(unix)]
    let app = {
        fs::create_dir(tmp_dir.path().join("real")).expect("create the directory");
        std::os::unix::fs::symlink(tmp_dir.path().join("real"), tmp_dir.path().join("link"))
            .expect("link to it");
        tmp_dir.path().join("link/app")
    };
    #[cfg(not(unix))]
    let app = tmp_dir.path().join("app");
    let deps = app.join("deps");
    let protocol = |name: &str, word: &str| {
        format!("Protocol define: {name}\n  greeting -> String => \"{word}\"\n")
    };
    // In build order: `e2e_one`, `e2e_two`, `e2e_three`.
    let write_dependency = |dir: &str, name: &str, greets: String| {
        let dependencies = match name {
            "e2e_two" => "e2e_one = { path = \"../one\" }\n",
            "e2e_three" => "e2e_two = { path = \"../two\" }\n",
            _ => "",
        };
        write_package(
            &deps.join(dir),
            name,
            dependencies,
            &[("src/greets.bt", greets)],
        );
    };
    // `own` is the text of the project's `greets.bt`.
    let write_app = |one: &str, own: &str| {
        write_package(
            &app,
            "e2e_app",
            &format!(
                "e2e_one = {{ path = \"deps/{one}\" }}\ne2e_two = {{ path = \"deps/two\" }}\n\
                 e2e_three = {{ path = \"deps/three\" }}\n"
            ),
            &[
                ("src/greets.bt", own.to_string()),
                (
                    "src/app_plain.bt",
                    "Value subclass: AppPlain\n  uses: E2eGreets\n".to_string(),
                ),
            ],
        );
    };
    write_dependency("one", "e2e_one", protocol("E2eGreets", "one"));
    write_dependency("two", "e2e_two", protocol("E2eGreets", "two"));
    write_dependency("three", "e2e_three", protocol("E2eGreets", "three"));
    let own = protocol("E2eGreets", "own");
    write_app("one", &own);
    build_project(&app);

    let manager = ProcessManager::start_library_project(&app, "e2e_app", &[]);
    let mut client = ReplClient::connect(manager.port).expect("Could not connect to REPL");
    let expect_greeting = |client: &mut ReplClient, word: &str| {
        assert_eq!(
            client.eval("AppPlain new greeting").unwrap(),
            format!("\"{word}\"")
        );
    };
    expect_greeting(&mut client, "own");

    // The project's file has another protocol, then a class.
    let sync_own = |client: &mut ReplClient, own: &str| {
        write_app("one", own);
        sync(client, &app).expect("sync the project's file");
    };
    sync_own(&mut client, &protocol("E2eHello", "hello"));
    expect_greeting(&mut client, "one");
    sync_own(&mut client, &own);
    expect_greeting(&mut client, "own");
    sync_own(&mut client, "Value subclass: Greets\n");
    expect_greeting(&mut client, "one");

    // The first dependency is in another directory with the same text, and the old one is
    // gone. A live edit is still one of that package's protocol.
    let move_first = |from: &str, to: &str, word: &str| {
        write_dependency(to, "e2e_one", protocol("E2eGreets", word));
        let two = deps.join("two/beamtalk.toml");
        let manifest = fs::read_to_string(&two).expect("read manifest");
        let manifest = manifest.replace(&format!("../{from}"), &format!("../{to}"));
        fs::write(&two, manifest).expect("write manifest");
        fs::remove_dir_all(deps.join(from)).expect("remove the old directory");
    };
    let expect_one_text_of_each = |client: &mut ReplClient| {
        assert_eq!(
            client
                .eval("((Erlang beamtalk_workspace_meta) all_protocol_sources) size")
                .unwrap(),
            "3"
        );
    };
    move_first("one", "same", "one");
    write_app("same", "Value subclass: Greets\n");
    sync(&mut client, &app).expect("sync the moved dependency");
    client
        .eval("E2eGreets >> greeting => \"live\"")
        .expect("edit the protocol of the moved dependency");
    expect_greeting(&mut client, "live");
    expect_one_text_of_each(&mut client);

    // It moves again, with another text, which reaches a class that is in no file too.
    client
        .eval("Value subclass: AtPrompt\n  uses: E2eGreets\n")
        .expect("define a class at the prompt");
    move_first("same", "moved", "moved");
    write_app("moved", "Value subclass: Greets\n");
    sync(&mut client, &app).expect("sync the moved dependency");
    expect_greeting(&mut client, "moved");
    assert_eq!(client.eval("AtPrompt new greeting").unwrap(), "\"moved\"");
    expect_one_text_of_each(&mut client);

    // Its file has another protocol.
    write_dependency("moved", "e2e_one", protocol("E2eWaves", "wave"));
    sync(&mut client, &app).expect("sync the dependency without the protocol");
    expect_greeting(&mut client, "two");

    // An edit by name is about one that is there, though the one that was loaded last,
    // the first dependency's, is gone.
    client
        .eval("E2eGreets >> greeting => \"live\"")
        .expect("edit a protocol that is there");
}

/// BT-6964: a sync compiles the classes that use a changed protocol again, whether
/// their files come before or after the protocol's, with a session and without. When the
/// protocol is gone they give the error that a build gives, until it is back.
#[test]
#[ignore = "slow test - run with `just test-repl-protocol`"]
#[serial(e2e)]
fn e2e_sync_reaches_the_users_of_a_changed_protocol() {
    for with_session in [true, false] {
        let tmp_dir = tempfile::tempdir().expect("Failed to create temp directory");
        // The project has two names, as under the temporary directory of macOS: the
        // workspace gets the one through the link, its working directory answers the other
        // (BT-7025).
        #[cfg(unix)]
        let app = {
            fs::create_dir(tmp_dir.path().join("real")).expect("create the directory");
            std::os::unix::fs::symlink(tmp_dir.path().join("real"), tmp_dir.path().join("link"))
                .expect("link to it");
            tmp_dir.path().join("link/app")
        };
        #[cfg(not(unix))]
        let app = tmp_dir.path().join("app");
        let protocol = |name: &str, word: &str| {
            format!("Protocol define: {name}\n  greeting -> String => \"{word}\"\n")
        };
        let user = |class: &str, name: &str| format!("Value subclass: {class}\n  uses: {name}\n");
        write_package(
            &app,
            "e2e_app",
            "",
            &[
                ("src/greets.bt", protocol("E2eGreets", "one")),
                ("src/aa_first.bt", user("AaFirst", "E2eGreets")),
                ("src/zz_last.bt", user("ZzLast", "E2eGreets")),
                // Has the protocol's method through its superclass.
                (
                    "src/mid_child.bt",
                    "ZzLast subclass: MidChild\n".to_string(),
                ),
            ],
        );
        build_project(&app);
        let manager = ProcessManager::start_library_project(&app, "e2e_app", &[]);
        let mut client = ReplClient::connect(manager.port).expect("Could not connect to REPL");
        let greetings = |client: &mut ReplClient| {
            ["AaFirst", "ZzLast", "MidChild"].map(|class| {
                client
                    .eval(&format!("{class} new greeting"))
                    .unwrap_or_else(|error| error)
            })
        };
        // What the sync reports, errors included.
        let run_sync = |client: &mut ReplClient| {
            if with_session {
                let response = client
                    .send_op(&RequestBuilder::load_project(&app.to_string_lossy(), false))
                    .expect("sync");
                format!("{:?} {:?}", response.summary, response.errors)
            } else {
                client.eval("Workspace sync").unwrap_or_else(|error| error)
            }
        };
        // One modification time for every version: a sync has to look at the content.
        let modified = SystemTime::now() + Duration::from_mins(10);
        let write = |file: &str, text: &str| {
            let path = app.join(file);
            fs::write(&path, text).expect("write source");
            fs::File::options()
                .write(true)
                .open(&path)
                .and_then(|file| file.set_modified(modified))
                .expect("set modification time");
        };
        let all = |word: &str| [(); 3].map(|()| format!("\"{word}\""));
        run_sync(&mut client);
        assert_eq!(greetings(&mut client), all("one"));

        // A class that is in no file of the project.
        client
            .eval("Value subclass: AtPrompt\n  uses: E2eGreets\n")
            .expect("define a class at the prompt");
        for word in ["two", "six"] {
            write("src/greets.bt", &protocol("E2eGreets", word));
            let report = run_sync(&mut client);
            assert_eq!(greetings(&mut client), all(word), "{report}");
            assert_eq!(
                client.eval("AtPrompt new greeting").unwrap(),
                format!("\"{word}\""),
                "{report}"
            );
        }
        let unchanged = run_sync(&mut client);
        assert!(unchanged.contains("Reloaded 0 of 4"), "{unchanged}");

        // Another name in the file: the users do not compile, and are tried again.
        write("src/greets.bt", &protocol("E2eHello", "hello"));
        for _ in 0..2 {
            let report = run_sync(&mut client);
            for file in ["aa_first.bt", "zz_last.bt"] {
                assert!(report.contains(file), "no error for {file}: {report}");
            }
            assert!(
                report.contains("AaFirst still has the methods of the old E2eGreets; fix it"),
                "{report}"
            );
            // A class that is in no file is not lost either, nor counted as a file.
            assert!(
                report.contains("AtPrompt still has the methods of the old E2eGreets; fix it"),
                "{report}"
            );
            if with_session {
                assert!(report.contains("2 failed"), "{report}");
            }
        }
        // The users follow.
        write("src/aa_first.bt", &user("AaFirst", "E2eHello"));
        write("src/zz_last.bt", &user("ZzLast", "E2eHello"));
        let report = run_sync(&mut client);
        assert_eq!(greetings(&mut client), all("hello"), "{report}");

        // The file goes, and comes back.
        fs::remove_file(app.join("src/greets.bt")).expect("remove the protocol's file");
        for _ in 0..2 {
            let report = run_sync(&mut client);
            assert!(report.contains("aa_first.bt"), "{report}");
            assert!(
                report.contains("AaFirst still has the methods of the old E2eHello; fix it"),
                "{report}"
            );
        }
        write("src/greets.bt", &protocol("E2eHello", "back"));
        let report = run_sync(&mut client);
        assert_eq!(greetings(&mut client), all("back"), "{report}");

        // A load of the one file, by either name. The last is the one that the relative path
        // below does not resolve to.
        let file = app.join("src/greets.bt");
        #[cfg(unix)]
        let real = file.canonicalize().expect("the name without the link");
        #[cfg(not(unix))]
        let real = file.clone();
        for (word, file) in [("real", real), ("load", file)] {
            write("src/greets.bt", &protocol("E2eHello", word));
            // `\` starts an escape in a Beamtalk string.
            let path = file.to_string_lossy().replace('\\', "/");
            client
                .eval(&format!("Workspace load: \"{path}\""))
                .expect("load the protocol's file");
            assert_eq!(greetings(&mut client), all(word));
        }

        // By a relative path, and the protocol is gone from it.
        write("src/greets.bt", &protocol("E2eOther", "other"));
        let response = client
            .send_op(&RequestBuilder::eval("Workspace load: \"src/greets.bt\""))
            .expect("load the protocol's file by a relative path");
        let warnings = format!("{:?}", response.warnings);
        assert!(
            warnings.contains("These classes used E2eHello and keep the old methods"),
            "{warnings} {:?}",
            response.error
        );
    }
}

/// BT-6949: a dependency's file that goes, alone or with the dependency, takes its
/// protocol along, with a live edit of it, and another package's one of that name is
/// registered in its place.
#[test]
#[ignore = "slow test - run with `just test-repl-protocol`"]
#[serial(e2e)]
fn e2e_a_removed_protocol_file_leaves_another_packages_protocol() {
    let tmp_dir = tempfile::tempdir().expect("Failed to create temp directory");
    let app = tmp_dir.path().join("app");
    // `e2e_one` is built first.
    for (dir, name, other, dependencies) in [
        ("one", "e2e_one", "OneOther", ""),
        (
            "two",
            "e2e_two",
            "TwoOther",
            "e2e_one = { path = \"../one\" }\n",
        ),
    ] {
        write_package(
            &tmp_dir.path().join(dir),
            name,
            dependencies,
            &[
                (
                    "src/greets.bt",
                    "Protocol define: E2eGreets\n  greeting -> String => \"hello\"\n".to_string(),
                ),
                (
                    "src/waves.bt",
                    "Protocol define: E2eWaves\n  wave -> String => \"wave\"\n".to_string(),
                ),
                (
                    &format!("src/{other}.bt"),
                    format!("Value subclass: {other}\n"),
                ),
            ],
        );
    }
    let write_app = |second: &str| {
        write_package(
            &app,
            "e2e_app",
            &format!("e2e_one = {{ path = \"../one\" }}\n{second}"),
            &[("src/app_main.bt", "Value subclass: AppMain\n".to_string())],
        );
    };
    write_app("e2e_two = { path = \"../two\" }\n");
    build_project(&app);

    let manager = ProcessManager::start_library_project(&app, "e2e_app", &[]);
    let mut client = ReplClient::connect(manager.port).expect("Could not connect to REPL");
    let registered = |client: &mut ReplClient, name: &str| {
        client
            .eval(&format!(
                "((Erlang beamtalk_protocol_registry) protocol_info: #{name}) at: #module"
            ))
            .unwrap()
    };
    // How many protocol texts there are, and how many edits of `E2eGreets` are pending.
    let counts = |client: &mut ReplClient| {
        [
            "((Erlang beamtalk_workspace_meta) all_protocol_sources) size",
            "((Workspace changes collect: [:c | c className]) select: [:n | n =:= #E2eGreets]) size",
        ]
        .map(|expression| client.eval(expression).unwrap())
    };
    let edit = |client: &mut ReplClient| {
        client
            .eval("E2eGreets >> greeting => \"live\"")
            .expect("edit the registered protocol");
    };
    // One file of the second dependency goes.
    assert_eq!(registered(&mut client, "E2eWaves"), "#'bt@e2e_two@waves'");
    fs::remove_file(tmp_dir.path().join("two/src/waves.bt")).expect("remove the second one");
    sync(&mut client, &app).expect("sync without the second one");
    assert_eq!(registered(&mut client, "E2eWaves"), "#'bt@e2e_one@waves'");

    // The whole dependency goes, with a live edit of its other protocol.
    assert_eq!(registered(&mut client, "E2eGreets"), "#'bt@e2e_two@greets'");
    edit(&mut client);
    assert_eq!(counts(&mut client), ["3", "1"]);
    write_app("");
    sync(&mut client, &app).expect("sync without the second dependency");
    assert_eq!(registered(&mut client, "E2eGreets"), "#'bt@e2e_one@greets'");
    assert_eq!(counts(&mut client), ["2", "0"]);

    // The last one's file goes, with a live edit.
    edit(&mut client);
    fs::remove_file(tmp_dir.path().join("one/src/greets.bt")).expect("remove the last one");
    sync(&mut client, &app).expect("sync without the last one");
    assert_eq!(counts(&mut client), ["1", "0"]);
}

/// BT-6888: a sync fetches a git dependency whose pin changed. When that fails, the
/// old code goes on, and a project that did not change needs no network.
#[test]
#[ignore = "slow test - run with `just test-repl-protocol`"]
#[serial(e2e)]
fn e2e_sync_fetches_changed_git_dependency() {
    let tmp_dir = tempfile::tempdir().expect("Failed to create temp directory");
    let app = tmp_dir.path().join("app");
    let repo = tmp_dir.path().join("lib");
    create_repository(&repo);
    let release = |version: u32| {
        write_package(
            &repo,
            "e2e_git_lib",
            "",
            &[("src/git_counter.bt", counter_actor("GitCounter", version))],
        );
        tag_release(&repo, version);
    };
    let pin = |version: u32| {
        let url = file_url(&repo);
        write_package(
            &app,
            "e2e_git_app",
            &format!("e2e_git_lib = {{ git = \"{url}\", tag = \"v{version}\" }}\n"),
            &[(
                "src/git_app.bt",
                "Object subclass: GitApp\n  class answer -> Integer => 1\n".to_string(),
            )],
        );
    };
    release(1);
    release(2);
    pin(1);
    build_project(&app);

    let manager = ProcessManager::start_library_project(&app, "e2e_git_app", &[]);
    let mut client = ReplClient::connect(manager.port).expect("Could not connect to REPL");
    client.eval("c := GitCounter spawn").expect("spawn");
    assert_eq!(client.eval("c increment").unwrap(), "1");
    assert_eq!(client.eval("c version").unwrap(), "1");

    pin(2);
    let summary = sync(&mut client, &app).expect("sync the new pin");
    assert!(
        summary.ends_with("; dependencies reloaded: e2e_git_lib"),
        "{summary}"
    );
    assert_eq!(client.eval("c version").unwrap(), "2");
    assert_eq!(client.eval("c increment").unwrap(), "2");

    // The repository cannot be reached any more.
    fs::rename(&repo, tmp_dir.path().join("moved")).expect("move the repository");
    let summary = sync(&mut client, &app).expect("an unchanged project needs no repository");
    assert!(!summary.contains("dependencies"), "{summary}");
    pin(3);
    let error = sync(&mut client, &app).expect_err("sync a pin that cannot be fetched");
    assert!(error.contains("e2e_git_lib"), "{error}");
    assert_eq!(client.eval("c version").unwrap(), "2");
    assert_eq!(client.eval("c increment").unwrap(), "3");
    fs::rename(tmp_dir.path().join("moved"), &repo).expect("bring the repository back");
    release(3);
    sync(&mut client, &app).expect("sync the pin when it can be fetched");
    assert_eq!(client.eval("c version").unwrap(), "3");
    assert_eq!(client.eval("c increment").unwrap(), "4");
}

/// BT-6888: a live edit of a dependency's protocol survives a sync that fails. A new
/// version replaces it: a warning says where its text is, and it is no change any more.
#[test]
#[ignore = "slow test - run with `just test-repl-protocol`"]
#[serial(e2e)]
fn e2e_sync_reports_replaced_edits_of_a_dependency() {
    let tmp_dir = tempfile::tempdir().expect("Failed to create temp directory");
    let app = tmp_dir.path().join("app");
    let write_lib = |word: &str, last: &str| {
        write_package(
            &tmp_dir.path().join("lib"),
            "e2e_edited",
            "",
            &[
                (
                    "src/edited_greets.bt",
                    format!(
                        "Protocol define: EditedGreets\n  name -> String\n\n  \
                         greeting -> String => \"{word}\"\n"
                    ),
                ),
                (
                    "src/edited_last.bt",
                    format!(
                        "Value subclass: EditedLast\n  uses: EditedGreets\n\n  \
                         name -> String => \"lib\"\n{last}"
                    ),
                ),
            ],
        );
    };
    write_lib("one", "");
    write_package(
        &app,
        "e2e_edited_app",
        "e2e_edited = { path = \"../lib\" }\n",
        &[(
            "src/edited_user.bt",
            "Value subclass: EditedUser\n  uses: EditedGreets\n\n  name -> String => \"app\"\n"
                .to_string(),
        )],
    );
    build_project(&app);

    let manager = ProcessManager::start_library_project(&app, "e2e_edited_app", &[]);
    let mut client = ReplClient::connect(manager.port).expect("Could not connect to REPL");
    let state = |client: &mut ReplClient| {
        [
            "(((Erlang beamtalk_protocol_registry) protocol_info: #EditedGreets) at: #module) printString",
            "EditedUser new greeting",
            "EditedLast new greeting",
            "(Workspace changes) size",
        ]
        .map(|send| client.eval(send).expect(send))
    };
    // The workspace cannot compile the dependency's own user again: the edit says so.
    let response = client
        .send_op(&RequestBuilder::eval(
            "EditedGreets >> greeting => \"live\"",
        ))
        .expect("edit the protocol");
    let warnings = format!("{:?}", response.warnings);
    assert!(warnings.contains("EditedLast"), "{warnings}");
    assert!(!warnings.contains("EditedUser"), "{warnings}");
    let edited = state(&mut client);
    assert_eq!(edited[1..], ["\"live\"", "\"one\"", "1"]);

    write_lib("two", "  broken => ((\n");
    sync(&mut client, &app).expect_err("sync a broken dependency");
    assert_eq!(state(&mut client), edited);

    write_lib("two", "");
    let response = client
        .send_op(&RequestBuilder::load_project(&app.to_string_lossy(), false))
        .expect("sync the new version");
    let warnings = format!("{:?}", response.warnings);
    assert!(
        warnings.contains("your edits of EditedGreets"),
        "{warnings}"
    );
    let file = warnings
        .split("Their text is in ")
        .nth(1)
        .and_then(|rest| rest.split_inclusive(".bt").next())
        .expect("a file with the text");
    let text = fs::read_to_string(file).expect("read the text");
    assert!(text.contains("\"live\""), "{text}");
    let replaced = state(&mut client);
    assert_ne!(replaced[0], edited[0]);
    assert_eq!(replaced[1..], ["\"two\"", "\"two\"", "0"]);
}

/// How many changes the IDE's *Changes* page shows.
const SHOWN_CHANGES: &str = "((Workspace changes activeEntries) reject: \
                             [:e | e isShadowed or: [e isClean]]) size";

/// The `Shelf` of a dependency: two methods, and one more class below it.
fn shelf_files(name: &str, spare: u32) -> [(&'static str, String); 2] {
    [
        (
            "src/shelf.bt",
            format!(
                "/// Counts what is left — {name}.\nValue subclass: Shelf\n\n  \
                 free: used :: Integer -> Integer => 10 - used\n\n  \
                 name -> String => \"{name}\"\n\n  \
                 class spare -> Integer => {spare}\n"
            ),
        ),
        (
            "src/tall_shelf.bt",
            "Shelf subclass: TallShelf\n\n  height -> Integer => 3\n".to_string(),
        ),
    ]
}

/// The warnings of a sync that succeeds.
fn sync_warnings(client: &mut ReplClient, project_dir: &std::path::Path) -> String {
    let response = client
        .send_op(&RequestBuilder::load_project(
            &project_dir.to_string_lossy(),
            false,
        ))
        .expect("sync");
    assert!(response.errors.is_empty(), "sync: {:?}", response.errors);
    format!("{:?}", response.warnings)
}

/// BT-5166: a class of a path dependency is changed live. The change starts from the source
/// that the running code was built from, is never written to a file, and can be undone. It
/// survives a sync that fails and one that does not concern the dependency; a new version of
/// the dependency replaces it, and the sync says so.
#[test]
#[ignore = "slow test - run with `just test-repl-protocol`"]
#[serial(e2e)]
#[allow(clippy::too_many_lines)] // one workspace, several changes in a row
fn e2e_changes_a_class_of_a_path_dependency() {
    let tmp_dir = tempfile::tempdir().expect("Failed to create temp directory");
    let app = tmp_dir.path().join("app");
    let lib = tmp_dir.path().join("lib");
    let write_app = |answer: u32| {
        write_package(
            &app,
            "e2e_shelf_app",
            "e2e_shelf = { path = \"../lib\" }\n",
            &[(
                "src/shop.bt",
                format!(
                    "Object subclass: Shop\n  class free -> Integer => TallShelf new free: 2\n  \
                     class answer -> Integer => {answer}\n"
                ),
            )],
        );
    };
    write_app(1);
    write_package(&lib, "e2e_shelf", "", &shelf_files("one", 1));
    build_project(&app);

    let manager = ProcessManager::start_library_project(&app, "e2e_shelf_app", &[]);
    let mut client = ReplClient::connect(manager.port).expect("Could not connect to REPL");
    // The file is newer than what runs. A change of `free:` must not bring in the rest of it.
    write_package(&lib, "e2e_shelf", "", &shelf_files("two", 2));
    let on_disk = fs::read(lib.join("src/shelf.bt")).expect("read shelf.bt");

    client
        .eval("Shelf >> free: used => 100 - used")
        .expect("change a method of a dependency");
    let state = |client: &mut ReplClient| {
        ["Shop free", "Shelf new name", "Shelf spare", SHOWN_CHANGES]
            .map(|send| client.eval(send).expect(send))
    };
    assert_eq!(state(&mut client), ["98", "\"one\"", "1", "1"]);
    let entry = "(Workspace changes activeEntries) first";
    assert_eq!(client.eval(&format!("{entry} flushable")).unwrap(), "false");

    // Neither a save nor autoflush writes it.
    client.eval("Workspace autoflush: true").expect("autoflush");
    client
        .eval("Shelf compile: #name source: \"name -> String => \"\"live\"\"\"")
        .expect("compile:source:");
    client.eval("Workspace flush").expect("flush");
    client
        .eval("Workspace autoflush: false")
        .expect("autoflush");
    assert_eq!(state(&mut client), ["98", "\"live\"", "1", "2"]);
    assert_eq!(fs::read(lib.join("src/shelf.bt")).unwrap(), on_disk);

    client
        .eval("Workspace changes revert: ((Workspace changes activeEntries) detect: [:e | e selector == #name])")
        .expect("undo");
    assert_eq!(state(&mut client), ["98", "\"one\"", "1", "1"]);
    // As the MCP tool and the IDE send it.
    let saved = client
        .send_op(&RequestBuilder::save_method(
            "TallShelf",
            "height",
            "height -> Integer => 4",
        ))
        .expect("save a method");
    assert!(!saved.is_error(), "{saved:?}");
    assert_eq!(client.eval("TallShelf new height").unwrap(), "4");

    // Nothing of the dependency is loaded, so its changes stay.
    write_package(&lib, "e2e_shelf", "", &shelf_files("one", 1));
    write_app(2);
    sync(&mut client, &app).expect("sync a change of the project");
    assert_eq!(client.eval("Shop answer").unwrap(), "2");
    assert_eq!(state(&mut client), ["98", "\"one\"", "1", "2"]);

    // The new version of `Shelf` cannot be loaded after it: all goes back, the changes too.
    let mut broken = shelf_files("two", 2);
    broken[1].1.push_str("  broken => ((\n");
    write_package(&lib, "e2e_shelf", "", &broken);
    sync(&mut client, &app).expect_err("sync a broken dependency");
    assert_eq!(state(&mut client), ["98", "\"one\"", "1", "2"]);

    // `TallShelf` has no new version, but goes back to its file with the rest.
    write_package(&lib, "e2e_shelf", "", &shelf_files("two", 2));
    let warnings = sync_warnings(&mut client, &app);
    for class in ["Shelf", "TallShelf"] {
        assert!(
            warnings.contains(&format!("your edits of {class} in this workspace")),
            "{warnings}"
        );
    }
    assert_eq!(state(&mut client), ["8", "\"two\"", "2", "0"]);
    assert_eq!(client.eval("TallShelf new height").unwrap(), "3");

    // The next change starts from the new version.
    client
        .eval("Shelf class >> spare => 7")
        .expect("change the new version");
    assert_eq!(state(&mut client), ["8", "\"two\"", "7", "1"]);

    let refused = client
        .eval("Integer >> double => self * 2")
        .expect_err("change a class of the standard library");
    assert!(refused.contains("Integer"), "{refused}");
}

/// BT-5166: the same for a git dependency, whose checkout lies in `_build/deps`, with its header.
#[test]
#[ignore = "slow test - run with `just test-repl-protocol`"]
#[serial(e2e)]
fn e2e_changes_a_class_of_a_git_dependency() {
    let tmp_dir = tempfile::tempdir().expect("Failed to create temp directory");
    let app = tmp_dir.path().join("app");
    let repo = tmp_dir.path().join("lib");
    create_repository(&repo);
    for (version, name) in [(1, "one"), (2, "two")] {
        write_package(&repo, "e2e_git_shelf", "", &shelf_files(name, version));
        tag_release(&repo, version);
    }
    let pin = |version: u32| {
        let url = file_url(&repo);
        write_package(
            &app,
            "e2e_git_shelf_app",
            &format!("e2e_git_shelf = {{ git = \"{url}\", tag = \"v{version}\" }}\n"),
            &[(
                "src/shop.bt",
                "Object subclass: Shop\n  class free -> Integer => Shelf new free: 2\n".to_string(),
            )],
        );
    };
    pin(1);
    build_project(&app);

    let manager = ProcessManager::start_library_project(&app, "e2e_git_shelf_app", &[]);
    let mut client = ReplClient::connect(manager.port).expect("Could not connect to REPL");
    client
        .eval("Shelf >> free: used => 100 - used")
        .expect("change a method of a dependency");
    assert_eq!(client.eval("Shop free").unwrap(), "98");
    let flushable = client.eval("(Workspace changes activeEntries) first flushable");
    assert_eq!(flushable.unwrap(), "false");
    client
        .eval("Workspace changes revert: (Workspace changes activeEntries) first")
        .expect("undo");
    assert_eq!(client.eval("Shop free").unwrap(), "8");
    assert_eq!(client.eval(SHOWN_CHANGES).unwrap(), "0");

    client
        .eval("Shelf >> free: used => 50 - used")
        .expect("change it again");
    assert_eq!(client.eval("Shop free").unwrap(), "48");
    pin(2);
    // As the IDE syncs. The reply of the `load-project` op has the warning too: the test above.
    let synced = client
        .send_op(&RequestBuilder::eval("Workspace sync"))
        .expect("sync");
    assert!(!synced.is_error(), "{synced:?}");
    let warnings = format!("{:?}", synced.warnings);
    assert!(
        warnings.contains("your edits of Shelf in this workspace"),
        "{warnings}"
    );
    assert_eq!(client.eval("Shop free").unwrap(), "8");
    assert_eq!(client.eval("Shelf new name").unwrap(), "\"two\"");
    assert_eq!(client.eval(SHOWN_CHANGES).unwrap(), "0");
}

/// BT-5166: hot code loading works in a release with the compiler, for the application's own
/// classes and for those of its dependencies, though no source file is there.
#[test]
#[ignore = "slow test - run with `just test-repl-protocol`"]
#[serial(e2e)]
fn e2e_changes_classes_of_a_release() {
    let tmp_dir = tempfile::tempdir().expect("Failed to create temp directory");
    let app = tmp_dir.path().join("app");
    write_package(
        &tmp_dir.path().join("lib"),
        "e2e_release_shelf",
        "",
        &shelf_files("one", 1),
    );
    write_package(
        &app,
        "e2e_release_app",
        "e2e_release_shelf = { path = \"../lib\" }\n\n\
         [application]\nsupervisor = \"ShopSup\"\n\n\
         [release]\nconsole = true\ninclude-compiler = true\nsys-config = \"config/sys.config\"\n",
        &[
            (
                "src/shop_sup.bt",
                "Supervisor subclass: ShopSup\n\n  childSpecs => #()\n".to_string(),
            ),
            (
                "src/shop.bt",
                "Object subclass: Shop\n  class free -> Integer => TallShelf new free: 2\n  \
                 class answer -> Integer => 1\n"
                    .to_string(),
            ),
            (
                "config/sys.config",
                "[{beamtalk_workspace, [{tcp_port, 0}]}].\n".to_string(),
            ),
        ],
    );
    let manager = ProcessManager::start_release_of(app);
    let mut client = ReplClient::connect(manager.port).expect("Could not connect to REPL");
    assert_eq!(client.eval("Shop free").unwrap(), "8");
    for (free, answer) in [(100, 2), (50, 3)] {
        client
            .eval(&format!("Shelf >> free: used => {free} - used"))
            .expect("change a class of a dependency");
        client
            .eval(&format!("Shop class >> answer => {answer}"))
            .expect("change a class of the application");
        assert_eq!(client.eval("Shop free").unwrap(), (free - 2).to_string());
        assert_eq!(client.eval("Shop answer").unwrap(), answer.to_string());
    }
    assert_eq!(client.eval("Shelf new name").unwrap(), "\"one\"");
}

/// BT-6888: a sync loads a changed rebar3 package that is in use. A process keeps its
/// code of before, and while it runs code from two versions ago the sync is refused.
#[test]
#[ignore = "slow test - run with `just test-repl-protocol`"]
#[serial(e2e)]
fn e2e_sync_loads_changed_native_package() {
    let tmp_dir = tempfile::tempdir().expect("Failed to create temp directory");
    let app = tmp_dir.path().join("app");
    // rebar3 writes the `~` of a short name (`RUNNER~1`) as `\~` on Windows too, where
    // git then finds no repository.
    let root = beamtalk_core::paths::canonicalize(tmp_dir.path()).expect("the long name");
    let repo = |package: &str| root.join(package);
    let release = |package: &str, version: u32| {
        let repo = repo(package);
        fs::write(
            repo.join(format!("src/{package}.app.src")),
            format!(
                "{{application, {package}, [{{vsn, \"{version}.0.0\"}}, \
                 {{applications, [kernel, stdlib]}}]}}.\n"
            ),
        )
        .expect("write .app.src");
        fs::write(
            repo.join(format!("src/{package}.erl")),
            format!(
                "-module({package}).\n-export([version/0, start/0, serving/0, stop/0]).\n\
                 version() -> {version}.\n\
                 start() -> register({package}, spawn(fun serve/0)).\n\
                 serve() ->\n    receive\n        {{version, From}} ->\n            \
                 From ! {{serving, version()}},\n            serve();\n        \
                 {{stop, From}} -> From ! stopped\n    end.\n\
                 serving() -> {package} ! {{version, self()}}, receive {{serving, V}} -> V end.\n\
                 stop() -> {package} ! {{stop, self()}}, receive stopped -> true end.\n"
            ),
        )
        .expect("write .erl");
        tag_release(&repo, version);
    };
    let pin = |packages: &[(&str, u32)]| {
        let mut manifest =
            "[package]\nname = \"e2e_pkg_app\"\nversion = \"0.1.0\"\n\n[native.dependencies]\n"
                .to_string();
        for (package, version) in packages {
            let url = file_url(&repo(package));
            writeln!(
                manifest,
                "{package} = {{ git = \"{url}\", tag = \"v{version}\" }}"
            )
            .expect("write to a string");
        }
        fs::write(app.join("beamtalk.toml"), manifest).expect("write manifest");
    };
    for package in ["e2e_pkg", "e2e_pkg_added"] {
        create_repository(&repo(package));
        fs::create_dir_all(repo(package).join("src")).expect("create src");
        fs::write(repo(package).join("rebar.config"), "{deps, []}.\n").expect("write rebar.config");
        release(package, 1);
    }
    release("e2e_pkg", 2);
    release("e2e_pkg", 3);
    write_package(
        &app,
        "e2e_pkg_app",
        "",
        &[(
            "src/pkg_app.bt",
            "Object subclass: PkgApp\n  class version -> Integer => (Erlang e2e_pkg) version\n"
                .to_string(),
        )],
    );
    pin(&[("e2e_pkg", 1)]);
    build_project(&app);

    let manager = ProcessManager::start_library_project(&app, "e2e_pkg_app", &[]);
    let mut client = ReplClient::connect(manager.port).expect("Could not connect to REPL");
    let versions = |client: &mut ReplClient| {
        ["PkgApp version", "(Erlang e2e_pkg) serving"].map(|send| client.eval(send).expect(send))
    };
    client.eval("(Erlang e2e_pkg) start").expect("start");
    assert_eq!(versions(&mut client), ["1", "1"]);

    pin(&[("e2e_pkg", 2)]);
    let summary = sync(&mut client, &app).expect("sync the new version");
    assert!(
        summary.ends_with("; dependencies reloaded: e2e_pkg"),
        "{summary}"
    );
    assert_eq!(versions(&mut client), ["2", "1"]);

    pin(&[("e2e_pkg", 3), ("e2e_pkg_added", 1)]);
    let error = sync(&mut client, &app).expect_err("a process runs version 1");
    assert!(error.contains("e2e_pkg (module e2e_pkg)"), "{error}");
    assert_eq!(versions(&mut client), ["2", "1"]);

    client.eval("(Erlang e2e_pkg) stop").expect("stop");
    sync(&mut client, &app).expect("sync when nothing runs version 1");
    assert_eq!(client.eval("PkgApp version").unwrap(), "3");
    assert_eq!(client.eval("(Erlang e2e_pkg_added) version").unwrap(), "1");
}

/// BT-6524: a source file that declares only `type` aliases (no class or
/// protocol) is accepted by `beamtalk build`, so `load-project` must accept
/// it too, and the other loaded files must resolve its aliases.
#[test]
#[ignore = "slow test - run with `just test-repl-protocol`"]
#[serial(e2e)]
fn e2e_load_project_accepts_alias_only_file() {
    let manager = ProcessManager::start();
    let mut client = ReplClient::connect(manager.port).expect("Could not connect to REPL");
    let project = workspace_root().join("tests/repl-protocol/fixtures/alias_only_project");
    let response = client
        .send_op(&RequestBuilder::load_project(
            &project.to_string_lossy(),
            false,
        ))
        .expect("load-project failed");
    assert!(
        !response.is_error() && response.errors.is_empty(),
        "alias-only file rejected: {:?}",
        response.errors
    );
    assert!(
        response
            .classes
            .as_deref()
            .unwrap_or_default()
            .contains(&"AliasUser".to_string()),
        "the sibling class loads: {:?}",
        response.classes
    );
    assert_eq!(
        client.eval("AliasUser new echo: 3").expect("echo"),
        "3",
        "the class that uses the aliases loads and runs"
    );
}

/// BT-7127: a project load, and a sync after it, load a superclass first,
/// whatever its file is called. So no class is compiled as an actor for want of
/// its superclass, and none is reported.
#[test]
#[ignore = "slow test - run with `just test-repl-protocol`"]
#[serial(e2e)]
fn e2e_load_project_is_silent_about_a_superclass_that_sorts_later() {
    let tmp_dir = tempfile::tempdir().expect("Failed to create temp directory");
    let app = tmp_dir.path().join("app");
    let kid =
        |kid: &str, top: &str| format!("{top} subclass: {kid}\n  field: f = 1\n  a => self.f\n");
    let top = |top: &str| format!("Value subclass: {top}\n  t => 1\n");
    let manager = ProcessManager::start();
    let mut client = ReplClient::connect(manager.port).expect("Could not connect to REPL");
    for (kid_name, top_name, files) in [
        ("OrderKid", "OrderTop", ["src/a_kid.bt", "src/z_top.bt"]),
        ("OrderLate", "OrderLast", ["src/b_late.bt", "src/y_last.bt"]),
    ] {
        write_package(
            &app,
            "e2e_order",
            "",
            &[
                (files[0], kid(kid_name, top_name)),
                (files[1], top(top_name)),
            ],
        );
        let response = client
            .send_op(&RequestBuilder::load_project(&app.to_string_lossy(), false))
            .expect("load-project");
        assert!(response.errors.is_empty(), "{:?}", response.errors);
        assert!(
            response.warnings.as_deref().unwrap_or_default().is_empty(),
            "{:?}",
            response.warnings
        );
        assert_eq!(client.eval(&format!("{kid_name} new a")).expect("new"), "1");
    }
}

/// BT-6837: a project, or a dependency on disk, that needs a newer Beamtalk is
/// refused by `load-project` (`:sync`, MCP `load_project`) with the message
/// `beamtalk build` gives, and nothing of it is loaded.
#[test]
#[ignore = "slow test - run with `just test-repl-protocol`"]
#[serial(e2e)]
fn e2e_load_project_refuses_a_newer_min_beamtalk() {
    let tmp_dir = tempfile::tempdir().expect("Failed to create temp directory");
    let write = |name: &str, manifest: &str, class: &str| {
        let root = tmp_dir.path().join(name);
        fs::create_dir_all(root.join("src")).unwrap();
        fs::write(
            root.join("beamtalk.toml"),
            format!("[package]\nname = \"{name}\"\nversion = \"1.0.0\"\n{manifest}"),
        )
        .unwrap();
        fs::write(
            root.join(format!("src/{class}.bt")),
            format!("Value subclass: {class}\n  answer -> Integer => 42\n"),
        )
        .unwrap();
        root
    };
    write("newer_dep", "min-beamtalk = \"999.0.0\"\n", "NewerDepThing");
    let project = write(
        "newer_app",
        "\n[dependencies]\nnewer_dep = { path = \"../newer_dep\" }\n",
        "NewerAppThing",
    );
    let manager = ProcessManager::start();
    let mut client = ReplClient::connect(manager.port).expect("Could not connect to REPL");
    let message = client
        .send_op(&RequestBuilder::load_project(
            &project.to_string_lossy(),
            false,
        ))
        .expect_err("loaded a project that is too new");
    assert!(
        message.contains("newer_dep 1.0.0 (required by newer_app) needs Beamtalk 999.0.0 or newer"),
        "{message}"
    );
    assert!(
        client.eval("NewerAppThing new answer").is_err(),
        "nothing is loaded"
    );
}

/// BT-6589: `:help <Alias>` answers for an alias declared in a file the
/// workspace loaded (not typed at the prompt, not stdlib), with its
/// parameter list, its doc comment and the recursive marker.
#[test]
#[ignore = "slow test - run with `just test-repl-protocol`"]
#[serial(e2e)]
fn e2e_help_covers_alias_from_loaded_file() {
    // The workspace's project is where `:help` looks, as `beamtalk repl` in a
    // project directory sets it: copy the fixture to a temp project root.
    let tmp_dir = tempfile::tempdir().expect("Failed to create temp directory");
    let project = tmp_dir.path();
    let fixture = workspace_root().join("tests/repl-protocol/fixtures/alias_help_project");
    fs::copy(fixture.join("beamtalk.toml"), project.join("beamtalk.toml"))
        .expect("Failed to copy manifest");
    fs::create_dir_all(project.join("src")).expect("Failed to create src dir");
    fs::copy(fixture.join("src/types.bt"), project.join("src/types.bt"))
        .expect("Failed to copy alias source");
    let manager = ProcessManager::start_library_project(project, "alias_help", &[]);
    let mut client = ReplClient::connect(manager.port).expect("Could not connect to REPL");
    let response = client
        .send_op(&RequestBuilder::load_project(
            &project.to_string_lossy(),
            false,
        ))
        .expect("load-project failed");
    assert!(
        !response.is_error() && response.errors.is_empty(),
        "alias project rejected: {:?}",
        response.errors
    );
    let pair = client
        .eval("Beamtalk help: LoadedPair")
        .expect(":help LoadedPair");
    assert!(
        pair.contains("type LoadedPair(K, V) = Tuple(K, V)"),
        "head carries the parameter list: {pair}"
    );
    assert!(pair.contains("A pair of values."), "doc comment: {pair}");
    assert!(
        !pair.contains("Recursive"),
        "a non-recursive alias is not marked: {pair}"
    );
    let tree = client
        .eval("Beamtalk help: LoadedTree")
        .expect(":help LoadedTree");
    assert!(
        tree.contains("type LoadedTree = Integer | List(LoadedTree)"),
        "declaration: {tree}"
    );
    assert!(tree.contains("Recursive: yes"), "recursive marker: {tree}");
    let color = client
        .eval("Beamtalk help: LoadedColor")
        .expect(":help LoadedColor");
    assert!(
        color.contains("type LoadedColor = #red | #green"),
        "non-parametric alias: {color}"
    );
    assert!(
        !color.contains("Recursive"),
        "a non-recursive alias is not marked: {color}"
    );
}

/// BT-6625: a recursive alias typed at the prompt gets the same `Recursive: yes`
/// marker `:help` shows for a project alias; a plain one does not.
#[test]
#[ignore = "slow test - run with `just test-repl-protocol`"]
#[serial(e2e)]
fn e2e_help_marks_recursive_alias_typed_at_repl() {
    let manager = ProcessManager::start();
    let mut client = ReplClient::connect(manager.port).expect("Could not connect to REPL");
    client
        .eval("type ReplTree = Integer | List(ReplTree)")
        .expect("declare recursive alias");
    client
        .eval("type ReplColor = #red | #green")
        .expect("declare plain alias");
    let tree = client
        .eval("Beamtalk help: ReplTree")
        .expect(":help ReplTree");
    assert!(tree.contains("Recursive: yes"), "recursive marker: {tree}");
    let color = client
        .eval("Beamtalk help: ReplColor")
        .expect(":help ReplColor");
    assert!(
        !color.contains("Recursive"),
        "a non-recursive alias is not marked: {color}"
    );
}

/// BT-6625: a node started outside a project (its cwd holds no `beamtalk.toml`)
/// finds the project's aliases with `:help` once `load-project` has run.
#[test]
#[ignore = "slow test - run with `just test-repl-protocol`"]
#[serial(e2e)]
fn e2e_help_finds_project_alias_after_load_project_on_projectless_node() {
    let tmp_dir = tempfile::tempdir().expect("Failed to create temp directory");
    let project = tmp_dir.path();
    let fixture = workspace_root().join("tests/repl-protocol/fixtures/alias_help_project");
    fs::copy(fixture.join("beamtalk.toml"), project.join("beamtalk.toml"))
        .expect("Failed to copy manifest");
    fs::create_dir_all(project.join("src")).expect("Failed to create src dir");
    fs::copy(fixture.join("src/types.bt"), project.join("src/types.bt"))
        .expect("Failed to copy alias source");
    let manager = ProcessManager::start();
    let mut client = ReplClient::connect(manager.port).expect("Could not connect to REPL");
    let before = client
        .eval("Beamtalk help: LoadedPair")
        .expect_err(":help before load must not find the alias");
    assert!(
        before.contains("No class is called `LoadedPair`."),
        "no project is loaded yet: {before}"
    );
    let response = client
        .send_op(&RequestBuilder::load_project(
            &project.to_string_lossy(),
            false,
        ))
        .expect("load-project failed");
    assert!(
        !response.is_error() && response.errors.is_empty(),
        "alias project rejected: {:?}",
        response.errors
    );
    let pair = client
        .eval("Beamtalk help: LoadedPair")
        .expect(":help LoadedPair");
    assert!(
        pair.contains("type LoadedPair(K, V) = Tuple(K, V)"),
        "help after load-project: {pair}"
    );
}

/// BT-4940: a path dependency's beams live under the consumer's
/// `_build/deps/<name>/ebin` (outside any package) and embed a path relative
/// to the dependency's own root. `sourceFile` must name the dependency's
/// file (the consumer has no file at that relative path, so a resolver that
/// used the consumer's root would answer a path that does not exist).
#[test]
#[ignore = "slow test - run with `just test-repl-protocol`"]
#[serial(e2e)]
fn e2e_path_dependency_source_file_resolves_to_the_dependency() {
    let tmp_dir = tempfile::tempdir().expect("Failed to create temp directory");
    let root = tmp_dir.path();
    let dep_dir = root.join("dep_pkg");
    let app_dir = root.join("app");
    for dir in [&dep_dir, &app_dir] {
        fs::create_dir_all(dir.join("src")).expect("mkdir src");
    }
    fs::write(
        dep_dir.join("beamtalk.toml"),
        "[package]\nname = \"dep_pkg\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    let dep_file = dep_dir.join("src/DepThingBt4940.bt");
    fs::write(&dep_file, "Value subclass: DepThingBt4940\n  answer => 1\n").unwrap();
    fs::write(
        app_dir.join("beamtalk.toml"),
        "[package]\nname = \"app\"\nversion = \"0.1.0\"\n\n\
         [dependencies]\ndep_pkg = { path = \"../dep_pkg\" }\n",
    )
    .unwrap();

    fs::write(
        app_dir.join("src/AppThingBt4940.bt"),
        "Value subclass: AppThingBt4940\n  answer => 2\n",
    )
    .unwrap();

    let status = Command::new(env!("CARGO_BIN_EXE_beamtalk"))
        .args(["build", "."])
        .current_dir(&app_dir)
        .status()
        .expect("Failed to run beamtalk build");
    assert!(status.success(), "beamtalk build failed");

    let dep_ebin = app_dir.join("_build/deps/dep_pkg/ebin");
    let manager = ProcessManager::start_library_project(&app_dir, "app", &[dep_ebin]);
    let mut client = ReplClient::connect(manager.port).expect("Could not connect to REPL");

    let shown = client
        .eval("DepThingBt4940 sourceFile")
        .expect("sourceFile");
    let resolved = fs::canonicalize(shown.trim_matches('"')).expect("sourceFile must exist");
    assert_eq!(
        resolved,
        fs::canonicalize(&dep_file).unwrap(),
        "dependency sourceFile must be the dependency's file, got {shown}"
    );
}

/// Build `app` (depending on `../dep_pkg` by path) under `root` and return
/// `(app_dir, dep_file)`; the dependency's class is `class`.
fn build_app_with_path_dependency(root: &Path, class: &str) -> (PathBuf, PathBuf) {
    let dep_dir = root.join("dep_pkg");
    let app_dir = root.join("app");
    for dir in [&dep_dir, &app_dir] {
        fs::create_dir_all(dir.join("src")).expect("mkdir src");
    }
    fs::write(
        dep_dir.join("beamtalk.toml"),
        "[package]\nname = \"dep_pkg\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    let dep_file = dep_dir.join(format!("src/{class}.bt"));
    fs::write(
        &dep_file,
        format!("Value subclass: {class}\n  answer => 1\n"),
    )
    .unwrap();
    fs::write(
        app_dir.join("beamtalk.toml"),
        "[package]\nname = \"app\"\nversion = \"0.1.0\"\n\n\
         [dependencies]\ndep_pkg = { path = \"../dep_pkg\" }\n",
    )
    .unwrap();
    fs::write(
        app_dir.join("src/AppThingBt4957.bt"),
        "Value subclass: AppThingBt4957\n  answer => 2\n",
    )
    .unwrap();
    let status = Command::new(env!("CARGO_BIN_EXE_beamtalk"))
        .args(["build", "."])
        .current_dir(&app_dir)
        .status()
        .expect("Failed to run beamtalk build");
    assert!(status.success(), "beamtalk build failed");
    (app_dir, dep_file)
}

/// BT-4957: the consumer and its path dependency move together (`mv ws ws2`,
/// a CI cache restore of `_build/`) and the build is reused without a
/// recompile. `sourceFile` must name the dependency's file in the new
/// location, not the old (now missing) one.
#[test]
#[ignore = "slow test - run with `just test-repl-protocol`"]
#[serial(e2e)]
fn e2e_path_dependency_source_file_survives_a_moved_tree() {
    let tmp_dir = tempfile::tempdir().expect("Failed to create temp directory");
    let before = tmp_dir.path().join("before");
    fs::create_dir_all(&before).unwrap();
    let (_, _) = build_app_with_path_dependency(&before, "DepThingBt4957");

    let after = tmp_dir.path().join("after");
    fs::rename(&before, &after).expect("move the tree");
    let app_dir = after.join("app");
    let dep_file = after.join("dep_pkg/src/DepThingBt4957.bt");

    let dep_ebin = app_dir.join("_build/deps/dep_pkg/ebin");
    let manager = ProcessManager::start_library_project(&app_dir, "app", &[dep_ebin]);
    let mut client = ReplClient::connect(manager.port).expect("Could not connect to REPL");

    let shown = client
        .eval("DepThingBt4957 sourceFile")
        .expect("sourceFile");
    let resolved = fs::canonicalize(shown.trim_matches('"'))
        .unwrap_or_else(|e| panic!("sourceFile must exist after the move ({shown}): {e}"));
    assert_eq!(resolved, fs::canonicalize(&dep_file).unwrap());
}

/// BT-4958: the workspace is copied (`cp -r`), not moved, and built again
/// without touching the dependency. `sourceFile` must name the copy's file,
/// not the original tree's.
#[test]
#[ignore = "slow test - run with `just test-repl-protocol`"]
#[serial(e2e)]
fn e2e_path_dependency_source_file_follows_a_copied_workspace() {
    let tmp_dir = tempfile::tempdir().expect("Failed to create temp directory");
    let before = tmp_dir.path().join("before");
    fs::create_dir_all(&before).unwrap();
    let (_, original_file) = build_app_with_path_dependency(&before, "DepThingBt4958");

    let after = tmp_dir.path().join("after");
    let status = Command::new("cp")
        .arg("-r")
        .arg(&before)
        .arg(&after)
        .status()
        .expect("copy the tree");
    assert!(status.success(), "cp -r failed");
    let app_dir = after.join("app");
    let status = Command::new(env!("CARGO_BIN_EXE_beamtalk"))
        .args(["build", "."])
        .current_dir(&app_dir)
        .status()
        .expect("Failed to run beamtalk build");
    assert!(status.success(), "beamtalk build failed in the copy");

    let dep_ebin = app_dir.join("_build/deps/dep_pkg/ebin");
    let manager = ProcessManager::start_library_project(&app_dir, "app", &[dep_ebin]);
    let mut client = ReplClient::connect(manager.port).expect("Could not connect to REPL");

    let shown = client
        .eval("DepThingBt4958 sourceFile")
        .expect("sourceFile");
    let resolved = fs::canonicalize(shown.trim_matches('"'))
        .unwrap_or_else(|e| panic!("sourceFile must exist ({shown}): {e}"));
    assert_eq!(
        resolved,
        fs::canonicalize(after.join("dep_pkg/src/DepThingBt4958.bt")).unwrap(),
        "sourceFile must name the copy's file, not {}",
        original_file.display()
    );
}

/// BT-4957: a marker that is not valid UTF-8 (a dependency root with
/// non-UTF-8 bytes) gives no source file: `reload` raises `no_source_file`
/// rather than opening a relative path that could be the consumer's file.
#[cfg(unix)]
#[test]
#[ignore = "slow test - run with `just test-repl-protocol`"]
#[serial(e2e)]
fn e2e_path_dependency_with_unreadable_marker_cannot_reload() {
    let tmp_dir = tempfile::tempdir().expect("Failed to create temp directory");
    let (app_dir, _) = build_app_with_path_dependency(tmp_dir.path(), "DepThingBt4957b");
    // The consumer has a file at the dependency's embedded relative path.
    fs::write(
        app_dir.join("src/DepThingBt4957b.bt"),
        "Value subclass: DepThingBt4957b\n  answer => 99\n",
    )
    .unwrap();
    let dep_ebin = app_dir.join("_build/deps/dep_pkg/ebin");
    fs::write(dep_ebin.join(".beamtalk-source-root"), [0xff, 0xfe, 0xfd]).unwrap();

    let manager = ProcessManager::start_library_project(&app_dir, "app", &[dep_ebin]);
    let mut client = ReplClient::connect(manager.port).expect("Could not connect to REPL");

    assert_eq!(
        client.eval("DepThingBt4957b sourceFile").unwrap(),
        "nil",
        "an unreadable marker gives no source file"
    );
    let err = client
        .eval("DepThingBt4957b reload")
        .expect_err("reload must fail, not reload the consumer's file");
    assert!(err.contains("no source file"), "unexpected error: {err}");
    assert_eq!(client.eval("DepThingBt4957b new answer").unwrap(), "1");
}

/// Run explicitly with: `cargo test --test repl_protocol -- --ignored` or `just test-repl-protocol`
#[test]
#[ignore = "slow test - run with `just test-repl-protocol`"]
#[serial(e2e)]
fn e2e_inline_class_trailing_expressions() {
    let manager = ProcessManager::start();
    let mut client = ReplClient::connect(manager.port).expect("Failed to connect to REPL");

    // Use a unique class name per run to avoid collisions with pre-existing REPL state.
    let class_name = format!(
        "BT885Counter{}",
        std::time::SystemTime::now()
            .duration_since(std::time::UNIX_EPOCH)
            .unwrap_or_default()
            .as_micros()
    );

    // Class definition followed by an expression in one eval call.
    // Before the fix, this returned the class name. After the fix, it should
    // return the result of '{class_name} new count' (0).
    let source = format!(
        "Value subclass: {class_name}\n  field: count = 0\n  count => self.count\n{class_name} new count"
    );
    let result = client.eval(&source).expect("Eval failed");
    assert_eq!(
        result, "0",
        "Expected trailing expression result (0), got class name or error: {result}"
    );

    // Verify class was also registered (can still use it in subsequent evals).
    let result2 = client
        .eval(&format!("{class_name} new count"))
        .expect("Second eval failed");
    assert_eq!(result2, "0", "Class should still be registered: {result2}");
}

/// Run explicitly with: `cargo test --test repl_protocol -- --ignored` or `just test-repl-protocol`
#[test]
#[ignore = "slow test - run with `just test-repl-protocol`"]
#[serial(e2e)]
fn e2e_language_tests() {
    // Check if test cases directory exists
    let cases_dir = test_cases_dir();
    if !cases_dir.exists() {
        eprintln!(
            "E2E test cases directory not found: {}",
            cases_dir.display()
        );
        eprintln!("Skipping E2E tests. Create test cases in tests/repl-protocol/cases/*.btscript");
        return;
    }

    // Start BEAM REPL with OS-assigned port
    let manager = ProcessManager::start();

    // Connect to REPL
    let mut client = match ReplClient::connect(manager.port) {
        Ok(c) => c,
        Err(e) => {
            eprintln!("Failed to connect to REPL on port {}: {e}", manager.port);
            eprintln!("Make sure the REPL backend is running");
            panic!("Could not connect to REPL");
        }
    };

    // Find all test files (sorted for deterministic execution order).
    // `release_console_*.btscript` files are excluded here — they assert
    // against a `mode => release` node (ADR 0125 §1.5/§1.6, BT-3575) and
    // are run by their own dedicated test functions below, each against
    // its own release-mode fixture, not this shared workspace-mode node.
    // `release_smoke.btscript` is excluded for the same reason — it asserts
    // against a *real*, `beamtalk release`-assembled console (BT-3576).
    // `distribution.btscript` is excluded for the same reason again — it
    // asserts against a genuine two-node fixture (ADR 0126, BT-3605 Phase
    // 7), run by its own dedicated test below.
    let mut test_files: Vec<PathBuf> = fs::read_dir(&cases_dir)
        .expect("Failed to read test cases directory")
        .filter_map(|entry| {
            let entry = entry.ok()?;
            let path = entry.path();
            if path.extension().is_some_and(|ext| ext == "btscript")
                && !is_release_console_case(&path)
                && !is_release_smoke_case(&path)
                && !is_distribution_case(&path)
            {
                Some(path)
            } else {
                None
            }
        })
        .collect();
    test_files.sort();

    if test_files.is_empty() {
        eprintln!("No test files found in {}", cases_dir.display());
        eprintln!("Create test cases with .btscript extension");
        return;
    }

    eprintln!("E2E: Found {} test file(s)", test_files.len());

    // Run all test files
    let mut total_passed = 0;
    let mut all_failures = Vec::new();

    for test_file in &test_files {
        eprintln!("E2E: Running {}...", test_file.display());
        let (passed, failures) = run_test_file(test_file, &mut client);
        total_passed += passed;
        all_failures.extend(failures);
    }

    // Report results
    let total_tests = total_passed + all_failures.len();
    eprintln!("\nE2E Results: {total_passed}/{total_tests} tests passed");

    if !all_failures.is_empty() {
        eprintln!("\nFailures:");
        for failure in &all_failures {
            eprintln!("  - {failure}");
        }
        panic!(
            "E2E tests failed: {} of {} tests failed",
            all_failures.len(),
            total_tests
        );
    }
}

/// `release_console_*.btscript` files assert against a `mode => release`
/// node instead of the shared workspace-mode one `e2e_language_tests`
/// connects to (ADR 0125 §1.5/§1.6, BT-3575) — see `is_release_console_case`.
fn is_release_console_case(path: &std::path::Path) -> bool {
    path.file_stem()
        .and_then(|s| s.to_str())
        .is_some_and(|s| s.starts_with("release_console_"))
}

/// Run every `.btscript` case file matching `predicate` against a fresh
/// dedicated-fixture node, and panic naming every failure — the shared body
/// behind the release-mode fixture tests below. `predicate` is the whole
/// selection: callers combine "which dedicated-fixture family" with "which
/// file in that family" themselves (e.g. `is_release_console_case(p) &&
/// p.file_stem() == Some("release_console_default")`).
fn run_release_console_cases(
    manager: &ProcessManager,
    clear_bindings: bool,
    predicate: impl Fn(&std::path::Path) -> bool,
) {
    let mut client = match ReplClient::connect(manager.port) {
        Ok(c) => c,
        Err(e) => panic!(
            "Failed to connect to release-mode REPL on port {}: {e}",
            manager.port
        ),
    };

    let cases_dir = test_cases_dir();
    let mut test_files: Vec<PathBuf> = fs::read_dir(&cases_dir)
        .expect("Failed to read test cases directory")
        .filter_map(|entry| {
            let entry = entry.ok()?;
            let path = entry.path();
            if path.extension().is_some_and(|ext| ext == "btscript") && predicate(&path) {
                Some(path)
            } else {
                None
            }
        })
        .collect();
    test_files.sort();
    assert!(
        !test_files.is_empty(),
        "no matching dedicated-fixture .btscript case file found in {}",
        cases_dir.display()
    );

    let mut total_passed = 0;
    let mut all_failures = Vec::new();
    for test_file in &test_files {
        eprintln!("E2E: Running {}...", test_file.display());
        let (passed, failures) = run_test_file_opts(test_file, &mut client, clear_bindings);
        total_passed += passed;
        all_failures.extend(failures);
    }

    let total_tests = total_passed + all_failures.len();
    eprintln!("\nE2E release-console results: {total_passed}/{total_tests} tests passed");
    if !all_failures.is_empty() {
        eprintln!("\nFailures:");
        for failure in &all_failures {
            eprintln!("  - {failure}");
        }
        panic!(
            "E2E release-console tests failed: {} of {} tests failed",
            all_failures.len(),
            total_tests
        );
    }
}

/// The default release: `console = true`, no `include-compiler` (ADR 0125
/// §1.5). `eval`/method-definition/`reload` are refused with
/// `release_mode_no_compiler`, `flush`/`removeFromSystem` with
/// `release_mode_no_workspace`; `run-entry`, `inspect`, `actors` and
/// `sessions` still answer, and `Beamtalk releaseInfo`/`shapeManifest` are
/// reachable through `run-entry` (the only compile-free path — `class`
/// methods on `Beamtalk`, see `stdlib/src/beamtalk.bt`).
/// `release_console_default.btscript` skips `clear_bindings` (itself an
/// `eval`) — see `run_test_file_opts`'s doc.
#[test]
#[ignore = "slow test - run with `just test-repl-protocol`"]
#[serial(e2e)]
fn e2e_release_mode_console_default_tests() {
    let manager = ProcessManager::start_release(false);
    run_release_console_cases(&manager, false, |p| {
        is_release_console_case(p)
            && p.file_stem().and_then(|s| s.to_str()) == Some("release_console_default")
    });
}

/// The `include-compiler` release (ADR 0125 §1.5): `eval` works again, so
/// `Beamtalk releaseInfo` is reachable through the ordinary `eval` path
/// too, on top of the always-available `run-entry` one.
#[test]
#[ignore = "slow test - run with `just test-repl-protocol`"]
#[serial(e2e)]
fn e2e_release_mode_console_include_compiler_tests() {
    let manager = ProcessManager::start_release(true);
    run_release_console_cases(&manager, true, |p| {
        is_release_console_case(p)
            && p.file_stem().and_then(|s| s.to_str()) == Some("release_console_include_compiler")
    });
}

/// `release_smoke.btscript` asserts against `ProcessManager::start_real_release`'s
/// node instead of the shared workspace-mode one — see `is_release_smoke_case`.
fn is_release_smoke_case(path: &std::path::Path) -> bool {
    path.file_stem().and_then(|s| s.to_str()) == Some("release_smoke")
}

/// ADR 0125 §1.1/§1.5/§1.6 end-to-end release-console coverage (BT-3576):
/// unlike `e2e_release_mode_console_*_tests` above (BT-3575's hand-started
/// `beamtalk_workspace_sup:start_link/1` fixture), this attaches to a
/// *real* `beamtalk release`-assembled artifact, booted from its own
/// generated `.rel`/`start.boot`/`sys.config` — the same app-env-driven
/// start path (`beamtalk_workspace_app:start/2`) and `.app` module
/// activation a deployed release goes through — and exercises `run-entry`
/// plus the `release_mode_no_compiler` refusal against it.
#[test]
#[ignore = "slow test - run with `just test-repl-protocol`"]
#[serial(e2e)]
fn e2e_release_smoke_test() {
    let manager = ProcessManager::start_real_release();
    run_release_console_cases(&manager, false, is_release_smoke_case);
}

fn is_distribution_case(path: &std::path::Path) -> bool {
    path.file_stem().and_then(|s| s.to_str()) == Some("distribution")
}

/// Extract the `name@host` atom text out of a `Node>>printString` result,
/// e.g. `"Node(worker@localhost)"` → `"worker@localhost"`.
fn node_name_from_print_string(rendered: &str) -> String {
    rendered
        .trim()
        // BT-4167: printString answers a String, so the REPL shows it quoted.
        .trim_matches('"')
        .trim_start_matches("Node(")
        .trim_end_matches(')')
        .to_string()
}

/// ADR 0126 (Distribution and Location-Transparent Actors) end-to-end
/// coverage, BT-3605 Phase 7 — the epic's own required e2e test exercising
/// the feature from the REPL rather than unit/BUnit coverage alone.
///
/// Boots a genuine **second**, independent workspace node
/// (`ProcessManager::start_named`, reusing the exact same startup path
/// `ProcessManager::start` does — AGENTS.md "No duplicate implementations")
/// alongside the usual e2e fixture, connects to it directly to pre-load
/// `Counter` there (a remote spawn resolves its class *by name on the
/// target node*, ADR 0126 §3 — `spawnOn:` would otherwise answer
/// `class_not_found`), reads back the peer's own `Node current printString`
/// so the exact `name@host` atom is known without guessing at hostname
/// formatting, splices it into `distribution.btscript`'s `__PEER_NODE__`
/// placeholder, and runs the case file against the *primary* node's REPL —
/// exactly the two-node scenario `Node current` / `Node named:aPeer
/// connect` / `Counter spawnOn:` / `Node connected` / `ProcessNavigation
/// on:` exercise from a real REPL session.
///
/// Boots two independently-spawned distributed-Erlang nodes, both named
/// `sname@localhost` (`ProcessManager::start_named`, BT-3618) rather than
/// `sname@<hostname>`: on a GitHub Actions runner the machine hostname
/// resolves to the VM's private, non-loopback IP, where nothing answers
/// epmd (`just` pins `ERL_EPMD_ADDRESS=127.0.0.1` for every recipe, so an
/// epmd either node starts is loopback-bound only), so `Node connect`
/// answered `false` in CI before this fix — the same root cause
/// `beamtalk_dist_test_helper.erl`'s `unique_node_name/1` already
/// documents and fixes for the `EUnit` two-node harness (BT-3609). This test
/// used to be gated behind a `BEAMTALK_TWO_NODE_TESTS=1` opt-in and run as
/// an optional, `continue-on-error` CI step for exactly that reason; both
/// are gone now that the root cause is fixed, and it runs as a normal
/// blocking part of `just test-repl-protocol`.
#[test]
#[ignore = "slow test - run with `just test-repl-protocol`"]
#[serial(e2e)]
fn e2e_distribution_tests() {
    let primary = ProcessManager::start();
    let peer_sname = format!("bt_e2e_dist_peer_{}", std::process::id());
    let peer = ProcessManager::start_named(&peer_sname, "e2e-dist-peer");

    // Pre-load `Counter` on the peer node directly — `spawnOn:` resolves its
    // class by name *there*, not on the primary node the case file's REPL
    // client is connected to. Also start `E2EAppSupervisor` there (the same
    // fixture `supervision_tree_introspection.btscript` uses locally) so the
    // peer's `default`-scope supervision tree is non-empty — `ProcessNavigation
    // on:` would otherwise have nothing to show, since a bare `spawnOn:` actor
    // is deliberately unsupervised (ADR 0126 §3) and so never appears in it.
    let mut peer_client = ReplClient::connect(peer.port).expect("Failed to connect to peer REPL");
    peer_client
        .load_file("tests/repl-protocol/fixtures/counter.bt")
        .expect("Failed to load Counter fixture onto the peer node");
    peer_client
        .load_file("tests/repl-protocol/fixtures/e2e_app_supervisor.bt")
        .expect("Failed to load E2EAppSupervisor fixture onto the peer node");
    peer_client
        .eval("(E2EAppSupervisor supervise) unwrap")
        .expect("Failed to start E2EAppSupervisor on the peer node");
    let peer_node_print_string = peer_client
        .eval_to_string("Node current printString")
        .expect("Failed to read the peer node's own identity");
    let peer_node_name = node_name_from_print_string(&peer_node_print_string);
    eprintln!("E2E: distribution peer node is {peer_node_name}");

    let mut primary_client =
        ReplClient::connect(primary.port).expect("Failed to connect to primary REPL");

    let cases_dir = test_cases_dir();
    let case_path = cases_dir.join("distribution.btscript");
    assert!(
        case_path.exists(),
        "distribution.btscript not found in {}",
        cases_dir.display()
    );
    let template = fs::read_to_string(&case_path).expect("Failed to read distribution.btscript");
    let rendered = template.replace("__PEER_NODE__", &peer_node_name);

    // Write the substituted script under the primary node's own dedicated
    // project dir (already created and cleaned up by `ProcessManager`) so
    // `run_test_file` can read it back by path like any other case file —
    // no changes needed to the shared parser/runner.
    let rendered_path = primary.project_dir.join("distribution_rendered.btscript");
    fs::write(&rendered_path, rendered).expect("Failed to write rendered distribution.btscript");

    let (passed, failures) = run_test_file(&rendered_path, &mut primary_client);
    let total = passed + failures.len();
    eprintln!("\nE2E distribution results: {passed}/{total} tests passed");
    if !failures.is_empty() {
        eprintln!("\nFailures:");
        for failure in &failures {
            eprintln!("  - {failure}");
        }
        panic!(
            "E2E distribution tests failed: {} of {} tests failed",
            failures.len(),
            total
        );
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_parse_test_file_basic() {
        let content = r"
3 + 4
// => 7

5 * 2
// => 10
";
        let parsed = parse_test_file(content);
        assert!(parsed.load_files.is_empty());
        assert_eq!(parsed.cases.len(), 2);
        assert_eq!(parsed.cases[0].expression, "3 + 4");
        assert_eq!(parsed.cases[0].expected, "7");
        assert_eq!(parsed.cases[1].expression, "5 * 2");
        assert_eq!(parsed.cases[1].expected, "10");
        assert!(parsed.warnings.is_empty());
    }

    #[test]
    fn test_parse_test_file_with_comments() {
        let content = r"
// Test arithmetic operations
3 + 4
// => 7

// Another test
[:x | x + 1] value: 5
// => 6
";
        let parsed = parse_test_file(content);
        assert!(parsed.load_files.is_empty());
        assert_eq!(parsed.cases.len(), 2);
        assert_eq!(parsed.cases[0].expression, "3 + 4");
        assert_eq!(parsed.cases[1].expression, "[:x | x + 1] value: 5");
        assert!(parsed.warnings.is_empty());
    }

    #[test]
    fn test_parse_test_file_error_expected() {
        let content = r"
undefined_var
// => ERROR: Undefined variable
";
        let parsed = parse_test_file(content);
        assert!(parsed.load_files.is_empty());
        assert_eq!(parsed.cases.len(), 1);
        assert_eq!(parsed.cases[0].expected, "ERROR: Undefined variable");
        assert!(parsed.warnings.is_empty());
    }

    #[test]
    fn test_parse_test_file_with_load_directive() {
        let content = r"
// @load tests/repl-protocol/fixtures/counter.bt
// @load stdlib/src/stdlib.bt

// Test with loaded classes
Counter spawn
// => <pid>
";
        let parsed = parse_test_file(content);
        assert_eq!(parsed.load_files.len(), 2);
        assert_eq!(
            parsed.load_files[0],
            "tests/repl-protocol/fixtures/counter.bt"
        );
        assert_eq!(parsed.load_files[1], "stdlib/src/stdlib.bt");
        assert_eq!(parsed.cases.len(), 1);
        assert_eq!(parsed.cases[0].expression, "Counter spawn");
        assert!(parsed.warnings.is_empty());
    }

    #[test]
    fn test_parse_warns_on_missing_assertion() {
        let content = r"
// Test with proper assertion
3 + 4
// => 7

// This expression has no assertion (should warn)
count := 0

// This expression also has no assertion (should warn)
5 timesRepeat: [count := count + 1]

// This would fail if previous lines actually ran
count
// => 5
";
        let parsed = parse_test_file(content);
        assert_eq!(parsed.cases.len(), 2); // Only expressions with assertions
        assert_eq!(parsed.cases[0].expression, "3 + 4");
        assert_eq!(parsed.cases[1].expression, "count");

        // Should have warnings for the two expressions without assertions
        assert_eq!(parsed.warnings.len(), 2);
        assert!(parsed.warnings[0].contains("Line 7"));
        assert!(parsed.warnings[0].contains("count := 0"));
        assert!(parsed.warnings[0].contains("missing // => assertion"));
        assert!(parsed.warnings[1].contains("Line 10"));
        assert!(parsed.warnings[1].contains("5 timesRepeat"));
        assert!(parsed.warnings[1].contains("missing // => assertion"));
    }

    #[test]
    fn test_parse_consecutive_expressions_without_assertions() {
        // Test for bug where consecutive expressions without assertions
        // cause the second expression to be skipped entirely (double increment bug)
        let content = r"
expr1
expr2
expr3
// => result3
";
        let parsed = parse_test_file(content);

        // Should have 1 test case (expr3 with assertion)
        assert_eq!(parsed.cases.len(), 1);
        assert_eq!(parsed.cases[0].expression, "expr3");
        assert_eq!(parsed.cases[0].expected, "result3");

        // Should have 2 warnings (for expr1 and expr2)
        assert_eq!(
            parsed.warnings.len(),
            2,
            "Expected warnings for expr1 and expr2"
        );
        assert!(parsed.warnings[0].contains("Line 2"));
        assert!(parsed.warnings[0].contains("expr1"));
        assert!(parsed.warnings[1].contains("Line 3"));
        assert!(parsed.warnings[1].contains("expr2"));
    }

    #[test]
    fn test_parse_multiline_expression() {
        // Multi-line expressions: unclosed bracket causes continuation
        let content = r"
[
  :x |
  x * 2
] value: 21
// => 42
";
        let parsed = parse_test_file(content);
        assert_eq!(parsed.cases.len(), 1);
        assert_eq!(parsed.cases[0].expression, "[\n:x |\nx * 2\n] value: 21");
        assert_eq!(parsed.cases[0].expected, "42");
        assert!(parsed.warnings.is_empty());
    }

    #[test]
    fn test_parse_multiline_map() {
        // Multi-line map literal
        let content = r"
#{
  name => 'Alice',
  age => 30
} at: #name
// => Alice
";
        let parsed = parse_test_file(content);
        assert_eq!(parsed.cases.len(), 1);
        assert!(parsed.cases[0].expression.starts_with("#{"));
        assert!(parsed.cases[0].expression.contains("name => 'Alice'"));
        assert_eq!(parsed.cases[0].expected, "Alice");
    }

    #[test]
    fn test_parse_multiline_trailing_operator() {
        // Trailing binary operator causes continuation
        let content = r"
10 +
  20
// => 30
";
        let parsed = parse_test_file(content);
        assert_eq!(parsed.cases.len(), 1);
        assert_eq!(parsed.cases[0].expression, "10 +\n20");
        assert_eq!(parsed.cases[0].expected, "30");
    }

    #[test]
    fn test_parse_multiline_trailing_assign() {
        // Trailing := causes continuation
        let content = r"
x :=
  42
// => 42
";
        let parsed = parse_test_file(content);
        assert_eq!(parsed.cases.len(), 1);
        assert_eq!(parsed.cases[0].expression, "x :=\n42");
        assert_eq!(parsed.cases[0].expected, "42");
    }

    #[test]
    fn test_parse_multiline_trailing_keyword() {
        // Trailing keyword (without argument) causes continuation
        let content = r#"
#{#a => 1} at: #b put:
  2
// => {"a":1,"b":2}
"#;
        let parsed = parse_test_file(content);
        assert_eq!(parsed.cases.len(), 1);
        assert!(parsed.cases[0].expression.contains("put:\n2"));
        assert_eq!(parsed.cases[0].expected, r#"{"a":1,"b":2}"#);
    }

    #[test]
    fn test_parse_load_error_directive() {
        let content = r"
// @load-error tests/repl-protocol/fixtures/bad_class.bt => cannot assign to field
// @load-error tests/repl-protocol/fixtures/sealed.bt => Cannot subclass sealed class

3 + 4
// => 7
";
        let parsed = parse_test_file(content);
        assert!(parsed.load_files.is_empty());
        assert_eq!(parsed.load_error_cases.len(), 2);
        assert_eq!(
            parsed.load_error_cases[0].path,
            "tests/repl-protocol/fixtures/bad_class.bt"
        );
        assert_eq!(
            parsed.load_error_cases[0].expected_error,
            "cannot assign to field"
        );
        assert_eq!(
            parsed.load_error_cases[1].path,
            "tests/repl-protocol/fixtures/sealed.bt"
        );
        assert_eq!(
            parsed.load_error_cases[1].expected_error,
            "Cannot subclass sealed class"
        );
        assert_eq!(parsed.cases.len(), 1);
        assert!(parsed.warnings.is_empty());
    }

    #[test]
    fn test_parse_load_error_not_confused_with_load() {
        let content = r"
// @load tests/repl-protocol/fixtures/counter.bt
// @load-error tests/repl-protocol/fixtures/bad.bt => some error

Counter spawn
// => _
";
        let parsed = parse_test_file(content);
        assert_eq!(parsed.load_files.len(), 1);
        assert_eq!(
            parsed.load_files[0],
            "tests/repl-protocol/fixtures/counter.bt"
        );
        assert_eq!(parsed.load_error_cases.len(), 1);
        assert_eq!(
            parsed.load_error_cases[0].path,
            "tests/repl-protocol/fixtures/bad.bt"
        );
        assert!(parsed.warnings.is_empty());
    }

    #[test]
    fn test_parse_load_error_malformed_warns() {
        // Missing => separator
        let content = "// @load-error tests/repl-protocol/fixtures/bad.bt\n";
        let parsed = parse_test_file(content);
        assert!(parsed.load_error_cases.is_empty());
        assert_eq!(parsed.warnings.len(), 1);
        assert!(parsed.warnings[0].contains("Malformed @load-error"));

        // Empty directive
        let content = "// @load-error\n";
        let parsed = parse_test_file(content);
        assert!(parsed.load_error_cases.is_empty());
        assert_eq!(parsed.warnings.len(), 1);
        assert!(parsed.warnings[0].contains("Malformed @load-error"));

        // Empty path with =>
        let content = "// @load-error  => some error\n";
        let parsed = parse_test_file(content);
        assert!(parsed.load_error_cases.is_empty());
        assert_eq!(parsed.warnings.len(), 1);
        assert!(parsed.warnings[0].contains("Malformed @load-error"));

        // Empty expected error
        let content = "// @load-error path.bt =>\n";
        let parsed = parse_test_file(content);
        assert!(parsed.load_error_cases.is_empty());
        assert_eq!(parsed.warnings.len(), 1);
        assert!(parsed.warnings[0].contains("Malformed @load-error"));
    }

    #[test]
    fn test_matches_pattern_bare_wildcard() {
        assert!(matches_pattern("_", "anything"));
        assert!(matches_pattern("_", ""));
        assert!(matches_pattern("_", "#Actor<Counter,0.173.0>"));
    }

    #[test]
    fn test_matches_pattern_exact_match() {
        assert!(matches_pattern("Alice", "Alice"));
        assert!(!matches_pattern("Alice", "Bob"));
        assert!(matches_pattern("42", "42"));
        assert!(!matches_pattern("42", "43"));
    }

    #[test]
    fn test_matches_pattern_literal_underscores() {
        // Underscores between alphanumeric chars are literal, not wildcards
        assert!(matches_pattern(
            "does_not_understand",
            "does_not_understand"
        ));
        assert!(!matches_pattern(
            "does_not_understand",
            "does_XXX_understand"
        ));
        assert!(matches_pattern("runtime_error", "runtime_error"));
        assert!(!matches_pattern("runtime_error", "runtimeXerror"));
        assert!(matches_pattern("a-b_c", "a-b_c"));
        // $beamtalk_class has literal underscore (both sides alphanumeric)
        assert!(matches_pattern(
            r#"{"$beamtalk_class":"Point"}"#,
            r#"{"$beamtalk_class":"Point"}"#
        ));
    }

    #[test]
    fn test_matches_pattern_actor_pid() {
        assert!(matches_pattern(
            "#Actor<Counter,_>",
            "#Actor<Counter,0.173.0>"
        ));
        assert!(matches_pattern(
            "#Actor<Counter,_>",
            "#Actor<Counter,0.999.0>"
        ));
        assert!(!matches_pattern(
            "#Actor<Counter,_>",
            "#Actor<ChatRoom,0.173.0>"
        ));
    }

    #[test]
    fn test_matches_pattern_collection() {
        assert!(matches_pattern(
            r"{\: Set, elements: _}",
            r"{\: Set, elements: [<0.173.0>, <0.174.0>]}"
        ));
        assert!(!matches_pattern(
            r"{\: Set, elements: _}",
            r"{\: List, elements: [1, 2]}"
        ));
    }

    #[test]
    fn test_matches_pattern_multiple_wildcards() {
        assert!(matches_pattern("#Actor<_,_>", "#Actor<Counter,0.173.0>"));
        assert!(!matches_pattern("#Actor<_,_>", "something else"));
    }

    #[test]
    fn test_matches_pattern_leading_wildcard() {
        assert!(matches_pattern("_>", "#Actor<Counter,0.173.0>"));
        assert!(!matches_pattern("_>", "no closing bracket"));
    }

    #[test]
    fn test_matches_pattern_no_false_positives() {
        // Pattern without underscore is exact match
        assert!(!matches_pattern("hello", "hello world"));
        assert!(!matches_pattern("hello world", "hello"));
    }
}

// ---------------------------------------------------------------------------
// Joined sessions (BT-5768, ADR 0081 amendment)
// ---------------------------------------------------------------------------

impl ReplClient {
    /// The `connections` count the `sessions` op reports for `session`.
    fn session_connections(&mut self, session: &str) -> Option<u64> {
        let response = self.send_op(&RequestBuilder::sessions()).ok()?;
        response
            .sessions?
            .into_iter()
            .find(|s| s.id == session)
            .and_then(|s| s.connections)
    }

    /// Block until the next `push` frame on `channel`/`event` arrives, and return
    /// its `data`. Other pushes (Transcript, actors, …) are skipped.
    fn next_push(&mut self, channel: &str, event: &str) -> Result<serde_json::Value, String> {
        loop {
            match self.ws.read() {
                Ok(tungstenite::Message::Text(text)) => {
                    let parsed: serde_json::Value =
                        serde_json::from_str(&text).map_err(|e| e.to_string())?;
                    if parsed["type"] == "push"
                        && parsed["channel"] == channel
                        && parsed["event"] == event
                    {
                        return Ok(parsed["data"].clone());
                    }
                }
                Ok(tungstenite::Message::Close(_)) => return Err("connection closed".into()),
                Ok(_) => {}
                Err(e) => return Err(format!("read error: {e}")),
            }
        }
    }
}

/// A second shell joins the first one's session: bindings are shared, evals are
/// serialised in arrival order and each shell gets only its own result, the
/// session is reference-counted by connection (no owner), a peer leaving is
/// announced, and an unknown, ended or malformed id is refused. Without a join
/// each shell keeps its own session.
#[test]
#[ignore = "slow test - run with `just test-repl-protocol`"]
#[serial(e2e)]
fn e2e_session_join() {
    let manager = ProcessManager::start();
    let port = manager.port;

    let mut a = ReplClient::connect(port).expect("connect A");
    let session = a.session_id.clone();
    assert!(!session.is_empty(), "A has a session id");

    // Default: a second plain connection gets its own session and its own locals.
    let mut plain = ReplClient::connect(port).expect("connect plain");
    assert_ne!(plain.session_id, session, "no join: a session of its own");
    a.eval("x := 41").expect("A binds x");
    assert!(
        plain.eval("x").is_err(),
        "a plain shell must not see another session's local"
    );
    assert_eq!(a.session_connections(&session), Some(1));
    drop(plain);

    // Join: same session, shared bindings.
    let mut b = ReplClient::connect_joined(port, &session).expect("B joins A's session");
    assert_eq!(b.session_id, session, "B is in A's session");
    assert_eq!(b.eval("x + 1").expect("B reads x"), "42");
    b.eval("y := 7").expect("B binds y");
    assert_eq!(a.eval("y").expect("A reads B's y"), "7");
    assert_eq!(a.session_connections(&session), Some(2));
    assert_eq!(b.session_connections(&session), Some(2));
    assert_eq!(
        b.eval("(Session current info) at: #connections")
            .expect("Session info"),
        "2"
    );

    // Eval queue: B's eval arrives while A's is running. It is queued (not
    // refused with eval_busy), runs after A's, and each shell gets its own value.
    let slow = std::thread::spawn(move || {
        let r = a
            .eval("Timer sleep: 600. x := 100. #fromA")
            .expect("A's slow eval");
        (a, r)
    });
    std::thread::sleep(Duration::from_millis(200));
    let from_b = b.eval("x").expect("B's queued eval must not be refused");
    let (a, from_a) = slow.join().expect("A's thread");
    assert_eq!(from_a, "#fromA", "A got its own result");
    assert_eq!(from_b, "100", "B ran after A's eval, in arrival order");

    // A peer leaving is announced; the session lives on without the first shell.
    drop(a);
    let left = b.next_push("session", "peer-left").expect("peer-left push");
    assert_eq!(left["connections"], 1);
    assert_eq!(b.eval("x").expect("session survives A leaving"), "100");

    // Joined session is reference-counted: B was the last one, so it ends.
    // A third shell can still join while B is connected, then B leaves first.
    let mut c = ReplClient::connect_joined(port, &session).expect("C joins");
    drop(b);
    let left = c
        .next_push("session", "peer-left")
        .expect("peer-left for C");
    assert_eq!(left["connections"], 1);
    assert_eq!(c.eval("y").expect("C still sees y"), "7");
    drop(c);

    // The last shell disconnecting ended the session: its id is now dead.
    let mut probe = ReplClient::connect(port).expect("connect probe");
    let mut err = String::new();
    for _ in 0..50 {
        match ReplClient::connect_joined(port, &session) {
            Ok(_) => std::thread::sleep(Duration::from_millis(100)),
            Err(e) => {
                err = e.to_string();
                break;
            }
        }
    }
    assert!(err.contains("Session not found"), "ended id: {err}");
    assert!(err.contains(&session), "names the id: {err}");
    assert!(err.contains("workspace status"), "suggests status: {err}");
    assert_eq!(probe.session_connections(&session), None);

    // Unknown and malformed ids are structured refusals, not a fresh session.
    let err = ReplClient::connect_joined(port, "session_0_deadbeef")
        .err()
        .expect("unknown id refused")
        .to_string();
    assert!(err.contains("Session not found"), "{err}");
    assert!(err.contains("session_0_deadbeef"), "{err}");
    let err = ReplClient::connect_joined(port, "bad id!")
        .err()
        .expect("malformed id refused")
        .to_string();
    assert!(err.contains("Invalid session id"), "{err}");
    assert!(err.contains("workspace status"), "{err}");
}

/// BT-6924: saving a method on a class that `uses:` a protocol of another file knows
/// that protocol however the save arrives, as `beamtalk build` does: one of the
/// project, of a dependency and of the stdlib. The node loads the built project from
/// its beams, so nothing compiled the protocols' files in this session.
#[test]
#[ignore = "slow test - run with `just test-repl-protocol`"]
#[serial(e2e)]
fn e2e_method_save_knows_the_protocols_of_other_files() {
    let tmp_dir = tempfile::tempdir().expect("Failed to create temp directory");
    let app = tmp_dir.path().join("app");
    write_package(
        &tmp_dir.path().join("lib"),
        "e2e_proto_lib",
        "",
        &[(
            "src/lib_greets.bt",
            "Protocol define: LibGreets\n  who -> String\n\n  \
             libGreeting -> String => \"lib →\"\n"
                .to_string(),
        )],
    );
    let user = |class: &str, protocol: &str, own: &str| {
        format!(
            "Value subclass: {class}\n  uses: {protocol}\n  field: n :: Integer = 1\n\n  {own}\n"
        )
    };
    write_package(
        &app,
        "e2e_proto_app",
        "e2e_proto_lib = { path = \"../lib\" }\n",
        &[
            (
                "src/app_greets.bt",
                "Protocol define: AppGreets\n  who -> String\n\n  \
                 appGreeting -> String => \"app\"\n"
                    .to_string(),
            ),
            (
                "src/uses_app.bt",
                user("UsesApp", "AppGreets", "who -> String => \"a\""),
            ),
            (
                "src/uses_lib.bt",
                user("UsesLib", "LibGreets", "who -> String => \"l\""),
            ),
            (
                "src/uses_qualified.bt",
                user(
                    "UsesQualified",
                    "e2e_proto_lib@LibGreets",
                    "who -> String => \"q\"",
                ),
            ),
            (
                "src/uses_stdlib.bt",
                user(
                    "UsesStdlib",
                    "Comparable",
                    "< other :: UsesStdlib -> Boolean => self.n < other n",
                ),
            ),
        ],
    );
    build_project(&app);

    let manager = ProcessManager::start_library_project(&app, "e2e_proto_app", &[]);
    let mut client = ReplClient::connect(manager.port).expect("Could not connect to REPL");
    for (class, provided, answer) in [
        ("UsesApp", "appGreeting", "\"app\""),
        ("UsesLib", "libGreeting", "\"lib →\""),
        ("UsesQualified", "libGreeting", "\"lib →\""),
        ("UsesStdlib", ">= UsesStdlib new", "true"),
    ] {
        let check = |client: &mut ReplClient, saved: &str, added: &str| {
            for (send, expected) in [("added", added), (provided, answer)] {
                assert_eq!(
                    client.eval(&format!("{class} new {send}")).as_deref(),
                    Ok(expected),
                    "{class} {send} after {saved}"
                );
            }
        };
        client
            .eval(&format!("{class} >> added => 1"))
            .unwrap_or_else(|error| panic!("{class} >>: {error}"));
        check(&mut client, ">>", "1");
        client
            .eval(&format!("{class} compile: #added source: \"added => 2\""))
            .unwrap_or_else(|error| panic!("{class} compile:source: {error}"));
        check(&mut client, "compile:source:", "2");
        client
            .send_op(&RequestBuilder::save_method(class, "added", "added => 3"))
            .unwrap_or_else(|error| panic!("{class} save-method: {error}"));
        check(&mut client, "save-method", "3");
    }

    // An unsaved edit of a dependency's protocol outlives a sync: a save after it
    // compiles with the edit.
    client
        .eval("LibGreets >> libGreeting -> String => \"edited\"")
        .expect("edit a protocol of the dependency");
    let sync = client
        .send_op(&RequestBuilder::load_project(&app.to_string_lossy(), false))
        .expect("sync");
    assert!(!sync.is_error(), "{sync:?}");
    client
        .eval("UsesLib >> added => 4")
        .expect("save after the sync");
    for class in ["UsesLib", "UsesQualified"] {
        assert_eq!(
            client.eval(&format!("{class} new libGreeting")).as_deref(),
            Ok("\"edited\""),
            "{class}"
        );
    }

    // A class typed at the prompt knows them too, and one that does not exist is
    // still an error.
    client
        .eval("Value subclass: Typed\n  uses: LibGreets\n\n  who -> String => \"t\"")
        .expect("inline class");
    assert_eq!(
        client.eval("Typed new libGreeting").as_deref(),
        Ok("\"edited\"")
    );
    let error = client
        .eval("Value subclass: Lost\n  uses: NoSuchProtocol\n\n  who -> String => \"t\"")
        .expect_err("a protocol that does not exist");
    assert!(
        error.contains("unknown protocol") && error.contains("NoSuchProtocol"),
        "{error}"
    );
}

/// BT-6924: a method save keeps the class's other text, whatever its characters, and
/// however the class came in: loaded from its beam at startup, from a file or typed at
/// the prompt. A method saved again from the source the workspace shows, as an editor
/// does, then reaches the file as it was.
#[test]
#[ignore = "slow test - run with `just test-repl-protocol`"]
#[serial(e2e)]
fn e2e_method_save_keeps_the_other_text_of_the_class() {
    let tmp_dir = tempfile::tempdir().expect("Failed to create temp directory");
    let app = tmp_dir.path().join("app");
    let class = |name: &str| {
        format!(
            "/// Ünit — class\nValue subclass: {name}\n  /// ünit\n  who -> String => \"é→\"\n\n  gone => 1\n"
        )
    };
    write_package(
        &app,
        "e2e_text_app",
        "",
        &[
            ("src/text_built.bt", class("TextBuilt")),
            (
                "src/text_greets.bt",
                "Protocol define: TextGreets\n  /// ünit\n  hello -> String => \"é→\"\n\n  \
                 other -> Integer => 1\n"
                    .to_string(),
            ),
            (
                "src/text_user.bt",
                "Value subclass: TextUser\n  uses: TextGreets\n".to_string(),
            ),
        ],
    );
    build_project(&app);
    let manager = ProcessManager::start_library_project(&app, "e2e_text_app", &[]);
    let mut client = ReplClient::connect(manager.port).expect("Could not connect to REPL");
    let eval = |client: &mut ReplClient, send: &str| {
        client
            .eval(send)
            .unwrap_or_else(|error| panic!("{send}: {error}"))
    };

    let loaded = app.join("src/text_loaded.bt");
    fs::write(&loaded, class("TextLoaded")).expect("write class");
    eval(
        &mut client,
        &format!(
            "Workspace load: \"{}\"",
            loaded.to_string_lossy().replace('\\', "/")
        ),
    );
    eval(&mut client, &class("TextTyped"));

    for name in ["TextBuilt", "TextLoaded", "TextTyped"] {
        let texts = |client: &mut ReplClient| {
            [
                format!("{name} new who"),
                format!("{name} doc"),
                format!("({name} >> #who) doc"),
                format!("({name} >> #who) source"),
            ]
            .map(|send| eval(client, &send))
        };
        let before = texts(&mut client);
        for (text, expected) in before.iter().zip(["é→", "Ünit — class", "ünit", "é→"]) {
            assert!(text.contains(expected), "{name}: {text}");
        }

        eval(&mut client, &format!("{name} >> added => 1"));
        assert_eq!(texts(&mut client), before, "{name} after `>>`");
        client
            .send_op(&RequestBuilder::save_method(name, "added", "added => 2"))
            .unwrap_or_else(|error| panic!("{name} save-method: {error}"));
        assert_eq!(eval(&mut client, &format!("{name} new added")), "2");
        assert_eq!(texts(&mut client), before, "{name} after save-method");
        eval(
            &mut client,
            &format!("{name} compile: #who source: ({name} >> #who) source"),
        );
        eval(&mut client, &format!("{name} removeSelector: #gone"));
        assert_eq!(texts(&mut client), before, "{name} after its source again");
    }

    // The same for a protocol that was loaded from its beam.
    eval(&mut client, "TextGreets >> other -> Integer => 2");
    assert_eq!(eval(&mut client, "TextUser new other"), "2");
    assert_eq!(eval(&mut client, "TextUser new hello"), "\"é→\"");

    eval(&mut client, "Workspace flush");
    for file in ["text_built.bt", "text_loaded.bt", "text_greets.bt"] {
        let text = fs::read_to_string(app.join("src").join(file)).expect("read source");
        assert!(
            text.contains("\"é→\"") && text.contains("/// ünit"),
            "{file}: {text}"
        );
    }
}
