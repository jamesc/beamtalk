// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Shared helpers for CLI subprocess tests.
//!
//! These tests use `assert_cmd` to invoke the built `beamtalk` binary
//! against synthesized fixture projects in temporary directories.
//! Every helper is hermetic: nothing is written outside the `TempDir`
//! it returns, so tests are safe to run in parallel.

pub mod registry;
#[cfg(unix)]
#[allow(dead_code)] // some test binaries don't call every helper
pub mod terminal;

use assert_cmd::Command;
use beamtalk_workspace::pid_liveness::is_process_alive;
use std::cell::OnceCell;
use std::path::{Path, PathBuf};
use std::sync::Once;
use std::sync::OnceLock;
use tempfile::TempDir;

/// Resolve the workspace root (repo root) from `CARGO_MANIFEST_DIR`.
#[allow(dead_code)]
pub fn project_root() -> PathBuf {
    beamtalk_workspace::cargo_workspace_root!()
}

/// A `file://` URL for a local path, safe to embed in a TOML basic string.
///
/// Uses forward slashes, and on Windows prepends `/` so `C:\Users\x` becomes
/// `file:///C:/Users/x`. A raw `display()` would put `\U...` into the
/// manifest, which TOML reads as a unicode escape (BT-5118).
#[allow(dead_code)]
pub fn file_url(path: &Path) -> String {
    let mut s = path.display().to_string().replace('\\', "/");
    if !s.starts_with('/') {
        s.insert(0, '/');
    }
    format!("file://{s}")
}

/// Run `git <args>` in `dir` with a fixed test identity, assert it succeeded,
/// and return its trimmed stdout. The one git helper for subprocess tests
/// that build local dependency repositories.
#[allow(dead_code)] // some test binaries don't call every helper
pub fn git(dir: &Path, args: &[&str]) -> String {
    let output = std::process::Command::new("git")
        .args(["-c", "user.email=test@example.com", "-c", "user.name=test"])
        .args(args)
        .current_dir(dir)
        .output()
        .expect("run git");
    assert!(
        output.status.success(),
        "git {args:?} failed: {}",
        String::from_utf8_lossy(&output.stderr)
    );
    String::from_utf8_lossy(&output.stdout).trim().to_string()
}

/// Path to the `beamtalk` binary, for tests that spawn it via
/// `std::process::Command` rather than `assert_cmd`.
///
/// Delegates to `beamtalk_workspace::resolve_sibling_binary` rather than a
/// hardcoded `target/debug` path — see its doc comment for why that
/// silently breaks (finds a stale, uninstrumented binary) under `cargo
/// llvm-cov`, which these tests run under to measure their own coverage.
#[allow(dead_code)]
pub fn beamtalk_binary() -> PathBuf {
    beamtalk_workspace::resolve_sibling_binary("beamtalk")
        .expect("beamtalk binary not found; run `cargo build` first")
}

/// Path to the `beamtalk` binary built by `cargo`.
///
/// `assert_cmd::Command::cargo_bin` works because `beamtalk-cli` declares
/// `beamtalk` as a `[[bin]]` and the test binary lives in the same crate.
#[allow(dead_code)] // some test binaries don't call every helper
pub fn beamtalk() -> Command {
    let mut cmd = Command::cargo_bin("beamtalk").expect("beamtalk binary built by cargo");
    cmd.envs(test_env()).env_remove("RUST_LOG");
    cmd
}

/// The `beamtalk` a release-bundle test runs, and whether it is a bundle's:
/// the extracted release bundle's when `BEAMTALK_BUNDLE_BIN` is set (the
/// `windows` job of nightly.yml), else the dev build. A bundle gets none of
/// [`test_env`]'s dev-tree pins: it must find its own compiler port, runtime
/// and `beamtalk-exec`.
#[allow(dead_code)] // some test binaries don't call every helper
pub fn beamtalk_under_test() -> (PathBuf, bool) {
    match std::env::var_os("BEAMTALK_BUNDLE_BIN") {
        Some(bin) => (bin.into(), true),
        None => (beamtalk_binary(), false),
    }
}

/// [`beamtalk`] as a plain `std::process::Command`, for a test that must own
/// how the child's pipes are read (see [`output_within`]).
#[allow(dead_code)] // some test binaries don't call every helper
pub fn beamtalk_std() -> std::process::Command {
    let mut cmd = std::process::Command::new(beamtalk_binary());
    cmd.envs(test_env()).env_remove("RUST_LOG");
    cmd
}

/// The environment every `beamtalk` subprocess test runs with (`RUST_LOG`
/// is removed as well: some tests assert on stderr content).
#[allow(dead_code)] // some test binaries don't call every helper
pub fn test_env() -> Vec<(&'static str, std::ffi::OsString)> {
    vec![
        // Pin the compiler port binary so the runtime can find it (tests run against
        // fixture projects in temp dirs that have no Cargo.toml or target/ directory).
        // The runtime would normally search for it relative to the project root, but
        // falls back to this explicit path if set.
        (
            "BEAMTALK_COMPILER_PORT_BIN",
            beamtalk_workspace::resolve_sibling_binary("beamtalk-compiler-port")
                .expect("beamtalk-compiler-port binary not found; run `cargo build` first")
                .into(),
        ),
        // Pin the runtime/sysroot to this workspace so tests do not depend on a
        // system-installed beamtalk. `repl_startup::find_runtime_dir_with_layout`
        // honours `BEAMTALK_RUNTIME_DIR` first, which keeps `doctor`/`build`/`test`
        // pointing at the in-repo `runtime/` directory.
        ("BEAMTALK_RUNTIME_DIR", runtime_dir().into()),
        // Pin the shared, OTP-version-keyed FFI type-spec cache
        // (`beamtalk_core::ffi_type_specs::shared_otp_cache_dir`) to a
        // fresh directory per invocation instead of letting it default to
        // the developer/CI machine's persistent cache dir
        // (`dirs::cache_dir()`, e.g. `%LOCALAPPDATA%\beamtalk\otp-specs\`
        // on Windows). That default is *shared across every checkout and
        // test run on the machine* and outlives `_build/` wipes by design —
        // exactly the opposite of what a hermetic subprocess
        // test needs. A single prior extraction failure (e.g. a build
        // worker killed mid-batch) permanently poisons it with negative
        // (`specs_line: ""`) cache entries for every module that failed to
        // report a result, which are then replayed as fresh forever (same
        // `.beam` mtime, same mapping stamp) — silently disabling FFI
        // arg-type checking for any later test run on that machine,
        // including in `beamtalk lint`/`build`'s "not stale" `@expect`
        // matching. Long-lived developer machines accumulate this state;
        // ephemeral CI runners mostly don't, which is why this surfaced as
        // a "deterministic on this Windows box" failure rather than a CI
        // one. Every `beamtalk()` call made from a given test
        // *thread* shares that thread's isolated directory (see
        // `thread_cache_dir`) rather than littering a fresh one per call.
        // libtest runs each `#[test]` on its own worker thread and never
        // runs two tests concurrently on the same thread, so calls sharing
        // a directory are always sequential — this can't reintroduce the
        // cross-test races/poisoning a fully process-wide shared directory
        // would (verified: that was tried and did reproduce spurious
        // failures under `--test-threads` > 1). The directory is a
        // `TempDir` guard, so it's deleted automatically when its owning
        // thread exits (libtest joins every worker thread before the test
        // binary exits), and a startup sweep mops up any directory a prior
        // *process* left behind (e.g. Ctrl-C/timeout kill skipped the
        // thread-local `Drop`).
        ("BEAMTALK_CACHE_DIR", thread_cache_dir().into()),
        // Keep any git-backed registry clone in the same per-thread
        // directory rather than the real `~/.beamtalk/registry/`, where each
        // throwaway `file://` test registry would leave a directory behind
        // (BT-3900). The unit-test counterpart is
        // `registry::test_support::IsolatedRegistryCache`.
        (
            "BEAMTALK_REGISTRY_CACHE_DIR",
            thread_cache_dir().join("registry").into(),
        ),
        // Disable colored output so assertions on text content are stable.
        ("NO_COLOR", "1".into()),
    ]
}

/// Prefix shared by every `BEAMTALK_CACHE_DIR` this helper ever creates, so
/// [`sweep_stale_cache_dirs`] can recognise its own litter under the OS
/// temp dir (and the encoded PID within it) without touching unrelated
/// entries.
const CACHE_DIR_PREFIX: &str = "beamtalk-cli-test-cache-";

thread_local! {
    /// This test thread's `BEAMTALK_CACHE_DIR`, created lazily on
    /// first use and reused by every `beamtalk()` call made from this
    /// thread instead of littering a fresh directory per call.
    /// Dropping the `TempDir` deletes it — which happens when this worker
    /// thread exits, i.e. after libtest has run every test scheduled on it
    /// and joins the thread, well after any subprocess using the directory
    /// has finished.
    static CACHE_DIR: OnceCell<TempDir> = const { OnceCell::new() };
}

/// Returns this test thread's `BEAMTALK_CACHE_DIR` isolation directory
/// creating it on first call from this thread.
///
/// Threads (not the whole process) are the sharing unit because libtest
/// runs each `#[test]` on its own worker thread and never runs two tests
/// concurrently on the same thread — so every `beamtalk()` call sharing a
/// directory is guaranteed sequential, which is what keeps this from
/// reintroducing the cross-test cache-poisoning race guarded against above. A
/// process-wide shared directory does not have that guarantee (many test
/// threads run truly concurrently) and was confirmed to reproduce spurious
/// `beamtalk lint`/`build` FFI-check failures under parallel test
/// execution.
fn thread_cache_dir() -> PathBuf {
    sweep_stale_cache_dirs_once();
    CACHE_DIR.with(|cell| {
        cell.get_or_init(|| {
            tempfile::Builder::new()
                .prefix(&format!("{CACHE_DIR_PREFIX}{}-", std::process::id()))
                .tempdir()
                .expect("create BEAMTALK_CACHE_DIR tempdir")
        })
        .path()
        .to_path_buf()
    })
}

/// Best-effort removal, once per test *process*, of `BEAMTALK_CACHE_DIR`
/// directories left behind by earlier processes that never got to run their
/// [`CACHE_DIR`] thread-local destructors — e.g. a `cargo test` run killed
/// by Ctrl-C or a CI timeout mid-suite. Normal completion doesn't need this:
/// every directory is already cleaned up by `TempDir::drop` as its owning
/// thread exits.
fn sweep_stale_cache_dirs_once() {
    static SWEPT: Once = Once::new();
    SWEPT.call_once(|| {
        let Ok(entries) = std::fs::read_dir(std::env::temp_dir()) else {
            return;
        };
        for entry in entries.flatten() {
            let name = entry.file_name();
            let Some(name) = name.to_str() else { continue };
            let Some(rest) = name.strip_prefix(CACHE_DIR_PREFIX) else {
                continue;
            };
            // rest is "{pid}-{random}"; only the pid field matters here.
            let Some(pid_str) = rest.split('-').next() else {
                continue;
            };
            let Ok(pid) = pid_str.parse::<u32>() else {
                continue;
            };
            if pid == std::process::id() || is_process_alive(pid) {
                continue;
            }
            // Best-effort: the owning process may have raced back to life
            // with a reused PID between the check above and this removal.
            let _ = std::fs::remove_dir_all(entry.path());
        }
    });
}

/// Locate the workspace `runtime/` directory.
fn runtime_dir() -> &'static Path {
    static DIR: OnceLock<PathBuf> = OnceLock::new();
    DIR.get_or_init(|| beamtalk_workspace::cargo_workspace_root!().join("runtime"))
}

/// Fail fast when the `just build` artifacts that run-mode tests need are
/// missing (BT-4331).
///
/// `beamtalk run` resolves stdlib classes (e.g. `Console` for `printLine:`)
/// against the compiled beams in `runtime/apps/beamtalk_stdlib/ebin/`, which
/// only `just build` (`build-stdlib`) produces. Running this crate's tier
/// standalone (`just test-rust-crate beamtalk-cli`) without a preceding
/// `just build` otherwise fails later with confusing
/// `Class 'unknown' not found` subprocess errors; this names the missing
/// prerequisite instead. Private: run-mode tests get it from
/// [`beamtalk_run`], so a new run-mode test cannot forget it (BT-4379); a test
/// that boots a workspace another way calls it itself.
#[allow(dead_code)] // some test binaries don't call every helper
pub fn require_built_stdlib() {
    let sentinel = runtime_dir().join("apps/beamtalk_stdlib/ebin/bt@stdlib@console.beam");
    assert!(
        sentinel.is_file(),
        "stdlib beams missing ({} not found); run `just build` first, then re-run this test tier (BT-4331)",
        sentinel.display()
    );
}

/// Copy the checked-in fixture project at `relative` (from the workspace
/// root) into a fresh temp directory, so a test can build and edit it
/// without touching the source tree.
#[allow(dead_code)] // some test binaries don't call every helper
pub fn copied_fixture_project(relative: &str) -> TempDir {
    let dir = tempfile::tempdir().expect("create tempdir");
    beamtalk_workspace::copy_tree(&project_root().join(relative), dir.path())
        .expect("copy fixture project");
    dir
}

/// `beamtalk run`, ready for its operands: [`beamtalk`] with `run` as the
/// first argument, after asserting the stdlib beams `run` resolves classes
/// against exist ([`require_built_stdlib`], BT-4331). Every run-mode test
/// builds its command here, so the fail-fast guard is not opt-in (BT-4379).
///
/// # Panics
///
/// Panics if `just build` has not produced the stdlib beams.
#[allow(dead_code)] // some test binaries don't call every helper
pub fn beamtalk_run() -> Command {
    require_built_stdlib();
    let mut cmd = beamtalk();
    cmd.arg("run");
    cmd
}

/// [`beamtalk_run`] as a plain `std::process::Command` (see [`beamtalk_std`]).
///
/// # Panics
///
/// Panics if `just build` has not produced the stdlib beams.
#[allow(dead_code)] // some test binaries don't call every helper
pub fn beamtalk_run_std() -> std::process::Command {
    require_built_stdlib();
    let mut cmd = beamtalk_std();
    cmd.arg("run");
    cmd
}

/// Write `files` (path, content) under `dir`.
#[allow(dead_code)] // some test binaries don't call every helper
pub fn write_files(dir: &Path, files: &[(&str, &str)]) {
    for (path, content) in files {
        let path = dir.join(path);
        std::fs::create_dir_all(path.parent().expect("parent")).expect("mkdir");
        std::fs::write(path, content).expect("write file");
    }
}

/// A `beamtalk.toml` for package `name`, followed by `rest`.
#[allow(dead_code)] // some test binaries don't call every helper
pub fn manifest(name: &str, rest: &str) -> String {
    format!("[package]\nname = \"{name}\"\nversion = \"0.1.0\"\n\n{rest}")
}

/// Write into `root` a project `outer` (class `Aa`, test `AaTest`) that keeps
/// another project in `.factory/other` (class `Bb`, test `BbTest`), with its
/// own `beamtalk.toml` and no `.git` (BT-7268). `with_gitignore` adds a `.git/`
/// and a `.gitignore` holding `.factory/` to `outer`.
#[allow(dead_code)]
pub fn write_outer_with_nested_project(root: &Path, with_gitignore: bool) {
    let class = |name: &str| {
        format!(
            "// Copyright 2026 James Casey\n\
             // SPDX-License-Identifier: Apache-2.0\n\
             \n\
             /// The class {name}.\n\
             Value subclass: {name}\n\
             \n\
             \x20\x20name => \"{name}\"\n"
        )
    };
    let test = |name: &str| {
        format!(
            "// Copyright 2026 James Casey\n\
             // SPDX-License-Identifier: Apache-2.0\n\
             \n\
             TestCase subclass: {name}Test\n\
             \n\
             \x20\x20testName => self assert: {name} new name equals: \"{name}\"\n"
        )
    };
    write_files(
        root,
        &[
            ("beamtalk.toml", &manifest("outer", "")),
            ("src/Aa.bt", &class("Aa")),
            ("test/AaTest.bt", &test("Aa")),
            (".factory/other/beamtalk.toml", &manifest("other", "")),
            (".factory/other/src/Bb.bt", &class("Bb")),
            (".factory/other/test/BbTest.bt", &test("Bb")),
        ],
    );
    if with_gitignore {
        std::fs::create_dir_all(root.join(".git")).expect("mkdir .git");
        std::fs::write(root.join(".gitignore"), ".factory/\n").expect("write .gitignore");
    }
}

/// Create a fresh temp directory holding a minimal Beamtalk library project.
///
/// The project has:
/// * `beamtalk.toml` — package manifest
/// * `src/Greeter.bt` — a trivial Value class
/// * `test/GreeterTest.bt` — one passing `BUnit` test
///
/// All paths are derived from the returned `TempDir`; nothing is written
/// elsewhere, so tests are hermetic and parallel-safe.
#[allow(dead_code)] // some test binaries don't call every helper
pub fn fixture_project() -> TempDir {
    let dir = tempfile::tempdir().expect("create tempdir");
    write_fixture_project(dir.path());
    dir
}

/// Add a `LogMain` class whose entries write to `Logger` and to stdout
/// (BT-6934), and a `Vault` actor that crashes while it holds a secret.
#[allow(dead_code)]
pub fn add_log_main_class(root: &Path) {
    std::fs::write(
        root.join("src/LogMain.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         Object subclass: LogMain\n\
         \n\
         \x20\x20class go -> Nil =>\n\
         \x20\x20\x20\x20Logger warning: \"a wärning\"\n\
         \x20\x20\x20\x20Logger error: \"an error\"\n\
         \x20\x20\x20\x20Logger info: \"an info\"\n\
         \x20\x20\x20\x20Console printLine: \"done\"\n\
         \n\
         \x20\x20class goAtInfo -> Nil =>\n\
         \x20\x20\x20\x20Logger logLevel: #info\n\
         \x20\x20\x20\x20self go\n\
         \n\
         \x20\x20class goTraced -> Nil =>\n\
         \x20\x20\x20\x20Logger debug: \"before\"\n\
         \x20\x20\x20\x20Logger enableDebug: LogMain\n\
         \x20\x20\x20\x20Logger debug: \"a trace\"\n\
         \x20\x20\x20\x20Logger disableDebug: LogMain\n\
         \x20\x20\x20\x20Logger debug: \"after\"\n\
         \x20\x20\x20\x20Transcript showCr: \"done\"\n\
         \n\
         \x20\x20class goAfterALine -> Nil =>\n\
         \x20\x20\x20\x20Console readLine\n\
         \x20\x20\x20\x201 to: 20 do: [:_i | self go]\n\
         \x20\x20\x20\x20Program exit: 3\n\
         \n\
         \x20\x20class crash -> Nil =>\n\
         \x20\x20\x20\x20v := Vault spawn\n\
         \x20\x20\x20\x20v boom!\n\
         \x20\x20\x20\x20v unlock: \"hunter2 in a message\"!\n\
         \x20\x20\x20\x20Console readLine\n\
         \x20\x20\x20\x20nil\n",
    )
    .expect("write src/LogMain.bt");
    std::fs::write(
        root.join("src/Vault.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         Actor subclass: Vault\n\
         \n\
         \x20\x20state: pin = \"hunter2\"\n\
         \n\
         \x20\x20class secretState -> List(Symbol) => #(#pin)\n\
         \n\
         \x20\x20class secretSelectors -> List(Symbol) => #(#unlock:)\n\
         \n\
         \x20\x20unlock: key :: String => key\n\
         \n\
         \x20\x20boom => self error: \"vault broke\"\n",
    )
    .expect("write src/Vault.bt");
}

/// Assert what one `LogMain go` shows: its warning and error on stderr, no
/// info there, no warning of the runtime's own, and only `done` on stdout.
#[allow(dead_code)]
pub fn assert_log_main_output(output: &std::process::Output) {
    let stdout = String::from_utf8_lossy(&output.stdout);
    let stderr = String::from_utf8_lossy(&output.stderr);
    let shown = format!("stdout:\n{stdout}\nstderr:\n{stderr}");
    assert!(output.status.success(), "{shown}");
    assert_eq!(stdout.trim_end(), "done", "{shown}");
    let logged: Vec<&str> = stderr
        .lines()
        .filter_map(|line| line.split_once(' '))
        .filter(|(time, _)| time.starts_with("20") && time.contains('T'))
        .map(|(_, event)| event)
        .collect();
    assert_eq!(
        logged,
        ["[warning] a wärning", "[error] an error"],
        "{shown}"
    );
}

/// Assert what one `LogMain goTraced` shows (BT-6954): on stderr the one debug
/// event sent while `LogMain` was a debug target, and only the `Transcript`'s
/// `done` on stdout.
#[allow(dead_code)]
pub fn assert_log_main_traced(output: &std::process::Output) {
    let stdout = String::from_utf8_lossy(&output.stdout);
    let stderr = String::from_utf8_lossy(&output.stderr);
    let shown = format!("stdout:\n{stdout}\nstderr:\n{stderr}");
    assert!(output.status.success(), "{shown}");
    assert_eq!(stdout.trim_end(), "done", "{shown}");
    assert!(stderr.contains("[debug] a trace"), "{shown}");
    assert_eq!(stderr.matches("[debug]").count(), 1, "{shown}");
}

/// Add a `ManyLines` class whose `go` prints 3,000 `Transcript` lines at once
/// and then ends the program with status 3 (BT-7140).
#[allow(dead_code)]
pub fn add_many_lines_class(root: &Path) {
    std::fs::write(
        root.join("src/ManyLines.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         Object subclass: ManyLines\n\
         \n\
         \x20\x20class go -> Nil =>\n\
         \x20\x20\x20\x201 to: 3000 do: [:i | Transcript showCr: \"line {i}\"]\n\
         \x20\x20\x20\x20Console printLine: \"done\"\n\
         \x20\x20\x20\x20Program exit: 3\n",
    )
    .expect("write src/ManyLines.bt");
}

/// Assert that every line of one `ManyLines go` arrived, in order.
#[allow(dead_code)]
pub fn assert_many_lines(output: &std::process::Output) {
    let stdout = String::from_utf8_lossy(&output.stdout);
    let stderr = String::from_utf8_lossy(&output.stderr);
    let expected: Vec<String> = (1..=3000)
        .map(|n| format!("line {n}"))
        .chain(["done".to_string()])
        .collect();
    let printed: Vec<&str> = stdout.lines().collect();
    assert!(
        printed == expected,
        "{} of {} lines, or out of order\nstderr:\n{stderr}",
        printed.len(),
        expected.len()
    );
    assert_eq!(output.status.code(), Some(3), "stderr:\n{stderr}");
}

/// Add an actor and a test that sends it three messages, for `beamtalk test
/// --profile` (BT-6061): the profile has a `Pinger>>ping` row with 3 calls.
#[allow(dead_code)]
pub fn add_actor_test(root: &Path) {
    std::fs::write(
        root.join("src/Pinger.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         /// Answers pings, for the profile tests.\n\
         Actor subclass: Pinger\n\
         \n\
         \x20\x20ping => 1\n",
    )
    .expect("write src/Pinger.bt");
    std::fs::write(
        root.join("test/PingerTest.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         TestCase subclass: PingerTest\n\
         \n\
         \x20\x20testPing =>\n\
         \x20\x20\x20\x20p := Pinger spawn\n\
         \x20\x20\x20\x20p ping\n\
         \x20\x20\x20\x20p ping\n\
         \x20\x20\x20\x20self assert: p ping equals: 1\n",
    )
    .expect("write test/PingerTest.bt");
}

/// A directory component long enough that any absolute path under it, quoted
/// in an error message, runs past miette's 80-column wrap (as a macOS
/// `/private/var/folders/…` temp path does). See [`long_path_dir`].
#[allow(dead_code)]
pub const LONG_DIR_NAME: &str = "a_directory_name_long_enough_to_pass_eighty_cols";

/// A temp directory holding [`LONG_DIR_NAME`]; returns the guard and that
/// long directory. Use it where a test asserts an error message quotes a path
/// whole (BT-5472, BT-5493, BT-5494).
#[allow(dead_code)]
pub fn long_path_dir() -> (TempDir, PathBuf) {
    let dir = tempfile::tempdir().expect("create tempdir");
    let long = dir.path().join(LONG_DIR_NAME);
    std::fs::create_dir(&long).expect("mkdir long dir");
    (dir, long)
}

/// Every entry under `root`, recursively, as `(path relative to root,
/// contents)` sorted by path: `None` for a directory, `Some(bytes)` for a
/// file. Top-level entries named in `skip` are left out. Compare two calls to
/// prove a directory was left untouched, or print one to show a tree.
#[allow(dead_code)]
pub fn tree_snapshot(root: &Path, skip: &[&str]) -> Vec<(PathBuf, Option<Vec<u8>>)> {
    let mut out = Vec::new();
    let mut stack = vec![root.to_path_buf()];
    while let Some(dir) = stack.pop() {
        let Ok(entries) = std::fs::read_dir(&dir) else {
            continue;
        };
        for entry in entries.flatten() {
            let path = entry.path();
            let rel = path.strip_prefix(root).expect("under root").to_path_buf();
            if dir == root && skip.iter().any(|s| rel == Path::new(s)) {
                continue;
            }
            if path.is_dir() {
                out.push((rel, None));
                stack.push(path);
            } else {
                out.push((rel, Some(std::fs::read(&path).expect("read file"))));
            }
        }
    }
    out.sort();
    out
}

/// Write the [`fixture_project`] library project into an existing `root`.
#[allow(dead_code)]
pub fn write_fixture_project(root: &Path) {
    std::fs::create_dir_all(root.join("src")).expect("mkdir src");
    std::fs::create_dir_all(root.join("test")).expect("mkdir test");

    std::fs::write(
        root.join("beamtalk.toml"),
        "# Copyright 2026 James Casey\n\
         # SPDX-License-Identifier: Apache-2.0\n\
         \n\
         [package]\n\
         name = \"cli_subprocess_fixture\"\n\
         version = \"0.1.0\"\n\
         \n\
         [dependencies]\n",
    )
    .expect("write beamtalk.toml");

    std::fs::write(
        root.join("src/Greeter.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         /// Trivial greeter used by CLI subprocess tests.\n\
         Value subclass: Greeter\n\
         \n\
         \x20\x20hello => \"hello\"\n",
    )
    .expect("write src/Greeter.bt");

    std::fs::write(
        root.join("test/GreeterTest.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         TestCase subclass: GreeterTest\n\
         \n\
         \x20\x20testHello => self assert: Greeter new hello equals: \"hello\"\n",
    )
    .expect("write test/GreeterTest.bt");
}

/// Turn the shared library fixture into a releasable service: an
/// `[application]` section naming a root supervisor, plus that supervisor
/// class.
#[allow(dead_code)]
pub fn make_releasable(project: &Path) {
    std::fs::write(
        project.join("beamtalk.toml"),
        "# Copyright 2026 James Casey\n\
         # SPDX-License-Identifier: Apache-2.0\n\
         \n\
         [package]\n\
         name = \"cli_subprocess_fixture\"\n\
         version = \"0.1.0\"\n\
         \n\
         [application]\n\
         supervisor = \"FixtureSup\"\n\
         \n\
         [dependencies]\n",
    )
    .expect("write beamtalk.toml");

    std::fs::write(
        project.join("src/FixtureSup.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         Supervisor subclass: FixtureSup\n\
         \n\
         \x20\x20childSpecs => #()\n",
    )
    .expect("write src/FixtureSup.bt");
}

/// Start a `Reader` actor with the application, which reads stdin and then
/// prints and logs (BT-7008).
#[allow(dead_code)]
pub fn add_reader_actor(project: &Path) {
    std::fs::write(
        project.join("src/Reader.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         Actor subclass: Reader\n\
         \x20\x20state: line = #unread\n\
         \n\
         \x20\x20initialize =>\n\
         \x20\x20\x20\x20self.line := Console readLine\n\
         \x20\x20\x20\x20Console printLine: \"line \" ++ self.line printString\n\
         \x20\x20\x20\x20Console printLine: \"rest \" ++ Console readAll printString\n\
         \x20\x20\x20\x20Logger warning: \"logged after the read\"\n\
         \n\
         \x20\x20lineRead => self.line\n",
    )
    .expect("write src/Reader.bt");
    let supervisor = project.join("src/FixtureSup.bt");
    let source = std::fs::read_to_string(&supervisor).expect("read src/FixtureSup.bt");
    std::fs::write(&supervisor, source.replace("#()", "#(Reader)"))
        .expect("write src/FixtureSup.bt");
}

/// Writes a trait (`Tagged`, with provided method `tag`) and a class that
/// `uses:` it (`Widget`) into *separate* files under `src_dir` (BT-3673). A
/// typed call to `tag` on a `Widget` from a third file must resolve on every
/// surface, because the flattened provision lives only in `Widget`'s
/// `ClassInfo` there.
#[allow(dead_code)]
pub fn write_cross_file_trait_sources(src_dir: &Path) {
    std::fs::create_dir_all(src_dir).expect("mkdir src");
    std::fs::write(
        src_dir.join("Tagged.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         Protocol define: Tagged\n\
         \x20\x20name -> String\n\
         \n\
         \x20\x20tag -> String => self name\n",
    )
    .expect("write Tagged.bt");
    std::fs::write(
        src_dir.join("Widget.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         Object subclass: Widget\n\
         \x20\x20uses: Tagged\n\
         \x20\x20name -> String => \"w\"\n",
    )
    .expect("write Widget.bt");
}

/// Run `cmd` the way CI, scripts and editor integrations do — stdin closed,
/// stdout and stderr piped and read to end of output — but give up after
/// `limit` instead of hanging (BT-5376).
///
/// `Ok` once the child has exited *and* both pipes have reached end of
/// output. `Err` (with whatever was read) otherwise, saying whether the child
/// itself was still running or had exited with a descendant still holding its
/// pipes; a descendant is the caller's to clean up (e.g. a
/// [`WorkspaceStopGuard`]). `assert_cmd`'s own `.timeout()` cannot stand in
/// for this: it bounds the wait for the child, then joins its pipe readers
/// unbounded, so a descendant holding a pipe hangs the test anyway.
#[allow(dead_code)] // some test binaries don't call every helper
pub fn output_within(
    mut cmd: std::process::Command,
    limit: std::time::Duration,
) -> Result<std::process::Output, String> {
    let out = beamtalk_process::bounded_output::output_within(&mut cmd, limit)
        .map_err(|e| format!("spawn failed: {e}"))?;
    match out.status {
        Some(status) if out.pipes_closed => Ok(std::process::Output {
            status,
            stdout: out.stdout,
            stderr: out.stderr,
        }),
        _ => {
            let state = match out.status {
                Some(status) => format!(
                    "the child exited ({status}) but its stdout/stderr never reached end of \
                     output: a process it started still holds the caller's pipes"
                ),
                None => "the child was still running (killed)".to_string(),
            };
            Err(format!(
                "no end of output within {limit:?}; {state}\n--- stdout ---\n{}\n--- stderr ---\n{}",
                String::from_utf8_lossy(&out.stdout),
                String::from_utf8_lossy(&out.stderr)
            ))
        }
    }
}

/// mise's own directories: the variable that names each, the XDG variable it
/// defaults below, and that one's default below `HOME`. `just_recipes.py` has
/// the same table (`MISE_DIRS`); its tests compare the two.
#[allow(dead_code)] // some test binaries don't call every helper
const MISE_DIRS: [(&str, &str, &str); 4] = [
    ("MISE_CONFIG_DIR", "XDG_CONFIG_HOME", ".config"),
    ("MISE_DATA_DIR", "XDG_DATA_HOME", ".local/share"),
    ("MISE_STATE_DIR", "XDG_STATE_HOME", ".local/state"),
    ("MISE_CACHE_DIR", "XDG_CACHE_HOME", MISE_CACHE_BASE),
];
#[allow(dead_code)] // some test binaries don't call every helper
const MISE_CACHE_BASE: &str = if cfg!(target_os = "macos") {
    "Library/Caches"
} else {
    ".cache"
};

/// The mise directories of this process's real `HOME`, for a `beamtalk`
/// child given an isolated `HOME`: a mise-managed `erl` shim keeps its
/// installs and its list of trusted files under the real home, and the
/// isolated one would hide them. Only variables the caller has not already
/// set; empty without a `HOME` and on Windows, where mise keeps its installs
/// under `LOCALAPPDATA`.
#[allow(dead_code)] // some test binaries don't call every helper
pub fn mise_dirs_of_real_home() -> Vec<(&'static str, std::ffi::OsString)> {
    let set = |var| std::env::var_os(var).filter(|v| !v.is_empty());
    let Some(real_home) = set("HOME").filter(|_| !cfg!(windows)).map(PathBuf::from) else {
        return Vec::new();
    };
    MISE_DIRS
        .into_iter()
        .filter(|(var, _, _)| set(var).is_none())
        .map(|(var, xdg, rel)| {
            let base = set(xdg).map_or_else(|| real_home.join(rel), PathBuf::from);
            (var, base.join("mise").into_os_string())
        })
        .collect()
}

#[allow(dead_code)] // some test binaries don't call every helper
pub fn write_run_fixture(project: &std::path::Path, name: &str, source: &str) {
    std::fs::write(
        project.join(format!("src/{name}.bt")),
        format!(
            "// Copyright 2026 James Casey\n// SPDX-License-Identifier: Apache-2.0\n\n{source}"
        ),
    )
    .unwrap();
}

/// Stops the fixture project's workspace (or the named one) on drop, so a
/// failed assertion in the test body doesn't leak a detached BEAM node
/// between test runs.
#[allow(dead_code)] // some test binaries don't call every helper
pub struct WorkspaceStopGuard {
    pub project_dir: PathBuf,
    /// A named workspace (`workspace create <name>`); `None` for the
    /// project's own.
    pub name: Option<String>,
}

impl Drop for WorkspaceStopGuard {
    fn drop(&mut self) {
        let _ = beamtalk()
            .current_dir(&self.project_dir)
            .args(["workspace", "stop"])
            .args(self.name.as_deref())
            .timeout(std::time::Duration::from_mins(1))
            .output();
    }
}

/// An epmd port for one test, and on drop a kill request to whatever epmd
/// listens there. epmd honours it only once no node is registered, so the
/// request is retried briefly (a stopped node's registration closes a moment
/// later), and an epmd that is still there afterwards is reported. Shared by
/// the release launcher tests and the REPL project-directory tests (BT-5756).
#[allow(dead_code)] // some test binaries don't call every helper
pub struct PrivateEpmd(pub u16);
#[allow(dead_code)]
impl PrivateEpmd {
    pub fn new() -> Self {
        let listener = std::net::TcpListener::bind("127.0.0.1:0").expect("pick a free port");
        Self(listener.local_addr().expect("local addr").port())
    }
}
impl Drop for PrivateEpmd {
    fn drop(&mut self) {
        use std::io::{Read, Write};
        for _ in 0..50 {
            let Ok(mut stream) = std::net::TcpStream::connect(("127.0.0.1", self.0)) else {
                return; // nothing listening: no epmd was started, or it is gone
            };
            // EPMD_KILL_REQ: a 2-byte length, then 'k'; epmd answers OK or NO.
            let mut reply = [0u8; 2];
            if stream.write_all(&[0, 1, b'k']).is_ok()
                && stream.read_exact(&mut reply).is_ok()
                && &reply == b"OK"
            {
                return;
            }
            std::thread::sleep(std::time::Duration::from_millis(100)); // sleep: wait for the stopped node to deregister
        }
        eprintln!("warning: the test's epmd on port {} did not stop", self.0);
    }
}

/// The `bin` directory of the Erlang/OTP on `PATH`, which holds Erlang's own
/// programs only (`PATH` may reach them through a directory that also holds
/// `beamtalk`, or through a version manager's shims).
#[allow(dead_code)] // some test binaries don't call every helper
pub fn erlang_bin() -> PathBuf {
    let output = std::process::Command::new("erl")
        .args(["-noshell", "-eval"])
        .arg("io:put_chars(code:root_dir()), halt().")
        .output()
        .expect("run erl");
    assert!(output.status.success(), "erl failed: {output:?}");
    Path::new(String::from_utf8_lossy(&output.stdout).trim()).join("bin")
}
