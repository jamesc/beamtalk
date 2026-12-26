// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! `beamtalk doctor` — verify environment setup and report actionable diagnostics.
//!
//! Checks all prerequisites for running Beamtalk: Erlang/OTP version, `erlc`,
//! sysroot validity, stdlib module count, and runtime apps. Inside a project,
//! also checks that this Beamtalk is new enough for the project and its
//! dependencies (`min-beamtalk`, BT-6837).
//!
//! With `--dev`, additionally checks developer toolchain: `rebar3`, `just`, `rustc`.

use beamtalk_cli::env::Env;
use beamtalk_process::outln;
use std::path::{Path, PathBuf};
use std::process::{Command, Output};
use std::time::Duration;

use miette::Result;

use crate::commands::deps::toolchain::{is_allowed, on_disk_message};
use beamtalk_core::install_modules::{self, InstalledModules, ShadowingModules};
use beamtalk_cli::repl_startup::{self, RuntimeLayout, beam_paths_for_layout, has_beam_files};

/// Run all doctor checks and print results.
///
/// When `dev` is true, additionally checks developer toolchain tools
/// (`rebar3`, `just`, `rustc`).
///
/// Returns `Ok(())` if all required checks pass, or an error if any fail.
pub fn run(env: &Env, dev: bool) -> Result<()> {
    let mut has_failure = false;
    let mut has_warning = false;

    // Resolve runtime once — stdlib and runtime-app checks reuse this.
    // Keep the error for actionable diagnostics (e.g. invalid BEAMTALK_RUNTIME_DIR).
    let runtime_result = repl_startup::find_runtime_dir_with_layout();
    let runtime_info = runtime_result.as_ref().ok();

    let mut checks = vec![
        check_erl(env),
        check_erlc(env),
        check_runtime(runtime_info, runtime_result.as_ref().err()),
        check_stdlib(runtime_info),
        check_runtime_apps(runtime_info),
    ];

    checks.extend(check_installed_modules(runtime_info));

    if dev {
        checks.push(check_tool(env, "rebar3"));
        checks.push(check_tool(env, "just"));
        checks.push(check_rustc(env));
    }

    for result in checks {
        match result {
            CheckResult::Pass(msg) => outln!("\u{2705} {msg}"),
            CheckResult::Fail(msg) => {
                outln!("\u{274c} {msg}");
                has_failure = true;
            }
            CheckResult::Warn(msg) => {
                outln!("\u{26a0}\u{fe0f}  {msg}");
                has_warning = true;
            }
        }
    }

    // Not an environment problem: the install instructions below don't fix it.
    let too_old = match check_min_beamtalk(env) {
        Some(message) if is_allowed(env) => {
            outln!("\u{26a0}\u{fe0f}  {message}");
            has_warning = true;
            false
        }
        Some(message) => {
            outln!("\u{274c} {message}");
            true
        }
        None => false,
    };

    // --- Summary ---
    outln!();
    if has_failure || too_old {
        outln!("Some checks failed. See above for details.");
        if has_failure {
            print_install_instructions();
        }
        miette::bail!("doctor found problems that must be fixed");
    } else if has_warning {
        outln!("All required checks passed (with warnings).");
        Ok(())
    } else {
        outln!("All checks passed!");
        Ok(())
    }
}

/// Result of a single doctor check.
enum CheckResult {
    Pass(String),
    Fail(String),
    Warn(String),
}

/// Resolved runtime directory and layout, computed once and shared across checks.
type RuntimeInfo = (PathBuf, RuntimeLayout);

// ---------------------------------------------------------------------------
// Individual checks
// ---------------------------------------------------------------------------

/// The `min-beamtalk` message for the project in the current directory, if this
/// Beamtalk is too old for it or for a dependency already fetched.
fn check_min_beamtalk(env: &Env) -> Option<String> {
    let root = beamtalk_project::package::find_package_root(Path::new("."))?;
    on_disk_message(env, camino::Utf8Path::from_path(&root)?)
}

/// Check that `erl` is on PATH and its OTP major is within the declared
/// support window (`otp-support.toml`, ADR 0125 §3.1): below the window
/// fails, above it warns that it is untested.
fn check_erl(env: &Env) -> CheckResult {
    let Some(erl_path) = which(env, "erl") else {
        return CheckResult::Fail("erl not found on PATH".into());
    };

    let window = beamtalk_cli::otp_support::window();
    match get_otp_version(env) {
        Some(version_str) => {
            match beamtalk_cli::otp_support::major_from_version_str(&version_str) {
                Some(major) if major < window.min_major => {
                    CheckResult::Fail(unsupported_otp_detail(major, &version_str, &erl_path))
                }
                Some(major) if major > window.max_major => CheckResult::Warn(format!(
                    "Erlang/OTP {version_str} ({erl_path}) — version {major} is newer than the \
                 tested window ({}) and is untested",
                    window.display_range()
                )),
                Some(_) => CheckResult::Pass(format!("Erlang/OTP {version_str} ({erl_path})")),
                None => CheckResult::Fail(format!(
                    "Erlang/OTP found ({erl_path}) but could not parse version: {version_str}"
                )),
            }
        }
        None => CheckResult::Fail(format!(
            "erl found ({erl_path}) but could not determine OTP version"
        )),
    }
}

/// The `check_erl` failure line for an OTP major below the window's floor:
/// the shared [`beamtalk_cli::otp_support::below_floor_message`] (the same
/// text every BEAM-booting command fails fast with), plus where `erl` is.
fn unsupported_otp_detail(major: u32, version_str: &str, erl_path: &str) -> String {
    let msg = beamtalk_cli::otp_support::below_floor_message(major)
        .unwrap_or_else(|| format!("Erlang/OTP {major} is unsupported"));
    format!("{msg} — found {version_str} at {erl_path}")
}

/// Check that `erlc` is on PATH.
fn check_erlc(env: &Env) -> CheckResult {
    match which(env, "erlc") {
        Some(p) => CheckResult::Pass(format!("erlc found ({p})")),
        None => CheckResult::Fail("erlc not found on PATH".into()),
    }
}

/// Check that the Beamtalk runtime directory can be found.
fn check_runtime(info: Option<&RuntimeInfo>, err: Option<&miette::Report>) -> CheckResult {
    let Some((path, layout)) = info else {
        if let Some(old) = err.and_then(|e| e.downcast_ref::<ShadowingModules>()) {
            let help = miette::Diagnostic::help(old).map_or_else(String::new, |h| h.to_string());
            return CheckResult::Fail(format!("{old}\n  {help}"));
        }
        let detail = err.map_or_else(
            || "run from the repo root or set BEAMTALK_RUNTIME_DIR".into(),
            |e| format!("{e}"),
        );
        return CheckResult::Fail(format!("Beamtalk runtime not found — {detail}"));
    };

    let label = match layout {
        RuntimeLayout::Dev => "dev",
        RuntimeLayout::Installed => "installed",
    };
    let display_path = beamtalk_core::paths::canonicalize(path).unwrap_or_else(|_| path.clone());
    CheckResult::Pass(format!(
        "Beamtalk runtime: {} ({label})",
        display_path.display()
    ))
}

/// Count stdlib `.beam` modules.
fn check_stdlib(info: Option<&RuntimeInfo>) -> CheckResult {
    let Some((path, layout)) = info else {
        return CheckResult::Fail("Stdlib: cannot check (runtime not found)".into());
    };

    let beam_paths = beam_paths_for_layout(path, *layout);
    let count = count_beam_files(&beam_paths.stdlib_ebin);

    if count > 0 {
        CheckResult::Pass(format!("Stdlib: {count} modules"))
    } else {
        CheckResult::Fail(format!(
            "Stdlib: no .beam files in {}",
            beam_paths.stdlib_ebin.display()
        ))
    }
}

/// Check that key runtime OTP apps have .beam files.
fn check_runtime_apps(info: Option<&RuntimeInfo>) -> CheckResult {
    let Some((path, layout)) = info else {
        return CheckResult::Fail("Runtime apps: cannot check (runtime not found)".into());
    };

    let beam_paths = beam_paths_for_layout(path, *layout);
    let mut present = Vec::new();
    let mut missing = Vec::new();

    for (name, ebin) in [
        ("beamtalk_runtime", &beam_paths.runtime_ebin),
        ("beamtalk_workspace", &beam_paths.workspace_ebin),
        ("beamtalk_compiler", &beam_paths.compiler_ebin),
    ] {
        if has_beam_files(ebin) {
            present.push(name);
        } else {
            missing.push(name);
        }
    }

    if missing.is_empty() {
        CheckResult::Pass(format!("Runtime: {}", present.join(", ")))
    } else {
        CheckResult::Fail(format!("Runtime: missing apps: {}", missing.join(", ")))
    }
}

/// What finding the runtime left in an installed layout: it has already
/// removed the modules of an older version that it could (BT-5877). Says
/// nothing about a good install.
fn check_installed_modules(info: Option<&RuntimeInfo>) -> Option<CheckResult> {
    let (path, RuntimeLayout::Installed) = info? else {
        return None;
    };
    let version = super::build_stamp::current_beamtalk_version();
    match install_modules::inspect(path, version) {
        InstalledModules::OtherVersion(other) => Some(CheckResult::Warn(format!(
            "This is Beamtalk {version}, but the modules in {} are from {other}. Delete the \
             install folder and install Beamtalk again.",
            path.display()
        ))),
        InstalledModules::Listed(old) if !old.is_empty() => Some(CheckResult::Warn(format!(
            "{} old module file(s) from an earlier version could not be removed from {}. They \
             are not used. To clean up, delete the install folder and install Beamtalk again.",
            old.len(),
            path.display()
        ))),
        InstalledModules::Listed(_) | InstalledModules::Unlisted => None,
    }
}

// ---------------------------------------------------------------------------
// Dev-only checks
// ---------------------------------------------------------------------------

/// Check that a named tool is on PATH (used for dev toolchain checks).
fn check_tool(env: &Env, name: &str) -> CheckResult {
    match which(env, name) {
        Some(p) => CheckResult::Pass(format!("{name} found ({p})")),
        None => CheckResult::Fail(format!("{name} not found on PATH")),
    }
}

/// Check that `rustc` is on PATH and report its version.
fn check_rustc(env: &Env) -> CheckResult {
    let Some(rustc_path) = which(env, "rustc") else {
        return CheckResult::Fail("rustc not found on PATH".into());
    };

    let mut probe = Command::new("rustc");
    probe.arg("--version");
    let version = run_bounded(probe, TOOL_PROBE_TIMEOUT)
        .filter(|o| o.status.success())
        .map(|o| String::from_utf8_lossy(&o.stdout).trim().to_string());

    match version {
        Some(v) => CheckResult::Pass(format!("{v} ({rustc_path})")),
        None => CheckResult::Warn(format!(
            "rustc found ({rustc_path}) but could not get version"
        )),
    }
}

// ---------------------------------------------------------------------------
// Helpers
// ---------------------------------------------------------------------------

/// Upper bound for a `--dev` tool version probe.
const TOOL_PROBE_TIMEOUT: Duration = Duration::from_secs(10);

/// Run `cmd` and collect its output, giving up after `timeout`.
///
/// Stdin is closed and `RUSTUP_AUTO_INSTALL=0` is set so a rustup shim with no
/// installed toolchain fails fast instead of downloading one (BT-5700). On
/// timeout the child is killed and `None` returned.
fn run_bounded(mut cmd: Command, timeout: Duration) -> Option<Output> {
    use std::io::Read;
    use std::process::Stdio;
    fn drain<R: Read + Send + 'static>(r: Option<R>) -> std::thread::JoinHandle<Vec<u8>> {
        std::thread::spawn(move || {
            let mut buf = Vec::new();
            if let Some(mut r) = r {
                let _ = r.read_to_end(&mut buf);
            }
            buf
        })
    }
    let mut child = cmd
        .env("RUSTUP_AUTO_INSTALL", "0")
        .stdin(Stdio::null())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .ok()?;
    // Drain on threads so a chatty child cannot block on a full pipe.
    let out = drain(child.stdout.take());
    let err = drain(child.stderr.take());
    let deadline = std::time::Instant::now() + timeout;
    loop {
        match child.try_wait() {
            Ok(Some(status)) => {
                return Some(Output {
                    status,
                    stdout: out.join().ok()?,
                    stderr: err.join().ok()?,
                });
            }
            Ok(None) if std::time::Instant::now() < deadline => {
                std::thread::sleep(Duration::from_millis(20));
            }
            _ => {
                // Do not join the readers: a grandchild may still hold the pipes.
                let _ = child.kill();
                let _ = child.wait();
                return None;
            }
        }
    }
}

/// Find an executable on PATH, returning its full path as a string. The one
/// PATH finder is `beamtalk_process::erl::which` (BT-6055).
fn which(env: &Env, name: &str) -> Option<String> {
    beamtalk_process::erl::which(env, name).map(|path| path.display().to_string())
}

/// Query the running OTP release version string (e.g. "27").
fn get_otp_version(env: &Env) -> Option<String> {
    let output = beamtalk_process::erl::ErlCommand::probe(env)
        .args([
            "-noshell",
            "-eval",
            "io:format(\"~ts\", [erlang:system_info(otp_release)]), halt().",
        ])
        .output()
        .ok()?;

    if !output.status.success() {
        return None;
    }

    let version = String::from_utf8_lossy(&output.stdout).trim().to_string();
    if version.is_empty() {
        None
    } else {
        Some(version)
    }
}

/// Count `.beam` files in a directory.
fn count_beam_files(dir: &Path) -> usize {
    std::fs::read_dir(dir).map_or(0, |entries| {
        entries
            .flatten()
            .filter(|e| e.path().extension().is_some_and(|ext| ext == "beam"))
            .count()
    })
}

/// Target platform for the install hint (a parameter so tests can cover all).
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
enum HintOs {
    MacOs,
    Linux,
    Windows,
    Other,
}

impl HintOs {
    fn current() -> Self {
        if cfg!(target_os = "macos") {
            Self::MacOs
        } else if cfg!(target_os = "linux") {
            Self::Linux
        } else if cfg!(target_os = "windows") {
            Self::Windows
        } else {
            Self::Other
        }
    }
}

/// The asdf steps that leave a supported `erl` on PATH from that install:
/// install, *select* the version (`asdf set`, asdf >= 0.16), and put the
/// shims directory on PATH. Without the last two, asdf provides no `erl`.
fn asdf_steps(major: u32) -> Vec<String> {
    vec![
        "  asdf plugin add erlang".to_string(),
        format!("  asdf install erlang {major}.0"),
        format!(
            "  asdf set -u erlang {major}.0       # select it (asdf >= 0.16; older: asdf global)"
        ),
        "  export PATH=\"${ASDF_DATA_DIR:-$HOME/.asdf}/shims:$PATH\"   # add to your shell profile"
            .to_string(),
    ]
}

/// Platform-specific installation instructions, naming the declared support
/// window (`otp-support.toml`, ADR 0125 §3.1) and recommending its newest
/// major.
fn install_instructions(
    os: HintOs,
    window: beamtalk_cli::otp_support::OtpSupportWindow,
) -> Vec<String> {
    let recommended = window.max_major;
    let mut lines = vec![
        String::new(),
        format!(
            "Install Erlang/OTP {} (recommended: {recommended}):",
            window.display_range()
        ),
    ];
    match os {
        HintOs::MacOs => {
            lines.push(
                "  brew install erlang               # Homebrew (links erl onto PATH)".to_string(),
            );
            lines.push(
                "  # A versioned formula (erlang@N) is keg-only and does not link erl; if you use one, add"
                    .to_string(),
            );
            lines.push(format!(
                "  #   export PATH=\"$(brew --prefix erlang@{})/bin:$PATH\"",
                window.min_major
            ));
            lines.push(
                "  # Intel Macs: Homebrew has no bottle. Fastest: a prebuilt archive, OTP-<version>-macos-amd64.tar.gz,"
                    .to_string(),
            );
            lines.push(
                "  #   from https://github.com/erlef/otp_builds/releases (extract it, put its bin on PATH)."
                    .to_string(),
            );
            lines.push("  # Or asdf, which compiles OTP from source (30+ minutes):".to_string());
            lines.extend(asdf_steps(recommended));
        }
        HintOs::Linux => {
            lines.push(format!(
                "  Debian/Ubuntu: the distro `erlang` package is too old (need {}); use asdf or the",
                window.display_range()
            ));
            lines.push(
                "  Erlang Solutions / RabbitMQ repos: https://www.erlang.org/downloads".to_string(),
            );
            lines.extend(asdf_steps(recommended));
        }
        HintOs::Windows => {
            lines.push("  Download from https://www.erlang.org/downloads".to_string());
            lines.push(
                "  The erlang.org installer does not put erl on PATH: add its bin directory to PATH"
                    .to_string(),
            );
            lines.push("  Or use: choco install erlang".to_string());
        }
        HintOs::Other => lines.push("  See https://www.erlang.org/downloads".to_string()),
    }
    lines
}

fn print_install_instructions() {
    for line in install_instructions(HintOs::current(), beamtalk_cli::otp_support::window()) {
        outln!("{line}");
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// BT-5513: every asdf hint selects the version and puts the shims on
    /// PATH — installing alone leaves no working `erl`.
    #[test]
    fn asdf_hints_select_version_and_put_shims_on_path() {
        let w = beamtalk_cli::otp_support::window();
        for os in [HintOs::MacOs, HintOs::Linux] {
            let text = install_instructions(os, w).join("\n");
            assert!(text.contains("asdf install erlang"), "{os:?}: {text}");
            assert!(
                text.contains(&format!("asdf set -u erlang {}.0", w.max_major)),
                "{os:?} must select the installed version: {text}"
            );
            assert!(
                text.contains("/shims:$PATH"),
                "{os:?} must put the asdf shims on PATH: {text}"
            );
        }
    }

    /// BT-5738: the erlang.org Windows installer does not put `erl` on PATH,
    /// so the Windows hint must say to add its `bin` directory.
    #[test]
    fn windows_hint_says_installer_does_not_set_path() {
        let w = beamtalk_cli::otp_support::window();
        let text = install_instructions(HintOs::Windows, w).join("\n");
        assert!(text.contains("does not put erl on PATH"), "{text}");
    }

    /// BT-5513: Homebrew's `erlang@N` is keg-only, so the macOS hint must say
    /// to put its keg on PATH (or use the unversioned formula).
    #[test]
    fn macos_hint_covers_keg_only_versioned_formula() {
        let w = beamtalk_cli::otp_support::window();
        let text = install_instructions(HintOs::MacOs, w).join("\n");
        assert!(text.contains("brew install erlang "), "{text}");
        assert!(
            text.contains(&format!("$(brew --prefix erlang@{})/bin", w.min_major)),
            "{text}"
        );
    }

    /// BT-5876: Homebrew has no erlang bottles for Intel Macs, so the hint and
    /// both docs must send Intel users to asdf.
    #[test]
    fn macos_intel_routes_to_asdf() {
        const README: &str = include_str!(concat!(env!("CARGO_MANIFEST_DIR"), "/../../README.md"));
        const GUIDE: &str = include_str!(concat!(
            env!("CARGO_MANIFEST_DIR"),
            "/../../docs/beamtalk-installation.md"
        ));
        let w = beamtalk_cli::otp_support::window();
        let text = install_instructions(HintOs::MacOs, w).join("\n");
        assert!(text.contains("Intel Macs"), "{text}");
        assert!(text.contains("asdf install erlang"), "{text}");
        // BT-5965: asdf compiles OTP from source (slower than a 5-minute budget),
        // so the primary Intel route is a prebuilt erlef/otp_builds archive.
        assert!(text.contains("macos-amd64.tar.gz"), "{text}");
        for (name, doc) in [("README.md", README), ("beamtalk-installation.md", GUIDE)] {
            assert!(
                doc.contains("macOS (Intel)"),
                "{name}: no Intel macOS route"
            );
            assert!(
                doc.contains("macos-amd64.tar.gz"),
                "{name}: no prebuilt Intel macOS archive route"
            );
        }
    }

    /// BT-5513: README and the installation guide give the same steps the
    /// doctor hint does (select the version, shims on PATH, keg-only brew).
    #[test]
    fn docs_install_steps_match_doctor_hint() {
        const README: &str = include_str!(concat!(env!("CARGO_MANIFEST_DIR"), "/../../README.md"));
        const GUIDE: &str = include_str!(concat!(
            env!("CARGO_MANIFEST_DIR"),
            "/../../docs/beamtalk-installation.md"
        ));
        let w = beamtalk_cli::otp_support::window();
        // Every asdf command line the hint prints (comment stripped) must be
        // in both docs, as must the keg-only brew PATH line.
        let mut expected: Vec<String> = asdf_steps(w.max_major)
            .iter()
            .map(|l| {
                l.split("   #")
                    .next()
                    .unwrap()
                    .split("  #")
                    .next()
                    .unwrap()
                    .trim()
                    .to_string()
            })
            .collect();
        expected.push(format!("$(brew --prefix erlang@{})/bin", w.min_major));
        for (name, doc) in [("README.md", README), ("beamtalk-installation.md", GUIDE)] {
            for want in &expected {
                assert!(doc.contains(want.as_str()), "{name} is missing `{want}`");
            }
            assert!(
                doc.contains("asdf global erlang"),
                "{name}: no fallback for asdf < 0.16"
            );
        }
    }

    /// BT-5700: a tool that never exits (e.g. a rustup shim waiting on the
    /// network on macOS) must not hang `doctor --dev`.
    #[cfg(unix)]
    #[test]
    fn run_bounded_gives_up_on_a_hanging_tool() {
        use std::os::unix::fs::PermissionsExt;
        let dir = std::env::temp_dir().join(format!("bt5700-hang-{}", std::process::id()));
        std::fs::create_dir_all(&dir).expect("mkdir");
        let script = dir.join("hang.sh");
        std::fs::write(&script, "#!/bin/sh\nsleep 20\n").expect("write");
        std::fs::set_permissions(&script, std::fs::Permissions::from_mode(0o755)).expect("chmod");

        let start = std::time::Instant::now();
        let out = run_bounded(Command::new(&script), Duration::from_millis(500));
        let elapsed = start.elapsed();
        let _ = std::fs::remove_dir_all(&dir);

        assert!(out.is_none(), "a timed-out probe yields no output");
        assert!(elapsed < Duration::from_secs(10), "took {elapsed:?}");
    }

    #[cfg(unix)]
    #[test]
    fn run_bounded_returns_output_of_a_fast_tool() {
        let out = run_bounded(Command::new("echo"), Duration::from_secs(10)).expect("output");
        assert!(out.status.success());
    }

    #[test]
    fn count_beam_files_nonexistent_dir() {
        assert_eq!(count_beam_files(Path::new("/nonexistent/path")), 0);
    }

    /// BT-4605: OTP below the window's floor reports "unsupported, need N+"
    /// (the toolchain's `.beam` files cannot load there), not a range.
    #[test]
    fn unsupported_otp_detail_names_the_floor() {
        let floor = beamtalk_cli::otp_support::window().min_major;
        let below = floor - 1;
        let msg = unsupported_otp_detail(below, &below.to_string(), "/usr/bin/erl");
        assert!(
            msg.starts_with(&format!("Erlang/OTP {below} is unsupported")),
            "got: {msg}"
        );
        assert!(msg.contains(&format!("needs OTP {floor}+")), "got: {msg}");
        assert!(msg.contains("/usr/bin/erl"), "got: {msg}");
    }
}
