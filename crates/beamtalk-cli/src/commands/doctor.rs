// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! `beamtalk doctor` — verify environment setup and report actionable diagnostics.
//!
//! Checks all prerequisites for running Beamtalk: Erlang/OTP version, `erlc`,
//! sysroot validity, stdlib module count, and runtime apps.
//!
//! With `--dev`, additionally checks developer toolchain: `rebar3`, `just`, `rustc`.

use std::path::{Path, PathBuf};
use std::process::Command;

use miette::Result;

use beamtalk_cli::repl_startup::{self, RuntimeLayout, beam_paths_for_layout, has_beam_files};

/// Run all doctor checks and print results.
///
/// When `dev` is true, additionally checks developer toolchain tools
/// (`rebar3`, `just`, `rustc`).
///
/// Returns `Ok(())` if all required checks pass, or an error if any fail.
pub fn run(dev: bool) -> Result<()> {
    let mut has_failure = false;
    let mut has_warning = false;

    // Resolve runtime once — stdlib and runtime-app checks reuse this.
    // Keep the error for actionable diagnostics (e.g. invalid BEAMTALK_RUNTIME_DIR).
    let runtime_result = repl_startup::find_runtime_dir_with_layout();
    let runtime_info = runtime_result.as_ref().ok();

    let mut checks = vec![
        check_erl(),
        check_erlc(),
        check_runtime(runtime_info, runtime_result.as_ref().err()),
        check_stdlib(runtime_info),
        check_runtime_apps(runtime_info),
    ];

    if dev {
        checks.push(check_tool("rebar3"));
        checks.push(check_tool("just"));
        checks.push(check_rustc());
    }

    for result in checks {
        match result {
            CheckResult::Pass(msg) => println!("\u{2705} {msg}"),
            CheckResult::Fail(msg) => {
                println!("\u{274c} {msg}");
                has_failure = true;
            }
            CheckResult::Warn(msg) => {
                println!("\u{26a0}\u{fe0f}  {msg}");
                has_warning = true;
            }
        }
    }

    // --- Summary ---
    println!();
    if has_failure {
        println!("Some checks failed. See above for details.");
        print_install_instructions();
        miette::bail!("doctor found problems that must be fixed");
    } else if has_warning {
        println!("All required checks passed (with warnings).");
        Ok(())
    } else {
        println!("All checks passed!");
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

/// Check that `erl` is on PATH and its OTP major is within the declared
/// support window (`otp-support.toml`, ADR 0125 §3.1): below the window
/// fails, above it warns that it is untested.
fn check_erl() -> CheckResult {
    let Some(erl_path) = which("erl") else {
        return CheckResult::Fail("erl not found on PATH".into());
    };

    let window = beamtalk_cli::otp_support::window();
    match get_otp_version() {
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
fn check_erlc() -> CheckResult {
    match which("erlc") {
        Some(p) => CheckResult::Pass(format!("erlc found ({p})")),
        None => CheckResult::Fail("erlc not found on PATH".into()),
    }
}

/// Check that the Beamtalk runtime directory can be found.
fn check_runtime(info: Option<&RuntimeInfo>, err: Option<&miette::Report>) -> CheckResult {
    let Some((path, layout)) = info else {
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

// ---------------------------------------------------------------------------
// Dev-only checks
// ---------------------------------------------------------------------------

/// Check that a named tool is on PATH (used for dev toolchain checks).
fn check_tool(name: &str) -> CheckResult {
    match which(name) {
        Some(p) => CheckResult::Pass(format!("{name} found ({p})")),
        None => CheckResult::Fail(format!("{name} not found on PATH")),
    }
}

/// Check that `rustc` is on PATH and report its version.
fn check_rustc() -> CheckResult {
    let Some(rustc_path) = which("rustc") else {
        return CheckResult::Fail("rustc not found on PATH".into());
    };

    let version = Command::new("rustc")
        .arg("--version")
        .output()
        .ok()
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

/// Find an executable on PATH, returning its full path as a string.
fn which(name: &str) -> Option<String> {
    let cmd = if cfg!(windows) { "where" } else { "which" };
    Command::new(cmd)
        .arg(name)
        .output()
        .ok()
        .filter(|o| o.status.success())
        .map(|o| {
            String::from_utf8_lossy(&o.stdout)
                .lines()
                .next()
                .unwrap_or("")
                .trim()
                .to_string()
        })
        .filter(|s| !s.is_empty())
}

/// Query the running OTP release version string (e.g. "27").
fn get_otp_version() -> Option<String> {
    let output = beamtalk_workspace::erl_command()
        .args([
            "-noshell",
            "-eval",
            "io:format(\"~s\", [erlang:system_info(otp_release)]), halt().",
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

/// Print platform-specific installation instructions, naming the declared
/// support window (`otp-support.toml`, ADR 0125 §3.1) and recommending its
/// newest major.
fn print_install_instructions() {
    let window = beamtalk_cli::otp_support::window();
    let recommended = window.max_major;
    println!();
    println!(
        "Install Erlang/OTP {} (recommended: {recommended}):",
        window.display_range()
    );
    if cfg!(target_os = "macos") {
        println!("  brew install erlang               # Homebrew");
        println!("  asdf install erlang {recommended}.0   # asdf version manager");
    } else if cfg!(target_os = "linux") {
        println!(
            "  Debian/Ubuntu: the distro `erlang` package is too old (need {}); use asdf or the",
            window.display_range()
        );
        println!("  Erlang Solutions / RabbitMQ repos: https://www.erlang.org/downloads");
        println!("  asdf install erlang {recommended}.0   # asdf version manager");
    } else if cfg!(target_os = "windows") {
        println!("  Download from https://www.erlang.org/downloads");
        println!("  Or use: choco install erlang");
    } else {
        println!("  See https://www.erlang.org/downloads");
    }
}

#[cfg(test)]
mod tests {
    use super::*;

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
