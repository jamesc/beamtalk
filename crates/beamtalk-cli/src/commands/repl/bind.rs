// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Network bind address resolution for the REPL WebSocket server.
//!
//! Handles parsing `--bind` CLI flag values into IP addresses,
//! including Tailscale interface auto-detection.
//!
//! **DDD Context:** CLI

use std::net::Ipv4Addr;
use std::process::Command;

use miette::{Result, miette};

/// Default bind address: localhost only (ADR 0020).
pub const DEFAULT_BIND_ADDR: Ipv4Addr = Ipv4Addr::LOCALHOST;

/// Resolve a `--bind` argument into an IPv4 address.
///
/// Supported values:
/// - `None` → `127.0.0.1` (default, localhost only)
/// - `"tailscale"` → auto-detect via `tailscale ip -4`
/// - Any valid IPv4 string → parsed directly
pub fn resolve_bind_addr(bind_arg: Option<&str>) -> Result<Ipv4Addr> {
    match bind_arg {
        None => Ok(DEFAULT_BIND_ADDR),
        Some(s) if s.eq_ignore_ascii_case("tailscale") => detect_tailscale_ip(),
        Some(s) => s
            .parse::<Ipv4Addr>()
            .map_err(|_| miette!("Invalid bind address: {s}\nExpected an IPv4 address (e.g., 192.168.1.5) or \"tailscale\".")),
    }
}

/// Returns true if the address is non-loopback (requires `--confirm-network`).
pub fn is_non_loopback(addr: Ipv4Addr) -> bool {
    !addr.is_loopback()
}

/// Validate that non-loopback binding is explicitly confirmed.
pub fn validate_network_binding(addr: Ipv4Addr, confirm_network: bool) -> Result<()> {
    if is_non_loopback(addr) && !confirm_network {
        Err(miette!(
            "⚠️  Binding to {addr} exposes the workspace to the network.\n\
             Prefer `beamtalk repl ssh://host/<dir>` for remote access, which needs no --bind. \
             Otherwise use --confirm-network to proceed, or --bind tailscale."
        ))
    } else {
        Ok(())
    }
}

/// Warning to print when the workspace listens on a non-loopback address
/// (BT-5070), `None` for loopback.
///
/// The REPL protocol is plain `ws://`: the auth cookie, every evaluated
/// expression and every result cross the network unencrypted, and anyone who
/// can read the traffic can take over the workspace. Confirming the binding
/// (`--confirm-network`) does not change that, so say it every start.
pub fn cleartext_warning(addr: Ipv4Addr) -> Option<String> {
    is_non_loopback(addr).then(|| {
        format!(
            "warning: binding to {addr} serves the REPL over unencrypted ws://. \
             The auth cookie and all eval traffic can be read or hijacked by anyone \
             on the network path. Prefer `beamtalk repl ssh://host/<dir>` (no --bind \
             needed, the cookie stays on the host), or use a Tailscale/WireGuard \
             network, or bind to 127.0.0.1."
        )
    })
}

/// Auto-detect the Tailscale IPv4 address via `tailscale ip -4`.
fn detect_tailscale_ip() -> Result<Ipv4Addr> {
    detect_tailscale_ip_with(|| Command::new("tailscale").args(["ip", "-4"]).output())
}

/// `detect_tailscale_ip`'s output-parsing logic, with the actual `tailscale`
/// subprocess spawn injected as a closure — a real `Command::output()`
/// call has no injection seam of its own, so a fake `run` lets tests exercise
/// every parse/validation branch (spawn failure, non-zero exit, empty/malformed
/// stdout) without a real `tailscale` binary on the test machine.
fn detect_tailscale_ip_with<F>(run: F) -> Result<Ipv4Addr>
where
    F: FnOnce() -> std::io::Result<std::process::Output>,
{
    let output = run().map_err(|e| {
        miette!(
            "Failed to run `tailscale ip -4`: {e}\n\
             Is Tailscale installed? See https://tailscale.com/download"
        )
    })?;

    if !output.status.success() {
        let stderr = String::from_utf8_lossy(&output.stderr);
        return Err(miette!(
            "Tailscale returned an error:\n{stderr}\n\
             Make sure Tailscale is running: `tailscale status`"
        ));
    }

    let ip_str = String::from_utf8_lossy(&output.stdout);
    // tailscale ip -4 may output multiple IPs (one per line); use the first.
    let ip_str = ip_str.lines().next().unwrap_or("").trim();

    if ip_str.is_empty() {
        return Err(miette!(
            "No output from `tailscale ip -4`.\n\
             Make sure Tailscale is connected: `tailscale status`"
        ));
    }

    ip_str.parse::<Ipv4Addr>().map_err(|_| {
        miette!(
            "Unexpected output from `tailscale ip -4`: \"{ip_str}\"\n\
             Expected an IPv4 address like 100.64.x.x"
        )
    })
}

#[cfg(test)]
mod tests {
    #[test]
    fn cleartext_warning_only_for_non_loopback_and_names_the_risk() {
        assert!(cleartext_warning(Ipv4Addr::LOCALHOST).is_none());
        let w = cleartext_warning(Ipv4Addr::new(192, 168, 1, 5)).unwrap();
        assert!(w.contains("192.168.1.5"));
        assert!(w.contains("unencrypted"));
        assert!(w.contains("cookie"));
        assert!(w.contains("ssh://"));
        assert!(cleartext_warning(Ipv4Addr::UNSPECIFIED).is_some());
    }

    use super::*;

    /// Builds a real `std::process::ExitStatus` for a given exit code without
    /// spawning a subprocess — `ExitStatus` has no public
    /// cross-platform constructor, so tests go through each platform's
    /// `from_raw` extension trait instead. Unix encodes the exit code in the
    /// high byte of the raw wait-status word; Windows' raw value is the exit
    /// code itself.
    fn exit_status(code: i32) -> std::process::ExitStatus {
        #[cfg(unix)]
        {
            use std::os::unix::process::ExitStatusExt;
            std::process::ExitStatus::from_raw(code << 8)
        }
        #[cfg(windows)]
        {
            use std::os::windows::process::ExitStatusExt;
            std::process::ExitStatus::from_raw(
                u32::try_from(code).expect("test exit code is non-negative"),
            )
        }
    }

    fn fake_output(code: i32, stdout: &str, stderr: &str) -> std::process::Output {
        std::process::Output {
            status: exit_status(code),
            stdout: stdout.as_bytes().to_vec(),
            stderr: stderr.as_bytes().to_vec(),
        }
    }

    #[test]
    fn test_detect_tailscale_ip_spawn_error() {
        let result = detect_tailscale_ip_with(|| {
            Err(std::io::Error::new(
                std::io::ErrorKind::NotFound,
                "no such file",
            ))
        });
        let err = result.unwrap_err().to_string();
        assert!(err.contains("Failed to run `tailscale ip -4`"));
        assert!(err.contains("Is Tailscale installed?"));
    }

    #[test]
    fn test_detect_tailscale_ip_nonzero_exit() {
        let result = detect_tailscale_ip_with(|| {
            Ok(fake_output(
                1,
                "",
                "failed to connect to local tailscaled\n",
            ))
        });
        let err = result.unwrap_err().to_string();
        assert!(err.contains("Tailscale returned an error"));
        assert!(err.contains("failed to connect to local tailscaled"));
    }

    #[test]
    fn test_detect_tailscale_ip_empty_output() {
        let result = detect_tailscale_ip_with(|| Ok(fake_output(0, "", "")));
        let err = result.unwrap_err().to_string();
        assert!(err.contains("No output from `tailscale ip -4`"));
    }

    #[test]
    fn test_detect_tailscale_ip_malformed_ip() {
        let result = detect_tailscale_ip_with(|| Ok(fake_output(0, "not-an-ip\n", "")));
        let err = result.unwrap_err().to_string();
        assert!(err.contains("Unexpected output from `tailscale ip -4`"));
    }

    #[test]
    fn test_detect_tailscale_ip_success_single_line() {
        let result = detect_tailscale_ip_with(|| Ok(fake_output(0, "100.64.0.5\n", "")));
        assert_eq!(result.unwrap(), Ipv4Addr::new(100, 64, 0, 5));
    }

    #[test]
    fn test_detect_tailscale_ip_success_uses_first_line_only() {
        // `tailscale ip -4` can be followed by a second (IPv6) line under
        // `tailscale ip` with no filter; -4 alone shouldn't emit one, but the
        // parser only ever reads the first line regardless.
        let result = detect_tailscale_ip_with(|| Ok(fake_output(0, "100.64.0.5\nfd7a::1\n", "")));
        assert_eq!(result.unwrap(), Ipv4Addr::new(100, 64, 0, 5));
    }

    #[test]
    fn test_resolve_none_returns_localhost() {
        assert_eq!(resolve_bind_addr(None).unwrap(), DEFAULT_BIND_ADDR);
    }

    #[test]
    fn test_resolve_explicit_ip() {
        let addr = resolve_bind_addr(Some("192.168.1.5")).unwrap();
        assert_eq!(addr, Ipv4Addr::new(192, 168, 1, 5));
    }

    #[test]
    fn test_resolve_all_interfaces() {
        let addr = resolve_bind_addr(Some("0.0.0.0")).unwrap();
        assert_eq!(addr, Ipv4Addr::UNSPECIFIED);
    }

    #[test]
    fn test_resolve_localhost() {
        let addr = resolve_bind_addr(Some("127.0.0.1")).unwrap();
        assert_eq!(addr, Ipv4Addr::LOCALHOST);
    }

    #[test]
    fn test_resolve_invalid_ip() {
        assert!(resolve_bind_addr(Some("not-an-ip")).is_err());
    }

    #[test]
    fn test_is_non_loopback() {
        assert!(!is_non_loopback(Ipv4Addr::LOCALHOST));
        assert!(is_non_loopback(Ipv4Addr::UNSPECIFIED));
        assert!(is_non_loopback(Ipv4Addr::new(192, 168, 1, 5)));
        assert!(is_non_loopback(Ipv4Addr::new(100, 64, 0, 1)));
    }

    #[test]
    fn test_validate_loopback_no_confirmation_needed() {
        assert!(validate_network_binding(Ipv4Addr::LOCALHOST, false).is_ok());
    }

    #[test]
    fn test_validate_non_loopback_requires_confirmation() {
        assert!(validate_network_binding(Ipv4Addr::UNSPECIFIED, false).is_err());
        assert!(validate_network_binding(Ipv4Addr::UNSPECIFIED, true).is_ok());
    }

    #[test]
    fn test_validate_non_loopback_with_confirmation() {
        assert!(validate_network_binding(Ipv4Addr::new(192, 168, 1, 5), true).is_ok());
    }
}
