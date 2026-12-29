// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! What a release of Beamtalk publishes, and how it gets onto this computer:
//! over HTTPS only, and taken only if it matches its published checksum
//! (BT-7276, BT-7348).
//!
//! **DDD Context:** Desktop Shell

use std::process::{Command, Stdio};

use beamtalk_workspace::sha256_hex;
use miette::{IntoDiagnostic, Result, miette};

/// Where releases are published.
pub const RELEASES: &str = "https://github.com/jamesc/beamtalk/releases";

/// Whether `text` has the form of a version. It becomes the name of a folder
/// and a part of an address, and the desktop app takes it from a workspace's
/// files.
#[must_use]
pub fn is_version(text: &str) -> bool {
    text.starts_with(|c: char| c.is_ascii_digit())
        && text
            .chars()
            .all(|c| c.is_ascii_alphanumeric() || matches!(c, '.' | '-' | '+'))
}

/// The numbers of the release `version`; `None` for a nightly or a build from
/// source, which are no release.
#[must_use]
pub fn release_number(version: &str) -> Option<(u32, u32, u32)> {
    let mut numbers = version.split('.').map(|part| part.parse().ok());
    let number = (numbers.next()??, numbers.next()??, numbers.next()??);
    numbers.next().is_none().then_some(number)
}

/// This computer in the words of the archive names (`linux-x86_64`).
#[must_use]
pub fn platform() -> String {
    let arch = match (std::env::consts::OS, std::env::consts::ARCH) {
        ("macos", "aarch64") => "arm64",
        (_, arch) => arch,
    };
    format!("{}-{arch}", std::env::consts::OS)
}

/// The checksum in a published `.sha256` file (`<hex>  <file name>`), which
/// must be the one of `file_name`.
fn published_checksum(content: &[u8], file_name: &str) -> Result<String> {
    let text = String::from_utf8_lossy(content);
    let mut words = text.split_whitespace();
    match (words.next(), words.next(), words.next()) {
        (Some(hex), Some(name), None)
            if hex.len() == 64
                && hex.bytes().all(|b| b.is_ascii_hexdigit())
                && name.trim_start_matches('*') == file_name =>
        {
            Ok(hex.to_ascii_lowercase())
        }
        _ => Err(miette!(
            "the published checksum of {file_name} can't be read; nothing was unpacked"
        )),
    }
}

/// Fetch the published file `name` at `url` with `fetch`, and its checksum
/// first.
///
/// # Errors
///
/// If it can't be fetched, or is not what was published.
pub fn fetch_checked(
    url: &str,
    name: &str,
    fetch: impl Fn(&str) -> Result<Vec<u8>>,
) -> Result<Vec<u8>> {
    let expected = published_checksum(&fetch(&format!("{url}.sha256"))?, name)?;
    let bytes = fetch(url)?;
    let actual = sha256_hex(&bytes);
    if actual != expected {
        return Err(miette!(
            help = "try again; a nightly may have been replaced during the download",
            "{name} doesn't match its published checksum (expected {expected}, got {actual}); \
             nothing was unpacked"
        ));
    }
    Ok(bytes)
}

/// Fetch `url` with `curl`, over HTTPS only.
///
/// # Errors
///
/// If `curl` is missing or the download fails.
pub fn fetch(url: &str) -> Result<Vec<u8>> {
    // A file, not a pipe: after a stall curl can start it anew.
    let file = tempfile::NamedTempFile::new().into_diagnostic()?;
    let output = Command::new("curl")
        .args(["--proto", "=https", "--proto-redir", "=https"])
        .args(["--fail", "--location", "--silent", "--show-error"])
        // A transfer that stalls ends too: others wait for it.
        .args(["--connect-timeout", "30", "--speed-limit", "1"])
        .args(["--speed-time", "60", "--retry", "3", "--output"])
        .arg(file.path())
        .args(["--", url])
        .stdin(Stdio::null())
        .output()
        .map_err(|e| {
            miette!(
                help = "install curl, or download {url} yourself",
                "cannot run `curl` to download anything: {e}"
            )
        })?;
    if output.status.success() {
        return std::fs::read(file.path()).into_diagnostic();
    }
    Err(miette!(
        "cannot download {url}: {}",
        String::from_utf8_lossy(&output.stderr).trim()
    ))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn only_a_release_has_numbers() {
        assert_eq!(release_number("0.12.1"), Some((0, 12, 1)));
        assert!(release_number("0.12.1") > release_number("0.9.10"));
        for other in [
            "0.12.0-dev+abc1234",
            "0.12.0-nightly+abc1234",
            "0.12",
            "1.2.3.4",
            "",
        ] {
            assert_eq!(release_number(other), None, "{other}");
        }
    }
}
