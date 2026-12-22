// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Which published version the `min-beamtalk` error suggests. The check itself
//! is tested in `beamtalk_project::min_beamtalk`, and end to end in
//! `tests/cli/cli_min_beamtalk.rs`.

use super::*;

fn entry(versions: &[(&str, Option<&str>)]) -> RegistryEntry {
    use std::fmt::Write as _;
    let mut toml = "name = \"exdura\"\n".to_string();
    for (version, min) in versions {
        let _ = write!(
            toml,
            "\n[[versions]]\nversion = \"{version}\"\ngit = \"https://example.invalid/x\"\n"
        );
        if let Some(min) = min {
            let _ = writeln!(toml, "min-beamtalk = \"{min}\"");
        }
    }
    registry::parse_index_entry("exdura", &toml).unwrap()
}

#[test]
fn suggests_the_newest_version_the_toolchain_supports() {
    let entry = entry(&[
        ("0.9.0", Some("0.8.0")),
        ("0.10.0", Some("0.9.0")),
        ("0.11.0", Some("0.10.0")),
        ("0.12.0", Some("0.10.0")),
    ]);
    assert_eq!(
        newest_usable("0.9.0-edge+abc", &entry, "0.12.0"),
        Alternative::Supported("0.10.0".to_string())
    );
}

#[test]
fn says_when_the_suggestion_declares_no_minimum() {
    let entry = entry(&[("0.2.1", None), ("0.3.0", Some("0.10.0"))]);
    assert_eq!(
        newest_usable("0.9.0", &entry, "0.3.0"),
        Alternative::Undeclared("0.2.1".to_string())
    );
}

#[test]
fn never_suggests_the_version_that_was_refused() {
    // The index entry lacks the key that the package's own manifest has.
    let entry = entry(&[("0.3.0", None)]);
    assert_eq!(
        newest_usable("0.9.0", &entry, "0.3.0"),
        Alternative::NoneSupported
    );
}
