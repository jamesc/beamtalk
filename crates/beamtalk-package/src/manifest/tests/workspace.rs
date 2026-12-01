// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! `manifest` tests: the `[workspace]` section (BT-5418).

use super::*;

const PACKAGE: &str = "[package]\nname = \"app\"\nversion = \"0.1.0\"\n";

fn settings(extra: &str) -> Result<WorkspaceSettings> {
    let dir = TempDir::new().unwrap();
    let root = write_manifest(&dir, &format!("{PACKAGE}{extra}"));
    read_workspace_settings(&root.join("beamtalk.toml"))
}

#[test]
fn absent_section_is_the_defaults() {
    assert_eq!(settings("").unwrap(), WorkspaceSettings::default());
}

#[test]
fn both_limits_parse_and_zero_means_unlimited() {
    let s = settings("\n[workspace]\neval-max-heap-mb = 0\neval-max-output-mb = 4\n").unwrap();
    assert_eq!(s.eval_max_heap_mb, Some(0));
    assert_eq!(s.eval_max_output_mb, Some(4));
}

#[test]
fn an_unknown_key_or_a_negative_limit_is_an_error() {
    assert!(settings("\n[workspace]\neval-max-heap = 1\n").is_err());
    assert!(settings("\n[workspace]\neval-max-heap-mb = -1\n").is_err());
}

#[test]
fn a_full_parse_accepts_the_section() {
    let dir = TempDir::new().unwrap();
    let root = write_manifest(
        &dir,
        &format!("{PACKAGE}\n[workspace]\neval-max-heap-mb = 64\n"),
    );
    parse_manifest_full(&root.join("beamtalk.toml")).unwrap();
}
