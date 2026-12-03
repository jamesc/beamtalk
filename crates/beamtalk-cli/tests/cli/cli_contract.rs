// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Subprocess regression tests for CLI stream-routing and usage-error
//! contracts found by beamtalk-uat (BT-5371, BT-5395, BT-5400).

use crate::cli_common;

use predicates::str::contains;

/// BT-5371: `-v`/`-vv` tracing goes to stderr; stdout holds only the
/// program's own output, so `--format json` stays parseable.
#[test]
fn verbose_tracing_never_reaches_stdout() {
    let project = cli_common::fixture_project();
    for cmd in [
        &["lint", "--format", "json"][..],
        &["type-coverage", "--format", "json"][..],
        &["check"][..],
        &["check", "--format", "json"][..],
    ] {
        for v in ["-v", "-vv"] {
            let mut args = vec![v];
            args.extend_from_slice(cmd);
            let out = cli_common::beamtalk()
                .current_dir(project.path())
                .args(&args)
                .output()
                .expect("run beamtalk");
            let stdout = String::from_utf8_lossy(&out.stdout);
            for marker in [" DEBUG ", " TRACE ", " INFO "] {
                assert!(
                    !stdout.contains(marker),
                    "`beamtalk {args:?}` leaked tracing to stdout: {stdout}"
                );
            }
            if cmd.contains(&"json") {
                serde_json::from_str::<serde_json::Value>(&stdout).unwrap_or_else(|e| {
                    panic!("`beamtalk {args:?}` stdout not JSON ({e}): {stdout}")
                });
            }
        }
    }
}

/// BT-5395: an invalid `--status` is a clap usage error (exit 2), with
/// nothing on stdout.
#[test]
fn workspace_list_invalid_status_is_usage_error() {
    cli_common::beamtalk()
        .args(["workspace", "list", "--status", "bogus"])
        .assert()
        .failure()
        .code(2)
        .stdout("")
        .stderr(contains("invalid value 'bogus'"));
}

/// BT-5395: `workspace logs --level` is validated by clap too.
#[test]
fn workspace_logs_invalid_level_is_usage_error() {
    cli_common::beamtalk()
        .args(["workspace", "logs", "--level", "critical"])
        .assert()
        .failure()
        .code(2)
        .stdout("");
}

/// BT-5400: a failed `registry site` creates nothing.
#[test]
fn registry_site_invalid_index_creates_no_output_dir() {
    let tmp = tempfile::TempDir::new().unwrap();
    std::fs::create_dir(tmp.path().join("notidx")).unwrap();
    cli_common::beamtalk()
        .current_dir(tmp.path())
        .args([
            "registry", "site", "--index", "notidx", "--output", "zz/out",
        ])
        .assert()
        .failure()
        .code(1);
    assert!(
        !tmp.path().join("zz").exists(),
        "failed registry site left an output directory behind"
    );
}
