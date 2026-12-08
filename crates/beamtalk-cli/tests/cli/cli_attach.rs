// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Subprocess tests for `beamtalk workspace attach`.
//!
//! `attach` requires a running workspace to actually connect to a REPL
//! backend. These tests cover the input-validation surface — error paths
//! the user sees when they invoke attach without a workspace, against an
//! unknown workspace name, or with an inconsistent `--port`/`--cookie`
//! combination. Connecting to a live workspace is covered by e2e tests.

use crate::cli_common;

use predicates::prelude::*;
use predicates::str::contains;

#[test]
fn attach_without_workspace_in_cwd_errors() {
    let project = cli_common::fixture_project();
    cli_common::beamtalk()
        .current_dir(project.path())
        .args(["workspace", "attach"])
        .assert()
        .failure()
        .stderr(contains("No workspace found").or(contains("beamtalk workspace attach")));
}

#[test]
fn attach_with_unknown_workspace_name_errors() {
    let project = cli_common::fixture_project();
    cli_common::beamtalk()
        .current_dir(project.path())
        .args(["workspace", "attach", "no-such-workspace-12345"])
        .assert()
        .failure()
        .stderr(contains("does not exist"));
}

#[test]
fn attach_session_flag_is_documented_in_help() {
    cli_common::beamtalk()
        .args(["workspace", "attach", "--help"])
        .assert()
        .success()
        .stdout(contains("--session"))
        .stdout(contains("shares the session's bindings and eval queue"));
}

#[test]
fn attach_session_with_unknown_workspace_errors_before_joining() {
    let project = cli_common::fixture_project();
    cli_common::beamtalk()
        .current_dir(project.path())
        .args([
            "workspace",
            "attach",
            "no-such-workspace-12345",
            "--session",
            "session_1_ab",
        ])
        .assert()
        .failure()
        .stderr(contains("does not exist"));
}

#[test]
fn attach_session_with_port_and_cookie_to_nothing_listening_errors() {
    let port = beamtalk_repl_protocol::test_ports::closed_port();

    let project = cli_common::fixture_project();
    cli_common::beamtalk()
        .current_dir(project.path())
        .args([
            "workspace",
            "attach",
            "--port",
            &port.to_string(),
            "--cookie",
            "test-cookie",
            "--session",
            "session_1_ab",
        ])
        .assert()
        .failure()
        .stderr(contains("Failed to connect"));
}

#[test]
fn attach_with_port_but_no_cookie_errors() {
    // clap's `requires = "port"` is declared on --cookie (cookie requires
    // port), not the other way around, so --port alone passes clap's own
    // validation — the friendlier "a --cookie is required" message comes
    // from attach::run's own check.
    let project = cli_common::fixture_project();
    cli_common::beamtalk()
        .current_dir(project.path())
        .args(["workspace", "attach", "--port", "54321"])
        .assert()
        .failure()
        .stderr(contains("cookie"));
}

#[test]
fn attach_with_port_and_cookie_to_nothing_listening_errors() {
    let port = beamtalk_repl_protocol::test_ports::closed_port();

    let project = cli_common::fixture_project();
    cli_common::beamtalk()
        .current_dir(project.path())
        .args([
            "workspace",
            "attach",
            "--port",
            &port.to_string(),
            "--cookie",
            "test-cookie",
        ])
        .assert()
        .failure()
        .stderr(contains("Failed to connect"));
}

#[test]
fn attach_port_conflicts_with_positional_name() {
    let project = cli_common::fixture_project();
    cli_common::beamtalk()
        .current_dir(project.path())
        .args([
            "workspace",
            "attach",
            "some-name",
            "--port",
            "54321",
            "--cookie",
            "x",
        ])
        .assert()
        .failure()
        .stderr(contains("cannot be used with").or(contains("conflicts")));
}

/// BT-5733: `workspace attach --help` states the binding scope (each shell
/// has its own session, ADR 0081) and points to `Workspace bind:as:` for
/// sharing a value between shells.
#[test]
fn attach_help_states_binding_scope_and_bind_as_bt_5733() {
    cli_common::beamtalk()
        .args(["workspace", "attach", "--help"])
        .assert()
        .success()
        .stdout(contains("this shell has its own session"))
        .stdout(contains("Workspace bind: x as: #name"));
}
