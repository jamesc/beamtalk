// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! A loose file is checked without the types of Erlang functions, so an
//! `@expect type` that needs them is not reported as stale (BT-7060).

use crate::cli_common::{beamtalk, require_built_stdlib, write_files};

use predicates::prelude::*;
use predicates::str::contains;

#[test]
fn a_loose_file_s_expect_type_is_not_stale() {
    require_built_stdlib();
    let dir = tempfile::tempdir().expect("create tempdir");
    write_files(
        dir.path(),
        &[(
            "loose.bt",
            "Object subclass: Loose\n  size -> Integer =>\n    @expect type\n    \
             (Erlang erlang) system_time\n",
        )],
    );

    for command in ["lint", "check", "build"] {
        beamtalk()
            .current_dir(dir.path())
            .args([command, "loose.bt"])
            .assert()
            .success()
            .stdout(contains("stale @expect").not())
            .stderr(contains("stale @expect").not());
    }
}
