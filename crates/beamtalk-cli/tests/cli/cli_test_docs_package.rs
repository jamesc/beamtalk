// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! `beamtalk test-docs --doc-comments` in a package builds it, so its `///`
//! examples can use its own classes (BT-7040).

use crate::cli_common::{beamtalk, manifest, require_built_stdlib, write_files};

use predicates::prelude::*;
use predicates::str::contains;

#[test]
fn a_package_s_examples_use_its_own_classes() {
    require_built_stdlib();
    let dir = tempfile::tempdir().expect("create tempdir");
    write_files(
        dir.path(),
        &[
            ("beamtalk.toml", &manifest("shapes", "")),
            // A dependency's checkout is not the package's to run.
            (
                "_build/deps/other/src/bad.bt",
                "/// ```beamtalk\n/// 1 // => 2\n/// ```\nObject subclass: Bad\n",
            ),
            (
                "src/square.bt",
                "/// ```beamtalk\n/// (Square side: 3) area // => 9\n/// ```\n\
                 Value subclass: Square\n  field: side = 0\n\n  area -> Integer => self.side * self.side\n",
            ),
            (
                "src/more/cube.bt",
                "/// ```beamtalk\n/// (Cube of: (Square side: 2)) volume // => 9\n/// ```\n\
                 ///\n/// <!-- btskip: needs a printer -->\n\
                 /// ```beamtalk\n/// (Cube of: (Square side: 1)) print // => _\n/// ```\n\
                 Value subclass: Cube\n  field: face = nil\n\n  \
                 class of: face => self face: face\n  volume => self.face area * self.face side\n",
            ),
        ],
    );

    beamtalk()
        .current_dir(dir.path())
        .args(["test-docs", "--doc-comments", "."])
        .assert()
        .failure()
        .stdout(contains("2 run (1 checked expressions passed), 1 not run"))
        .stderr(contains("cube.bt:2").and(contains("got:      8")))
        .stderr(contains("1 documentation problem(s)"));
}
