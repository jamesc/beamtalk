// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! The `.btscript` files of `stdlib/bootstrap-test` stay at zero `long-line`
//! findings (BT-6344).
//!
//! `beamtalk lint` reads `.bt` and `.erl` files only, so `just lint-long-lines`
//! cannot see these scripts. The rule itself works on text, so this test runs
//! [`long_line_diagnostics`] over each script at the default line length: the
//! same exemptions (`// =>` lines, string literals, URLs, single tokens) and
//! the same count of columns as `beamtalk lint` gives a `.bt` file. Fix a
//! finding by hand: rewrap the comment or split the expression, never exempt it.

use std::fs;
use std::path::PathBuf;

use beamtalk_core::unparse::LineLength;
use beamtalk_lint::long_line_diagnostics;

fn scripts_dir() -> PathBuf {
    PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../../stdlib/bootstrap-test")
}

/// Every `.btscript` of the directory, sorted by name.
fn scripts() -> Vec<PathBuf> {
    let mut files: Vec<PathBuf> = fs::read_dir(scripts_dir())
        .expect("stdlib/bootstrap-test is readable")
        .map(|entry| entry.expect("a directory entry").path())
        .filter(|path| path.extension().is_some_and(|ext| ext == "btscript"))
        .collect();
    files.sort();
    files
}

#[test]
fn the_bootstrap_scripts_have_no_long_line_findings() {
    let files = scripts();
    assert!(
        files.len() >= 10,
        "found only {} .btscript files: did stdlib/bootstrap-test move?",
        files.len()
    );
    let mut findings: Vec<String> = Vec::new();
    for path in &files {
        let source = fs::read_to_string(path).expect("a UTF-8 script");
        for diagnostic in long_line_diagnostics(&source, LineLength::default()) {
            let line = source[..diagnostic.span.start() as usize]
                .matches('\n')
                .count()
                + 1;
            findings.push(format!(
                "{}:{line}: {}",
                path.file_name().expect("a file name").to_string_lossy(),
                diagnostic.message
            ));
        }
    }
    assert!(
        findings.is_empty(),
        "{} long line(s) in stdlib/bootstrap-test; fix each by hand:\n{}",
        findings.len(),
        findings.join("\n")
    );
}
