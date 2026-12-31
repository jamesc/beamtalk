// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Control characters in what others wrote (a package's README, a path) are
//! visible on a terminal and in messages, where they could fake or hide text
//! (BT-7501).

#![cfg(unix)]

use crate::cli_common::terminal::shown;
use crate::cli_common::{beamtalk, manifest, write_files};

/// Sets the clipboard, then hides what follows. Other scripts and emoji are no
/// control characters.
const README: &str = "# Zażółć 日本語 👩‍👩‍👧\n\x1b]52;c;ZXZpbA==\x07\x1b[8mhidden\u{9b}31m\n";

#[test]
fn a_value_on_a_terminal_shows_its_control_characters() {
    let project = tempfile::tempdir().expect("tempdir");
    write_files(
        project.path(),
        &[
            ("beamtalk.toml", &manifest("app", "")),
            ("src/Main.bt", "Object subclass: Main\n"),
            ("README.md", README),
            (
                "input.txt",
                "(Package named: \"app\") readme\n(File readAll: \"README.md\") unwrap size\n",
            ),
        ],
    );
    let text = shown(project.path(), r#""$0" repl --foreground <input.txt"#, &[]);
    assert!(text.contains("# Zażółć 日本語 👩‍👩‍👧"), "{text:?}");
    assert!(
        text.contains(r"\e]52;c;ZXZpbA==\x{7}\e[8mhidden\x{9B}31m"),
        "{text:?}"
    );
    for raw in ["\x1b]52", "\x1b[8m", "\u{9b}"] {
        assert!(!text.contains(raw), "{raw:?} in {text:?}");
    }
    // The REPL's own colours stay.
    assert!(text.contains("\x1b["), "{text:?}");
}

/// A path dependency's directory is named by the project's author.
#[test]
fn a_message_shows_the_control_characters_of_a_path() {
    let project = tempfile::tempdir().expect("tempdir");
    write_files(
        project.path(),
        &[
            (
                "beamtalk.toml",
                &manifest(
                    "app",
                    "[dependencies]\nlib = { path = \"vend/x\\u001b[31m\" }\n",
                ),
            ),
            ("src/Main.bt", "Object subclass: Main\n"),
            ("vend/x\x1b[31m/beamtalk.toml", &manifest("lib", "")),
            (
                "vend/x\x1b[31m/src/Lib.bt",
                "Object subclass: Lib\n  broken => (\n",
            ),
        ],
    );
    let output = beamtalk()
        .current_dir(project.path())
        .arg("build")
        .output()
        .expect("run beamtalk");
    let piped = String::from_utf8(output.stderr).expect("UTF-8");
    assert!(!output.status.success(), "{piped}");
    let on_terminal = shown(project.path(), r#""$0" build"#, &[]);
    for text in [piped, on_terminal] {
        assert!(text.contains(r"vend/x\e[31m"), "{text:?}");
        assert!(!text.contains("vend/x\x1b"), "{text:?}");
    }
}
