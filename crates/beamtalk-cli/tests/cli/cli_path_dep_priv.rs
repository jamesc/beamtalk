// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Links in a path dependency's `priv/` (BT-6932). Building the dependency
//! copies its `priv/` into `_build/`, by the rule `beamtalk release` has: a
//! link within the package is resolved, one that leaves it is an error.
//!
//! Unix-only: creating a symbolic link on Windows needs a privilege.

#![cfg(unix)]

use crate::cli_common;
use crate::cli_escript::{manifest, run_escript, write_files};

use beamtalk_core::build_layout::BuildLayout;

use std::os::unix::fs::symlink;
use std::path::Path;
use std::process::{Command, Output};
use std::time::Duration;

/// `app` depends on `lib` by path. `Cli main:` prints what
/// `lib/native/lib_native.erl` reads from `lib`'s `priv/`.
fn write_project(root: &Path) {
    write_files(
        root,
        &[
            ("outside/secret.txt", "secret"),
            ("lib/beamtalk.toml", &manifest("lib", "")),
            (
                "lib/src/Lib.bt",
                "Object subclass: Lib\n\n  \
                 class read: name :: String -> String => (Erlang lib_native) read: name\n",
            ),
            (
                "lib/native/lib_native.erl",
                "-module(lib_native).\n-export([read/1]).\n\
                 -spec read(binary()) -> binary().\n\
                 read(Name) ->\n    \
                 case file:read_file(filename:join(code:priv_dir(lib), Name)) of\n        \
                 {ok, Bin} -> Bin;\n        \
                 {error, Reason} -> atom_to_binary(Reason)\n    end.\n",
            ),
            ("lib/assets/in.txt", "in the package"),
            ("lib/priv/real.txt", "real"),
            (
                "app/beamtalk.toml",
                &manifest(
                    "app",
                    "[application]\nsupervisor = \"AppSup\"\n\n\
                     [dependencies]\nlib = { path = \"../lib\" }\n",
                ),
            ),
            (
                "app/src/AppSup.bt",
                "Supervisor subclass: AppSup\n\n  childSpecs => #()\n",
            ),
            (
                "app/src/Cli.bt",
                "Object subclass: Cli\n\n  \
                 class main: args :: List(String) -> Nil =>\n    \
                 args do: [:name | Console printLine: (Lib read: name)]\n",
            ),
        ],
    );
}

fn output(mut cmd: Command) -> Output {
    cmd.env_remove("RUST_LOG");
    cli_common::output_within(cmd, Duration::from_secs(100)).expect("run")
}

fn beamtalk(project: &Path, args: &[&str]) -> Output {
    cli_common::require_built_stdlib();
    let mut cmd = cli_common::beamtalk_std();
    cmd.current_dir(project).args(args);
    output(cmd)
}

/// Each build refuses the link, names the dependency and the link, and copies
/// nothing from behind it. The second build has the compiled dependency already.
#[test]
fn a_link_out_of_a_path_dependencys_priv_is_an_error_bt_6932() {
    let cases = [
        ("absolute directory", "data", "ABSOLUTE"),
        ("relative directory", "data", "../../outside"),
        ("file", "data", "../../outside/secret.txt"),
        ("loop", "data", "."),
        ("dangling", "data", "missing"),
        ("priv/ itself", "", "../outside"),
        ("priv/ to the package", "", "."),
        ("priv/ to a file", "", "assets/in.txt"),
        ("priv/ to itself", "", "priv"),
        ("priv/ dangling", "", "missing"),
    ];
    for (what, link, target) in cases {
        let root = tempfile::tempdir().expect("tempdir");
        write_project(root.path());
        let mut path = root.path().join("lib/priv");
        if link.is_empty() {
            std::fs::remove_dir_all(&path).expect("remove priv/");
        } else {
            path.push(link);
        }
        let target = match target {
            "ABSOLUTE" => root.path().join("outside"),
            relative => relative.into(),
        };
        symlink(target, &path).expect("link");
        let app = root.path().join("app");

        for attempt in ["first", "second"] {
            let out = beamtalk(&app, &["build"]);
            assert!(!out.status.success(), "{what}, {attempt} build: {out:?}");
            let expected = match what {
                "loop" => "symlink loop",
                "priv/ to the package" => "whole package",
                "priv/ to a file" => "not a directory",
                "dangling" | "priv/ to itself" | "priv/ dangling" => "broken symlink",
                _ => "outside its package",
            };
            let link = path.strip_prefix(root.path()).expect("under root");
            for part in ["dependency 'lib'", expected, link.to_str().expect("UTF-8")] {
                assert!(
                    report(&out).contains(&unspaced(part)),
                    "{what}, {attempt}: no {part}: {out:?}"
                );
            }
            let copy = app.join("_build/deps/lib/priv");
            for leaked in ["secret.txt", "data", "data/secret.txt"] {
                let content = std::fs::read_to_string(copy.join(leaked)).unwrap_or_default();
                assert_ne!(content, "secret", "{what}: copied to {leaked}");
            }
        }
    }
}

/// The report on stderr without spaces and frame, as it wraps anywhere.
fn report(out: &Output) -> String {
    unspaced(&String::from_utf8_lossy(&out.stderr))
}

fn unspaced(text: &str) -> String {
    text.chars()
        .filter(|c| !c.is_whitespace() && *c != '│')
        .collect()
}

/// A dependency that built before, and is compiled again after a toolchain
/// update (here: its stamp is gone), is not taken for complete when the copy
/// of its `priv/` failed: the error stays until the link is gone.
#[test]
fn a_refused_link_fails_every_build_after_one_that_worked_bt_6932() {
    let root = tempfile::tempdir().expect("tempdir");
    write_project(root.path());
    let app = root.path().join("app");
    let out = beamtalk(&app, &["build"]);
    assert!(out.status.success(), "{out:?}");

    let link = root.path().join("lib/priv/data");
    symlink("../../outside", &link).expect("link");
    let layout = BuildLayout::new(app.to_str().expect("UTF-8"));
    std::fs::remove_file(layout.dep_stamp_path("lib")).expect("remove the stamp");
    for attempt in ["first", "second"] {
        let out = beamtalk(&app, &["build"]);
        assert!(!out.status.success(), "{attempt}: {out:?}");
        assert!(
            report(&out).contains(&unspaced("outside its package")),
            "{attempt}: {out:?}"
        );
    }

    std::fs::remove_file(&link).expect("remove the link");
    let out = beamtalk(&app, &["build"]);
    assert!(out.status.success(), "{out:?}");
    assert!(app.join("_build/deps/lib/priv/real.txt").is_file());
}

/// Links that stay in the package, `priv/` itself among them, resolve in
/// `run`, a release and an escript. An escript holds no `priv/`; it lists the
/// files instead.
#[test]
fn links_within_a_path_dependency_resolve_bt_6932() {
    let root = tempfile::tempdir().expect("tempdir");
    write_project(root.path());
    let lib = root.path().join("lib");
    std::fs::rename(lib.join("priv"), lib.join("files")).expect("rename priv/");
    symlink("files", lib.join("priv")).expect("link priv/");
    symlink("real.txt", lib.join("files/link.txt")).expect("link a file");
    symlink("../assets", lib.join("files/assets")).expect("link a directory");
    let app = root.path().join("app");
    let names = ["real.txt", "link.txt", "assets/in.txt"];
    let expected = "real\nreal\nin the package\n";

    let run = beamtalk(&app, &[&["run", "Cli", "main:"][..], &names].concat());
    assert_eq!(String::from_utf8_lossy(&run.stdout), expected, "{run:?}");

    let out = beamtalk(&app, &["release", "--no-include-erts", "--output", "dist"]);
    assert!(out.status.success(), "{out:?}");
    let mut eval = Command::new(app.join("dist/bin/app"));
    eval.args(["eval", &format!("Cli main: {}", names.join(" "))]);
    let eval = output(eval);
    assert_eq!(String::from_utf8_lossy(&eval.stdout), expected, "{eval:?}");

    let out = beamtalk(
        &app,
        &["build", "--escript", "--entry", "Cli main:", "-o", "out"],
    );
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert!(out.status.success(), "{out:?}");
    assert!(stderr.contains("assets/in.txt"), "not listed: {stderr}");
    let escript = run_escript(&app, &["real.txt"]);
    assert!(escript.status.success(), "{escript:?}");
}
