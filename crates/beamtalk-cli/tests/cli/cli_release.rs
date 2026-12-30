// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Subprocess tests for `beamtalk release` (ADR 0125 Phase 1 / BT-3570).
//!
//! Builds a release from a fixture project with a root supervisor, asserts
//! the staged tree / `.rel` / `start.boot` / `RELEASES` exist, then boots it
//! with `erl -boot … -boot_var RELEASE_DIR …` and asserts the root
//! supervisor is running and the fixture class is registered before it —
//! the BT-3569 wire check's own staging recipe, reused here in Rust instead
//! of hand-written Erlang.

use std::process::Command;

use crate::cli_common;

use cli_common::{add_reader_actor, make_releasable};
use predicates::prelude::PredicateBooleanExt;
use predicates::str::contains;

/// A releasable fixture project at a long path (see
/// [`cli_common::long_path_dir`]), so an error quoting a path under it
/// would wrap at miette's default 80 columns. Returns the guard and the root.
fn long_path_releasable_project() -> (tempfile::TempDir, std::path::PathBuf) {
    let (tmp, long) = cli_common::long_path_dir();
    let project = long.join("hello_release");
    std::fs::create_dir(&project).unwrap();
    cli_common::write_fixture_project(&project);
    make_releasable(&project);
    (tmp, project)
}

/// BT-5472 (uat `cli/release.test.ts::release --output refuses a non-empty
/// directory it did not write`): exit 1, stdout empty, the reason on stderr
/// in one piece even when the project path is long, and nothing deleted.
#[test]
fn release_output_busy_dir_is_refused_with_an_unwrapped_reason_test() {
    let (_tmp, project) = long_path_releasable_project();
    let busy = project.join("busy");
    std::fs::create_dir(&busy).unwrap();
    std::fs::write(busy.join("keep.txt"), "mine\n").unwrap();

    let out = cli_common::beamtalk()
        .current_dir(&project)
        .args(["release", "--no-include-erts", "--output", "busy"])
        .timeout(std::time::Duration::from_mins(3))
        .output()
        .unwrap();
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert_eq!(out.status.code(), Some(1), "{stderr}");
    // The quoted path's tail and the reason on one line: true only if miette
    // did not wrap it. (Not the whole path: on macOS the CLI quotes the cwd's
    // `/private/var/…` form of the tempdir's `/var/…`.)
    let quoted_tail = format!(
        "{sep}{}{sep}hello_release{sep}busy' already exists and was not written by `beamtalk release`",
        cli_common::LONG_DIR_NAME,
        sep = std::path::MAIN_SEPARATOR
    );
    assert!(
        stderr
            .lines()
            .any(|l| l.contains("'--output ") && l.contains(&quoted_tail)),
        "the path and reason must not be wrapped:\n{stderr}"
    );
    assert!(out.stdout.is_empty(), "stdout not empty");
    assert_eq!(
        std::fs::read_to_string(busy.join("keep.txt")).unwrap(),
        "mine\n"
    );
}

/// BT-5494 (uat `adversarial/path-traversal.test.ts::release --output refuses
/// ~, /, the project root and src/`): each protected `--output`, with and
/// without `--force-output`, exits 1 saying `refusing to use it` in one
/// piece, and leaves the directory untouched. `~` is a temp `HOME`, on
/// Windows too (BT-5674: the CLI resolves home as `beamtalk_env::home_dir`,
/// `HOME` first); `/` is never run here — the unit tests of
/// `is_protected_output_with` cover it.
#[test]
fn release_output_protected_dirs_are_refused_and_untouched_test() {
    let (tmp, project) = long_path_releasable_project();
    let home = tmp.path().join(cli_common::LONG_DIR_NAME).join("home");
    std::fs::create_dir(&home).unwrap();
    std::fs::write(home.join("precious.txt"), "the user's own file\n").unwrap();
    let home_before = cli_common::tree_snapshot(&home, &[]);
    let sources_before = cli_common::tree_snapshot(&project, &["_build"]);

    let targets: Vec<std::path::PathBuf> = vec![
        home.clone(),
        project.clone(),
        ".".into(),
        "src".into(),
        project.join("src"),
    ];
    // A version-manager shim for `erl` (mise, asdf, scoop) can read its
    // config from HOME, so resolve the real OTP `bin/` first and put it on
    // PATH, on every platform.
    let otp_root =
        beamtalk_process::erl::ErlCommand::probe(&beamtalk_cli::env::Env::from_process())
            .args([
                "-noshell",
                "-eval",
                "io:format(\"~s\", [code:root_dir()]), halt().",
            ])
            .output()
            .expect("run erl");
    let otp_bin = std::path::PathBuf::from(String::from_utf8(otp_root.stdout).unwrap()).join("bin");
    let path = std::env::join_paths(
        std::iter::once(otp_bin).chain(std::env::split_paths(&std::env::var_os("PATH").unwrap())),
    )
    .unwrap();
    let fake_home_env: Vec<(&str, std::ffi::OsString)> =
        vec![("HOME", home.clone().into_os_string()), ("PATH", path)];
    for target in &targets {
        for force in [&[][..], &["--force-output"][..]] {
            let out = cli_common::beamtalk()
                .current_dir(&project)
                .envs(fake_home_env.iter().cloned())
                .args(["release", "--no-include-erts", "--output"])
                .arg(target)
                .args(force)
                .timeout(std::time::Duration::from_mins(3))
                .output()
                .unwrap();
            let stderr = String::from_utf8_lossy(&out.stderr);
            let label = format!("--output {} {force:?}", target.display());
            assert_eq!(out.status.code(), Some(1), "{label}: {stderr}");
            assert!(
                // The whole sentence, from the quoted path to the refusal,
                // on one line: true only if miette did not wrap it, at any
                // path length.
                stderr.lines().any(|l| l.contains("'--output ")
                    && l.contains("refusing to use it, even with --force-output")),
                "{label}: the refusal must not be wrapped:\n{stderr}"
            );
            assert!(out.stdout.is_empty(), "{label}: stdout not empty");
            assert_eq!(
                cli_common::tree_snapshot(&home, &[]),
                home_before,
                "{label}: HOME touched"
            );
            assert_eq!(
                cli_common::tree_snapshot(&project, &["_build"]),
                sources_before,
                "{label}: project sources touched"
            );
        }
    }
}

#[test]
fn release_requires_application_supervisor() {
    // The unmodified library fixture has no [application] section.
    let project = cli_common::fixture_project();
    cli_common::beamtalk()
        .current_dir(project.path())
        .arg("release")
        .assert()
        .failure()
        .stderr(contains("requires a root supervisor"))
        .stderr(contains("beamtalk build --escript"));
}

/// BT-5071: a pre-existing `--output` that merely contains `lib/` is not a
/// previous release; it must be refused and left untouched.
#[test]
fn release_output_with_only_lib_dir_is_refused_and_untouched_test() {
    let project = cli_common::fixture_project();
    make_releasable(project.path());
    let out = project.path().join("not-a-release");
    std::fs::create_dir_all(out.join("lib")).unwrap();
    std::fs::write(out.join("sentinel.txt"), "keep me").unwrap();

    cli_common::beamtalk()
        .current_dir(project.path())
        .args(["release", "--output"])
        .arg(&out)
        .timeout(std::time::Duration::from_mins(3))
        .assert()
        .failure()
        // Not wrapped when stderr is not a terminal (BT-5119, BT-5472).
        .stderr(contains("'.beamtalk-release' marker file"))
        .stderr(contains("refusing to delete"));

    assert!(out.join("sentinel.txt").is_file(), "sentinel must survive");
    assert!(out.join("lib").is_dir());
}

/// BT-5230: another beamtalk process holding the output's lock (a live run
/// writing the same `--output` from a different project) makes a second run
/// wait *before* interrupted-run recovery, leaving the output, the parked copy
/// and the live swap journal untouched until the holder lets go.
#[test]
fn release_waits_on_held_output_lock_without_touching_output_test() {
    use fs2::FileExt;
    use std::io::{BufRead, BufReader};
    use std::process::Stdio;
    use std::time::{Duration, Instant};

    let project = cli_common::fixture_project();
    make_releasable(project.path());
    let root = project.path().join("shared");
    std::fs::create_dir_all(&root).unwrap();
    let out = root.join("rel");
    let parked = root.join("rel.beamtalk-previous");
    let journal = root.join("rel.beamtalk-swap");
    // What a live run A looks like mid-swap: previous release parked, its
    // (still empty) new output in place, `pending` journal written.
    std::fs::create_dir_all(&out).unwrap();
    std::fs::create_dir_all(&parked).unwrap();
    std::fs::write(parked.join("sentinel.txt"), "previous release").unwrap();
    let journal_text = format!(
        "beamtalk-release-swap v1\npending\n{}\nprevious-dir: yes\nprevious-tarball: no\n",
        root.join("a-0.1.0.tar.gz").display()
    );
    std::fs::write(&journal, &journal_text).unwrap();

    // Run A holds the output lock for its whole run.
    let held = std::fs::OpenOptions::new()
        .create(true)
        .write(true)
        .truncate(false)
        .open(root.join("rel.beamtalk-lock"))
        .unwrap();
    held.lock_exclusive().unwrap();

    let configured = cli_common::beamtalk();
    let mut cmd = Command::new(configured.get_program());
    for (key, val) in configured.get_envs() {
        match val {
            Some(val) => cmd.env(key, val),
            None => cmd.env_remove(key),
        };
    }
    let mut child = cmd
        .current_dir(project.path())
        .args(["release", "--output"])
        .arg(&out)
        .stdout(Stdio::null())
        .stderr(Stdio::piped())
        .spawn()
        .expect("spawn beamtalk release");
    let stderr = child.stderr.take().expect("piped stderr");
    let (tx, rx) = std::sync::mpsc::channel::<String>();
    std::thread::spawn(move || {
        for line in BufReader::new(stderr).lines().map_while(Result::ok) {
            if tx.send(line).is_err() {
                break;
            }
        }
    });

    let mut seen = Vec::new();
    let deadline = Instant::now() + Duration::from_mins(2);
    loop {
        let remaining = deadline.saturating_duration_since(Instant::now());
        if let Ok(line) = rx.recv_timeout(remaining) {
            let waiting = line.contains("waiting for another beamtalk release");
            seen.push(line);
            if waiting {
                break;
            }
        } else {
            let _ = child.kill();
            let _ = child.wait();
            panic!("release never waited on the output lock; stderr: {seen:?}");
        }
    }
    let untouched = out.is_dir()
        && std::fs::read_to_string(parked.join("sentinel.txt"))
            .ok()
            .as_deref()
            == Some("previous release")
        && std::fs::read_to_string(&journal).ok().as_deref() == Some(journal_text.as_str());
    let still_running = child.try_wait().unwrap().is_none();
    let _ = child.kill();
    let _ = child.wait();
    assert!(
        still_running,
        "release must wait for the held lock: {seen:?}"
    );
    assert!(
        untouched,
        "output, parked copy and journal must be untouched while locked"
    );
}

/// BT-5071: `--output .` (the project root) is refused even with
/// `--force-output`.
#[test]
fn release_output_project_root_is_refused_even_with_force_test() {
    let project = cli_common::fixture_project();
    make_releasable(project.path());

    cli_common::beamtalk()
        .current_dir(project.path())
        .args(["release", "--output", ".", "--force-output"])
        .timeout(std::time::Duration::from_mins(3))
        .assert()
        .failure()
        .stderr(contains("project root"));

    assert!(project.path().join("beamtalk.toml").is_file());
    assert!(project.path().join("src").is_dir());
}

#[test]
#[allow(clippy::too_many_lines)] // one straight-line assertion per staged-tree artifact
fn release_builds_staged_tree_and_boot_artifacts() {
    let project = cli_common::fixture_project();
    make_releasable(project.path());

    let output_dir = project.path().join("dist");
    cli_common::beamtalk()
        .current_dir(project.path())
        .args(["release", "--output"])
        .arg(&output_dir)
        .timeout(std::time::Duration::from_mins(3))
        .assert()
        .success()
        .stdout(contains("Built release cli_subprocess_fixture-0.1.0"));

    // Staged project app.
    let project_ebin = output_dir
        .join("lib")
        .join("cli_subprocess_fixture-0.1.0")
        .join("ebin");
    assert!(
        project_ebin.join("cli_subprocess_fixture.app").is_file(),
        "missing staged project .app in {}",
        project_ebin.display()
    );
    assert!(
        std::fs::read_dir(&project_ebin)
            .unwrap()
            .filter_map(Result::ok)
            .any(|e| e.file_name().to_string_lossy().starts_with("bt@")),
        "project ebin has no staged bt@* class beams"
    );

    // Staged runtime closure — spot-check a few apps across the closure
    // (host-provided kernel/stdlib/sasl/crypto are deliberately absent).
    let lib_dir = output_dir.join("lib");
    for app_prefix in [
        "beamtalk_runtime-",
        "beamtalk_stdlib-",
        "beamtalk_workspace-",
        "cowboy-",
        "cowlib-",
        "ranch-",
        "telemetry-",
        "telemetry_poller-",
    ] {
        assert!(
            std::fs::read_dir(&lib_dir)
                .unwrap()
                .filter_map(Result::ok)
                .any(|e| e.file_name().to_string_lossy().starts_with(app_prefix)),
            "expected a staged '{app_prefix}*' dir under {}",
            lib_dir.display()
        );
    }
    // beamtalk_compiler is excluded by default (no [release] include-compiler).
    assert!(
        !std::fs::read_dir(&lib_dir)
            .unwrap()
            .filter_map(Result::ok)
            .any(|e| e
                .file_name()
                .to_string_lossy()
                .starts_with("beamtalk_compiler-")),
        "beamtalk_compiler must be excluded by default"
    );

    // .rel / start.boot / RELEASES / sys.config / vm.args.
    let rel_dir = output_dir.join("releases").join("0.1.0");
    let rel_file = rel_dir.join("cli_subprocess_fixture.rel");
    assert!(rel_file.is_file(), "missing {}", rel_file.display());
    let rel_content = std::fs::read_to_string(&rel_file).unwrap();
    assert!(
        rel_content.contains("cli_subprocess_fixture"),
        "{rel_content}"
    );
    assert!(rel_content.contains("beamtalk_workspace"), "{rel_content}");
    assert!(rel_content.contains("kernel"), "{rel_content}");
    assert!(rel_content.contains("sasl"), "{rel_content}");

    assert!(
        rel_dir.join("start.boot").is_file(),
        "missing start.boot in {}",
        rel_dir.display()
    );
    assert!(
        output_dir.join("releases").join("RELEASES").is_file(),
        "missing releases/RELEASES"
    );
    let sys_config = rel_dir.join("sys.config");
    assert!(sys_config.is_file(), "missing sys.config");
    let sys_content = std::fs::read_to_string(&sys_config).unwrap();
    assert!(sys_content.contains("{mode, release}"), "{sys_content}");

    let vm_args = rel_dir.join("vm.args");
    assert!(vm_args.is_file(), "missing vm.args");
    let vm_content = std::fs::read_to_string(&vm_args).unwrap();
    assert!(vm_content.contains("-mode interactive"), "{vm_content}");

    // Isolate a staging-copy defect from a boot-script path-resolution
    // defect *before* attempting the full boot: the full boot's failure
    // mode (a `permanent`-type application crashing during boot script
    // execution) brings the whole node down before any `-eval` code can
    // run, so a diagnostic embedded in the boot's own `-eval` never
    // executes on this exact failure. Instead, point a throwaway `erl`
    // directly at the *staged* (post-copy) ranch ebin dir with `-pa` — no
    // boot script, no `$RELEASE_DIR` substitution involved at all — and
    // ask whether `ranch_app` is loadable from there. A failure here means
    // `stage_apps`'s copy step is not producing a loadable module (a
    // staging/build defect); a pass here means the copied files are fine
    // and the defect is specifically in how the generated boot script
    // resolves its own code paths.
    let ranch_lib_entry = std::fs::read_dir(&lib_dir)
        .unwrap()
        .filter_map(Result::ok)
        .find(|e| e.file_name().to_string_lossy().starts_with("ranch-"))
        .expect("a staged ranch-* dir must exist (checked above)");
    let ranch_staged_ebin = ranch_lib_entry.path().join("ebin");
    let ranch_load_check =
        beamtalk_process::erl::ErlCommand::probe(&beamtalk_cli::env::Env::from_process())
            .arg("-noshell")
            .arg("-noinput")
            .arg("-pa")
            .arg(&ranch_staged_ebin)
            .arg("-eval")
            .arg(
                "case code:which(ranch_app) of \
                 non_existing -> halt(1); \
                 _ -> halt(0) \
             end.",
            )
            .status()
            .expect("spawn erl to check the staged ranch module is loadable");
    assert!(
        ranch_load_check.success(),
        "staged ranch_app module is not loadable directly from the staged ebin dir {} \
         (via `-pa`, no boot script involved) — this is a staging/copy defect, not a boot-script \
         path-resolution one; check that {}'s source ebin actually contains ranch_app.beam",
        ranch_staged_ebin.display(),
        ranch_staged_ebin.display(),
    );

    // Now boot it: `erl -boot … -boot_var RELEASE_DIR …`, assert the root
    // supervisor is running and the fixture class is registered — the
    // BT-3569 wire check's own acceptance criterion, against the real
    // Rust-assembled release this time.
    let boot_path = rel_dir.join("start");
    let sys_config_noext = sys_config.with_extension("");
    let boot_eval = "timer:sleep(200), \
         Ok1 = is_pid(erlang:whereis(beamtalk_workspace_sup)), \
         Ok2 = beamtalk_class_registry:class_exists('FixtureSup'), \
         Ok3 = erlang:whereis(beamtalk_idle_monitor) =:= undefined, \
         case Ok1 andalso Ok2 andalso Ok3 of \
             true -> halt(0); \
             false -> io:format(standard_error, \"boot check failed: ~p ~p ~p~n\", [Ok1, Ok2, Ok3]), halt(1) \
         end.";

    // `assembly.rs` bakes the `RELEASE_DIR` build-time prefix into the
    // `.script`/`.boot` as a forward-slashed string (`to_forward_slash`,
    // the same Windows fix `ebin_path_list` uses) — the `-boot_var
    // RELEASE_DIR` value supplied here at boot time must be normalised the
    // same way, or `$RELEASE_DIR` substitution silently fails on Windows
    // (a native, backslash-separated value never appears as a match for
    // anything the boot script is looking to replace) and the release
    // falls back to build-time absolute paths that don't resolve, exactly
    // the `ranch_app:start/2 undef` symptom the macOS symlink-prefix bug
    // produced before `absolutize` was made consistent on both sides.
    let release_dir_for_boot_var = beamtalk_cli::path_util::to_forward_slash(
        output_dir.to_str().expect("output_dir must be UTF-8"),
    );
    let status = beamtalk_process::erl::ErlCommand::probe(&beamtalk_cli::env::Env::from_process())
        .arg("-noshell")
        .arg("-noinput")
        .arg("-boot")
        .arg(&boot_path)
        .arg("-boot_var")
        .arg("RELEASE_DIR")
        .arg(&release_dir_for_boot_var)
        .arg("-config")
        .arg(&sys_config_noext)
        .arg("-eval")
        .arg(boot_eval)
        .status()
        .expect("spawn erl to boot the release");
    if !status.success() {
        // The pre-boot `-pa` check above already confirmed the staged
        // ranch_app module is present and loadable outside the boot
        // script, so a failure here points specifically at how the
        // generated `.script` embeds/resolves its own code paths (the
        // `{path, […]}` boot instructions and their `$RELEASE_DIR`
        // substitution). Dump the actual baked-in path entries so a CI
        // failure shows the literal string this boot attempt was working
        // with, rather than requiring another guess-and-push round.
        let script_path = rel_dir.join(format!(
            "{}.script",
            rel_file
                .file_stem()
                .and_then(|s| s.to_str())
                .unwrap_or("unknown")
        ));
        let script_dump = std::fs::read_to_string(&script_path).map_or_else(
            |e| format!("(failed to read {}: {e})", script_path.display()),
            |content| {
                content
                    .lines()
                    .filter(|line| line.contains("ranch") || line.contains("RELEASE_DIR"))
                    .collect::<Vec<_>>()
                    .join("\n")
            },
        );
        panic!(
            "release failed to boot from {}\n\n\
             boot_var RELEASE_DIR was: {release_dir_for_boot_var}\n\n\
             ranch/RELEASE_DIR-related lines from {}:\n{script_dump}",
            boot_path.display(),
            script_path.display(),
        );
    }
}

/// ADR 0125 §1.3/§1.8/§2.2/§3.4 (BT-3571): the tarball, ERTS bundling,
/// `beamtalk-provenance.json`, and `shapes.json` — built with the default
/// `[release] include-erts = true`.
#[test]
#[allow(clippy::too_many_lines)] // one straight-line assertion sweep over one build's output
fn release_default_build_has_erts_tarball_provenance_and_shapes_test() {
    let project = cli_common::fixture_project();
    make_releasable(project.path());

    let output_dir = project.path().join("dist");
    cli_common::beamtalk()
        .current_dir(project.path())
        .args(["release", "--output"])
        .arg(&output_dir)
        .timeout(std::time::Duration::from_mins(3))
        .assert()
        .success()
        .stdout(contains("Built release cli_subprocess_fixture-0.1.0"))
        .stdout(contains("with ERTS"))
        .stdout(contains("runs only on"));

    // erts-<vsn>/ present on disk (include-erts default-on).
    let has_erts_dir = std::fs::read_dir(&output_dir)
        .unwrap()
        .filter_map(Result::ok)
        .any(|e| e.file_name().to_string_lossy().starts_with("erts-"));
    assert!(has_erts_dir, "expected an erts-* dir under {output_dir:?}");

    // The tarball is named `<name>-<vsn>.tar.gz` and lands next to the
    // release dir — `--output dist` makes the release dir `dist/`, so the
    // tarball lands in `dist/`'s own parent, the project root.
    let tar_path = project.path().join("cli_subprocess_fixture-0.1.0.tar.gz");
    assert!(tar_path.is_file(), "missing tarball at {tar_path:?}");
    assert!(
        std::fs::metadata(&tar_path).unwrap().len() > 0,
        "tarball must not be empty"
    );

    // It unpacks, and the unpacked tree has the same top-level shape.
    let unpack_dir = project.path().join("unpacked");
    std::fs::create_dir_all(&unpack_dir).unwrap();
    let status = Command::new("tar")
        .arg("-xzf")
        .arg(&tar_path)
        .arg("-C")
        .arg(&unpack_dir)
        .status()
        .expect("spawn tar to unpack the release tarball");
    assert!(status.success(), "tar -xzf failed for {tar_path:?}");
    assert!(
        unpack_dir.join("lib").is_dir(),
        "unpacked tarball missing lib/"
    );
    assert!(
        unpack_dir.join("releases").is_dir(),
        "unpacked tarball missing releases/"
    );
    assert!(
        std::fs::read_dir(&unpack_dir)
            .unwrap()
            .filter_map(Result::ok)
            .any(|e| e.file_name().to_string_lossy().starts_with("erts-")),
        "unpacked tarball missing erts-*/"
    );
    // ADR 0125 §2.3 (BT-3574): both manifests are appended into the
    // tarball itself (`systools:make_tar/2` does not archive them), so a
    // tarball alone is a valid `--upgrade-from` input.
    assert!(
        unpack_dir
            .join("releases")
            .join("0.1.0")
            .join("shapes.json")
            .is_file(),
        "unpacked tarball missing releases/0.1.0/shapes.json"
    );
    assert!(
        unpack_dir
            .join("releases")
            .join("0.1.0")
            .join("beamtalk-provenance.json")
            .is_file(),
        "unpacked tarball missing releases/0.1.0/beamtalk-provenance.json"
    );

    // beamtalk-provenance.json
    let rel_config_dir = output_dir.join("releases").join("0.1.0");
    let provenance_path = rel_config_dir.join("beamtalk-provenance.json");
    let provenance: serde_json::Value = serde_json::from_str(
        &std::fs::read_to_string(&provenance_path)
            .unwrap_or_else(|e| panic!("read {provenance_path:?}: {e}")),
    )
    .unwrap_or_else(|e| panic!("parse {provenance_path:?}: {e}"));
    assert_eq!(provenance["schema"], 1);
    assert_eq!(provenance["release"], "cli_subprocess_fixture");
    assert_eq!(provenance["release_version"], "0.1.0");
    assert!(provenance["beamtalk_version"].is_string());
    assert!(provenance["otp_release"].is_string());
    assert!(provenance["required_otp"]["min"].is_number());
    assert!(provenance["required_otp"]["max"].is_number());
    assert_eq!(provenance["include_erts"], true);
    assert!(provenance["erts_version"].is_string());
    assert!(provenance["platform"].is_string());
    assert!(
        provenance["apps"]
            .as_array()
            .is_some_and(|apps| !apps.is_empty()),
        "provenance apps list must be non-empty: {provenance}"
    );

    // shapes.json
    let shapes_path = rel_config_dir.join("shapes.json");
    let shapes: serde_json::Value = serde_json::from_str(
        &std::fs::read_to_string(&shapes_path)
            .unwrap_or_else(|e| panic!("read {shapes_path:?}: {e}")),
    )
    .unwrap_or_else(|e| panic!("parse {shapes_path:?}: {e}"));
    assert_eq!(shapes["schema"], 1);
    assert_eq!(shapes["release_version"], "0.1.0");
    let fixture_sup = &shapes["shapes"]["FixtureSup"];
    assert_eq!(fixture_sup["version"], 1, "shapes.json: {shapes}");
    assert!(fixture_sup["fields"].is_object());
    assert!(fixture_sup["migrations"].is_object());
}

/// ADR 0125 §1.3/§3.2: `--no-include-erts` skips the ERTS copy, and the
/// resulting release still boots on this host's own Erlang/OTP.
#[test]
fn release_no_include_erts_skips_erts_and_still_boots_test() {
    let project = cli_common::fixture_project();
    make_releasable(project.path());

    let output_dir = project.path().join("dist");
    cli_common::beamtalk()
        .current_dir(project.path())
        .args(["release", "--no-include-erts", "--output"])
        .arg(&output_dir)
        .timeout(std::time::Duration::from_mins(3))
        .assert()
        .success()
        .stdout(contains("no ERTS bundled"));

    let has_erts_dir = std::fs::read_dir(&output_dir)
        .unwrap()
        .filter_map(Result::ok)
        .any(|e| e.file_name().to_string_lossy().starts_with("erts-"));
    assert!(
        !has_erts_dir,
        "erts-* must be absent under --no-include-erts"
    );

    let rel_config_dir = output_dir.join("releases").join("0.1.0");
    let provenance: serde_json::Value = serde_json::from_str(
        &std::fs::read_to_string(rel_config_dir.join("beamtalk-provenance.json")).unwrap(),
    )
    .unwrap();
    assert_eq!(provenance["include_erts"], false);

    // Boots fine on the host's own OTP (this test host's `erl` is exactly
    // the OTP major this release was built with, catching the `$ROOT` trap
    // ADR 0125 §1.3 documents for the no-include-erts path).
    let rel_dir = output_dir.join("releases").join("0.1.0");
    let boot_path = rel_dir.join("start");
    let sys_config_noext = rel_dir.join("sys");
    let release_dir_for_boot_var =
        beamtalk_cli::path_util::to_forward_slash(output_dir.to_str().unwrap());
    let boot_eval = "timer:sleep(200), \
         Ok = is_pid(erlang:whereis(beamtalk_workspace_sup)), \
         case Ok of true -> halt(0); false -> halt(1) end.";
    let status = beamtalk_process::erl::ErlCommand::probe(&beamtalk_cli::env::Env::from_process())
        .arg("-noshell")
        .arg("-noinput")
        .arg("-boot")
        .arg(&boot_path)
        .arg("-boot_var")
        .arg("RELEASE_DIR")
        .arg(&release_dir_for_boot_var)
        .arg("-config")
        .arg(&sys_config_noext)
        .arg("-eval")
        .arg(boot_eval)
        .status()
        .expect("spawn erl to boot the --no-include-erts release");
    assert!(
        status.success(),
        "release built with --no-include-erts failed to boot"
    );
}

/// BT-7278: `BEAMTALK_EXEC_PORT_BIN` and `BEAMTALK_COMPILER_PORT_BIN` are set in
/// every node the CLI starts, so a `beamtalk release` run from one can inherit
/// another installation's binaries. The release takes its own, and does not warn
/// where its helper can be used.
#[test]
fn release_packs_its_own_binaries_test() {
    let project = cli_common::fixture_project();
    make_releasable(project.path());
    let manifest_path = project.path().join("beamtalk.toml");
    let mut manifest = std::fs::read_to_string(&manifest_path).unwrap();
    manifest.push_str("\n[release]\ninclude-compiler = true\n");
    std::fs::write(&manifest_path, manifest).unwrap();
    let port_name = beamtalk_cli::compiler_port::compiler_port_file_name();
    let own_port = cli_common::beamtalk_binary().with_file_name(&port_name);
    let other_port = project.path().join(&port_name);
    std::fs::write(&other_port, "another installation's").unwrap();
    let other = project.path().join("other-exec");
    std::fs::write(&other, "another installation's").unwrap();

    let output_dir = project.path().join("dist");
    cli_common::beamtalk()
        .current_dir(project.path())
        .env("BEAMTALK_EXEC_PORT_BIN", &other)
        .env("BEAMTALK_COMPILER_PORT_BIN", &other_port)
        .args(["release", "--no-include-erts", "--output"])
        .arg(&output_dir)
        .timeout(std::time::Duration::from_mins(3))
        .assert()
        .success()
        .stderr(contains("different platforms").not());

    let provenance: serde_json::Value = serde_json::from_str(
        &std::fs::read_to_string(output_dir.join("releases/0.1.0/beamtalk-provenance.json"))
            .unwrap(),
    )
    .unwrap();
    let packed = output_dir.join(provenance["exec_helper"].as_str().expect("exec_helper"));
    let own = cli_common::beamtalk_binary().with_file_name(packed.file_name().unwrap());
    for (packed, own) in [
        (packed, own),
        (output_dir.join("bin").join(&port_name), own_port),
    ] {
        assert!(
            std::fs::read(&packed).unwrap() == std::fs::read(&own).unwrap(),
            "{} is not {}",
            packed.display(),
            own.display()
        );
    }
}

/// ADR 0125 §1.3/§3.3: `strip-beams = true` drops `debug_info` from staged
/// beams but leaves `__beamtalk_meta/0` callable.
#[test]
fn release_strip_beams_removes_debug_info_but_keeps_meta_test() {
    let project = cli_common::fixture_project();
    make_releasable(project.path());
    let manifest_path = project.path().join("beamtalk.toml");
    let mut manifest = std::fs::read_to_string(&manifest_path).unwrap();
    manifest.push_str("\n[release]\nstrip-beams = true\n");
    std::fs::write(&manifest_path, manifest).unwrap();

    let output_dir = project.path().join("dist");
    cli_common::beamtalk()
        .current_dir(project.path())
        .args(["release", "--output"])
        .arg(&output_dir)
        .timeout(std::time::Duration::from_mins(3))
        .assert()
        .success();

    let ebin_dir = output_dir
        .join("lib")
        .join("cli_subprocess_fixture-0.1.0")
        .join("ebin");
    let fixture_sup_beam = std::fs::read_dir(&ebin_dir)
        .unwrap()
        .filter_map(Result::ok)
        .map(|e| e.path())
        .find(|p| {
            p.file_name()
                .and_then(|n| n.to_str())
                // `.beam` only — a staged ebin can also hold this module's
                // own `.core` (kept out of a release by `stage_one_app`'s
                // filter, but this must not silently pass if that filter
                // regresses) which would otherwise match the same prefix.
                .is_some_and(|n| {
                    n.starts_with("bt@")
                        && n.contains("fixture_sup")
                        && std::path::Path::new(n)
                            .extension()
                            .is_some_and(|ext| ext.eq_ignore_ascii_case("beam"))
                })
        })
        .unwrap_or_else(|| panic!("no bt@*fixture_sup*.beam found under {ebin_dir:?}"));

    // Checked purely via `beam_lib` (no `code:load_abs`/`-on_load`): loading
    // this module for real needs the runtime's ETS tables
    // (`register_class/0`'s on_load hook), which this throwaway `erl`
    // process never starts — exactly the scenario `beam_lib:chunks/2`
    // exists to read a `.beam`'s static structure without executing it.
    let check = format!(
        "case beam_lib:chunks(\"{beam}\", [debug_info]) of \
             {{error, beam_lib, {{missing_chunk, _, _}}}} -> ok; \
             {{ok, {{_, [{{debug_info, none}}]}}}} -> ok; \
             Other -> io:format(standard_error, \"unexpected debug_info: ~p~n\", [Other]), halt(1) \
         end, \
         {{ok, {{_, [{{exports, Exports}}]}}}} = beam_lib:chunks(\"{beam}\", [exports]), \
         case lists:member({{'__beamtalk_meta', 0}}, Exports) of \
             true -> ok; \
             false -> \
                 io:format(standard_error, \"__beamtalk_meta/0 missing: ~p~n\", [Exports]), \
                 halt(1) \
         end, \
         halt(0).",
        beam = fixture_sup_beam.to_str().unwrap().replace('\\', "/"),
    );
    let status = beamtalk_process::erl::ErlCommand::probe(&beamtalk_cli::env::Env::from_process())
        .arg("-noshell")
        .arg("-noinput")
        .arg("-eval")
        .arg(&check)
        .status()
        .expect("spawn erl to check the stripped beam");
    assert!(status.success(), "stripped beam check failed");
}

// ─── Launcher (bin/<name> / bin/<name>.cmd) — ADR 0125 §1.6/§1.7, BT-3573 ──

/// Kills and reaps a spawned `bin/<name> foreground` child on drop, so a
/// test's early `panic!`/`assert!` before its explicit `stop` sequence
/// cannot leave a zombie process behind (`clippy::zombie_processes`).
pub(crate) struct ForegroundGuard(std::process::Child);
impl Drop for ForegroundGuard {
    fn drop(&mut self) {
        let _ = self.0.kill();
        let _ = self.0.wait();
    }
}

/// Add a `Smoke` class with a unary entry method (`class run => 21 + 21`,
/// the exact pattern `cli_run.rs`'s script-mode test already uses) — the
/// launcher's `eval`/`rpc` verbs dispatch `Smoke run` against it.
fn add_smoke_class(project: &std::path::Path) {
    std::fs::write(
        project.join("src/Smoke.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         Object subclass: Smoke\n\
         \n\
         \x20\x20class run => 21 + 21\n\
         \n\
         \x20\x20class greeting => \"hello\"\n",
    )
    .expect("write src/Smoke.bt");
    // BT-5377: an actor for `rpc "Ticker spawn"` to print.
    std::fs::write(
        project.join("src/Ticker.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         Actor subclass: Ticker\n\
         \n\
         \x20\x20tick => 1\n",
    )
    .expect("write src/Ticker.bt");
}

/// Add an `Exiter` class whose `run` entry calls `Program exit: 3` — used to
/// verify `eval`'s exit-code adoption (ADR 0125 §1.7: `eval` sets
/// `node_owning = true`, so `Program exit: N` halts that throwaway VM with
/// `N` directly, the same contract the escript boot module uses).
fn add_exiter_class(project: &std::path::Path) {
    std::fs::write(
        project.join("src/Exiter.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         Object subclass: Exiter\n\
         \n\
         \x20\x20class run => Program exit: 3\n",
    )
    .expect("write src/Exiter.bt");
}

/// ADR 0125 §1.7: `eval`'s throwaway VM sets `node_owning = true`, so a
/// `Program exit: N` inside the dispatched entry halts that VM directly
/// with `N` — the launcher adopts it as its own exit code.
#[test]
fn release_launcher_eval_adopts_program_exit_code_test() {
    let project = cli_common::fixture_project();
    let output_dir = project.path().join("dist");
    make_releasable(project.path());
    add_exiter_class(project.path());
    cli_common::add_log_main_class(project.path());
    cli_common::add_many_lines_class(project.path());
    add_path_class(project.path());
    cli_common::beamtalk()
        .current_dir(project.path())
        .args(["release", "--output"])
        .arg(&output_dir)
        .timeout(std::time::Duration::from_mins(3))
        .assert()
        .success();

    let out = isolated_launcher(&output_dir, "cli_subprocess_fixture", "l1")
        .args(["eval", "Exiter run"])
        .output()
        .expect("spawn bin/<name> eval");
    assert_eq!(
        out.status.code(),
        Some(3),
        "expected `Program exit: 3` to become the launcher's exit code; \
         stdout={} stderr={}",
        String::from_utf8_lossy(&out.stdout),
        String::from_utf8_lossy(&out.stderr)
    );

    // BT-6934: the throwaway VM's log is stderr, as under `beamtalk run`.
    let logged = isolated_launcher(&output_dir, "cli_subprocess_fixture", "l1log")
        .args(["eval", "LogMain go"])
        .output()
        .expect("spawn bin/<name> eval");
    cli_common::assert_log_main_output(&logged);

    // BT-7140
    let many = isolated_launcher(&output_dir, "cli_subprocess_fixture", "l1many")
        .args(["eval", "ManyLines go"])
        .output()
        .expect("spawn bin/<name> eval");
    cli_common::assert_many_lines(&many);

    // BT-7004: with no stdin the entry reads end of input, and what it prints
    // after that is not lost.
    let after_a_read = isolated_launcher(&output_dir, "cli_subprocess_fixture", "l1read")
        .args(["eval", "LogMain goAfterALine"])
        .stdin(std::process::Stdio::null())
        .output()
        .expect("spawn bin/<name> eval");
    let printed = String::from_utf8_lossy(&after_a_read.stdout);
    let stderr = String::from_utf8_lossy(&after_a_read.stderr);
    assert_eq!(
        printed.lines().collect::<Vec<_>>(),
        ["done"; 20],
        "stderr:\n{stderr}"
    );
    assert_eq!(after_a_read.status.code(), Some(3), "stderr:\n{stderr}");

    // BT-6954: and so do a debug target's events.
    let traced = isolated_launcher(&output_dir, "cli_subprocess_fixture", "l1trace")
        .args(["eval", "LogMain goTraced"])
        .output()
        .expect("spawn bin/<name> eval");
    cli_common::assert_log_main_traced(&traced);

    assert_started_program_finds_the_installed_erl(&output_dir);
}

/// Add a `PathMain` class whose `go` starts a program that looks up `erl`, first
/// with the inherited `PATH` and then with `System originalPath`.
fn add_path_class(project: &std::path::Path) {
    std::fs::write(
        project.join("src/PathMain.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         /// Which `erl` a started program finds (BT-7460).\n\
         Object subclass: PathMain\n\
         \x20\x20/// Print it for both, and the variable the start script used.\n\
         \x20\x20class go =>\n\
         \x20\x20\x20\x20Console printLine: \"inherited: \" ++ (self erlWith: #{})\n\
         \x20\x20\x20\x20Console printLine: \"original: \" ++ (self erlWith: #{\"PATH\" => System originalPath})\n\
         \x20\x20\x20\x20Console printLine: \"variable: \" ++ (System getEnv: \"BEAMTALK_ORIG_PATH\") printString\n\
         \n\
         \x20\x20/// The first `erl` a program with this environment finds.\n\
         \x20\x20class erlWith: env :: Dictionary -> String =>\n\
         \x20\x20\x20\x20windows := System osFamily =:= \"win32\"\n\
         \x20\x20\x20\x20program := windows ifTrue: [\"where.exe\"] ifFalse: [\"sh\"]\n\
         \x20\x20\x20\x20args := windows ifTrue: [#(\"erl.exe\")] ifFalse: [#(\"-c\", \"command -v erl\")]\n\
         \x20\x20\x20\x20lookup := (Subprocess open: program args: args env: env dir: \".\") unwrap\n\
         \x20\x20\x20\x20lookup readLine ifNil: [\"none\"]\n",
    )
    .expect("write src/PathMain.bt");
}

/// BT-7460: a program that a release starts finds the release's own `erl` first,
/// and with `System originalPath` the one that was first on `PATH` before. The
/// start script's variable does not reach the program.
fn assert_started_program_finds_the_installed_erl(output_dir: &std::path::Path) {
    let installed = tempfile::tempdir().expect("tempdir");
    let erl = installed
        .path()
        .join(if cfg!(windows) { "erl.exe" } else { "erl" });
    std::fs::write(&erl, "").expect("write a stand-in erl");
    #[cfg(unix)]
    {
        use std::os::unix::fs::PermissionsExt;
        std::fs::set_permissions(&erl, std::fs::Permissions::from_mode(0o755)).unwrap();
    }
    let inherited = std::env::var_os("PATH").expect("PATH");
    let path = std::env::join_paths(
        std::iter::once(installed.path().to_path_buf()).chain(std::env::split_paths(&inherited)),
    )
    .unwrap();

    let out = isolated_launcher(output_dir, "cli_subprocess_fixture", "l1path")
        .args(["eval", "PathMain go"])
        .env("PATH", path)
        .output()
        .expect("spawn bin/<name> eval");
    let stdout = String::from_utf8_lossy(&out.stdout);
    let context = format!("{stdout}{}", String::from_utf8_lossy(&out.stderr));
    let line = |label: &str| {
        stdout
            .lines()
            .find_map(|l| l.strip_prefix(label))
            .unwrap_or_else(|| panic!("no `{label}` in:\n{context}"))
    };
    assert!(line("inherited: ").contains("erts-"), "{context}");
    // From the directory's unique name on: Windows can print `RUNNER~1` in the
    // path above it as `runneradmin`.
    let found =
        std::path::Path::new(installed.path().file_name().unwrap()).join(erl.file_name().unwrap());
    assert!(
        line("original: ").contains(found.to_str().unwrap()),
        "expected {}:\n{context}",
        erl.display()
    );
    assert_eq!(line("variable: "), "nil", "{context}");
}

/// BT-5783: the tarball is the same release as the directory. An operator
/// copies `<name>-<vsn>.tar.gz` to a server and unpacks it; before the fix it
/// held only `erts-*/`, `lib/` and `releases/` (what `systools:make_tar/2`
/// archives) — no `bin/<name>` launcher, no `vm.args` — so the unpacked
/// release could not be started.
#[test]
fn release_tarball_unpacks_to_the_whole_startable_release_test() {
    let project = cli_common::fixture_project();
    let output_dir = project.path().join("dist");
    make_releasable(project.path());
    add_exiter_class(project.path());
    add_starter_class(project.path());
    cli_common::beamtalk()
        .current_dir(project.path())
        .args(["release", "--output"])
        .arg(&output_dir)
        .timeout(std::time::Duration::from_mins(3))
        .assert()
        .success();

    // A fresh directory well away from the build, as on a server.
    let server = tempfile::tempdir().expect("tempdir");
    let unpacked = server.path().join("app");
    std::fs::create_dir_all(&unpacked).unwrap();
    let tarball = project.path().join("cli_subprocess_fixture-0.1.0.tar.gz");
    tar::Archive::new(flate2::read::GzDecoder::new(
        std::fs::File::open(&tarball).expect("release tarball"),
    ))
    .unpack(&unpacked)
    .expect("unpack the release tarball");

    for wanted in [
        "bin/cli_subprocess_fixture",
        "bin/cli_subprocess_fixture.cmd",
        "releases/0.1.0/vm.args",
    ] {
        assert!(
            unpacked.join(wanted).is_file(),
            "the unpacked tarball has no {wanted}"
        );
    }
    // Every file of the release directory is in the tarball, except the two
    // that describe the build host's directory: `RELEASES` (absolute lib
    // paths under it) and the output marker.
    let host_only = [
        std::path::Path::new("releases").join("RELEASES"),
        std::path::PathBuf::from(".beamtalk-release"),
    ];
    for f in &host_only {
        assert!(
            !unpacked.join(f).exists(),
            "{f:?} must not be in the tarball"
        );
    }
    let missing: Vec<std::path::PathBuf> = walk_files(&output_dir)
        .into_iter()
        .filter(|rel| !host_only.contains(rel) && !unpacked.join(rel).is_file())
        .collect();
    assert!(
        missing.is_empty(),
        "files of {output_dir:?} not in the tarball: {missing:#?}"
    );

    // And the unpacked launcher boots the release.
    let out = isolated_launcher(&unpacked, "cli_subprocess_fixture", "t5783")
        .args(["eval", "Exiter run"])
        .output()
        .expect("spawn the unpacked bin/<name> eval");
    assert_eq!(
        out.status.code(),
        Some(3),
        "eval from the unpacked tarball: stdout={} stderr={}",
        String::from_utf8_lossy(&out.stdout),
        String::from_utf8_lossy(&out.stderr)
    );
    assert_unpacked_release_starts_a_program(&unpacked);
}

/// Add a `Starter` entry class that starts the program `$BT7278_PROGRAM` with
/// `--version` and prints its first line, or why it did not start.
fn add_starter_class(project: &std::path::Path) {
    std::fs::write(
        project.join("src/Starter.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         /// Starts a program through `beamtalk-exec` (BT-7278).\n\
         Object subclass: Starter\n\
         \x20\x20/// Print the program's first line.\n\
         \x20\x20class go =>\n\
         \x20\x20\x20\x20program := System getEnv: \"BT7278_PROGRAM\"\n\
         \x20\x20\x20\x20result := Subprocess open: program args: #(\"--version\")\n\
         \x20\x20\x20\x20result isOk\n\
         \x20\x20\x20\x20\x20\x20ifTrue: [Console printLine: \"started: \" ++ result unwrap readLine printString]\n\
         \x20\x20\x20\x20\x20\x20ifFalse: [Console printLine: \"failed: \" ++ result error message]\n",
    )
    .expect("write src/Starter.bt");
}

/// BT-7278: a release holds `beamtalk-exec`, so it starts programs where there
/// is no Beamtalk: none on `PATH`, none above the directory (no Cargo project
/// root in a temp dir), and `BEAMTALK_EXEC_PORT_BIN` names a file that is no
/// helper, which the release's own comes before. Without its own helper it
/// says what is missing, and for one of another platform it names both.
fn assert_unpacked_release_starts_a_program(unpacked: &std::path::Path) {
    let provenance: serde_json::Value = serde_json::from_str(
        &std::fs::read_to_string(unpacked.join("releases/0.1.0/beamtalk-provenance.json")).unwrap(),
    )
    .unwrap();
    let helper = unpacked.join(provenance["exec_helper"].as_str().expect("exec_helper"));
    assert!(helper.is_file(), "no helper at {}", helper.display());

    // The directories of the system only.
    let path = if cfg!(windows) {
        let root = std::env::var_os("SystemRoot").expect("SystemRoot");
        std::env::join_paths([std::path::Path::new(&root).join("System32"), root.into()]).unwrap()
    } else {
        std::ffi::OsString::from("/usr/bin:/bin")
    };
    let helper_name = helper.file_name().unwrap();
    let on_path = std::env::split_paths(&path).any(|dir| dir.join(helper_name).is_file());
    let start = |exec_bin: Option<&std::path::Path>| {
        let mut cmd = isolated_launcher(unpacked, "cli_subprocess_fixture", "t7278");
        cmd.current_dir(unpacked)
            .env("PATH", &path)
            .env("BT7278_PROGRAM", cli_common::beamtalk_binary())
            .env_remove("BEAMTALK_EXEC_PORT_BIN");
        if let Some(bin) = exec_bin {
            cmd.env("BEAMTALK_EXEC_PORT_BIN", bin);
        }
        let out = cmd
            .args(["eval", "Starter go"])
            .output()
            .expect("spawn the unpacked bin/<name> eval");
        format!(
            "{}{}",
            String::from_utf8_lossy(&out.stdout),
            String::from_utf8_lossy(&out.stderr)
        )
    };

    let no_helper = unpacked.join("releases/0.1.0/vm.args");
    let printed = start(Some(&no_helper));
    assert!(printed.contains("started: \"beamtalk"), "{printed}");

    // A machine that has a helper on the system's own `PATH` starts it below.
    if on_path {
        return;
    }
    let platform_dir = helper.parent().unwrap();
    let foreign = platform_dir.with_file_name("plan9-mips");
    std::fs::rename(platform_dir, &foreign).unwrap();
    let printed = start(None);
    assert!(
        printed
            .contains("the 'beamtalk-exec' in this release is for plan9-mips, and this machine is")
            && printed.contains(std::env::consts::OS),
        "{printed}"
    );

    std::fs::remove_dir_all(foreign.parent().unwrap()).unwrap();
    let printed = start(None);
    assert!(
        printed.contains("its helper 'beamtalk-exec' was not found"),
        "{printed}"
    );
}

/// Every regular file under `root`, relative to it.
fn walk_files(root: &std::path::Path) -> Vec<std::path::PathBuf> {
    let mut files = Vec::new();
    let mut pending = vec![root.to_path_buf()];
    while let Some(dir) = pending.pop() {
        for entry in std::fs::read_dir(&dir).unwrap().filter_map(Result::ok) {
            let path = entry.path();
            if entry.file_type().unwrap().is_dir() {
                pending.push(path);
            } else {
                files.push(path.strip_prefix(root).unwrap().to_path_buf());
            }
        }
    }
    files
}

/// Add a `Quitter` actor and a `Trigger` entry class (BT-3634): `Trigger
/// exitFromActor` makes the actor call `Program exit: 3`; `Trigger haltNode`
/// makes it call `System halt: 4`.
fn add_quitter_classes(project: &std::path::Path) {
    std::fs::write(
        project.join("src/Quitter.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         Actor subclass: Quitter\n\
         \n\
         \x20\x20quit => Program exit: 3\n\
         \x20\x20halt => System halt: 4\n",
    )
    .expect("write src/Quitter.bt");
    std::fs::write(
        project.join("src/Trigger.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         Object subclass: Trigger\n\
         \n\
         \x20\x20class exitFromActor => Quitter spawn quit\n\
         \x20\x20class haltNode => Quitter spawn halt\n",
    )
    .expect("write src/Trigger.bt");
}

/// BT-3634 (ADR 0125 §1.7, ADR 0099 §3 amendment): in a release booted with
/// `foreground`, the program owns the node. An actor's `Program exit: 3`
/// stops the node gracefully with status 3 (instead of restarting the actor),
/// and `System halt: 4` halts it with status 4.
///
/// BT-7008: an actor of it that reads stdin gets end of input, and what the
/// program prints and logs afterwards arrives.
#[test]
fn release_foreground_actor_program_exit_and_system_halt_test() {
    let project = cli_common::fixture_project();
    let output_dir = project.path().join("dist");
    make_releasable(project.path());
    add_quitter_classes(project.path());
    add_reader_actor(project.path());
    cli_common::beamtalk()
        .current_dir(project.path())
        .args(["release", "--output"])
        .arg(&output_dir)
        .timeout(std::time::Duration::from_mins(3))
        .assert()
        .success();

    let name = "cli_subprocess_fixture";
    let cookie = format!("bt3634_test_cookie_{}", std::process::id());
    for (entry, expected_status, tag) in [
        ("Trigger exitFromActor", 3, "exit"),
        ("Trigger haltNode", 4, "halt"),
    ] {
        let node = format!("bt3634_{tag}_{}", std::process::id());
        let mut foreground = spawn_foreground_and_wait_for_ping(&output_dir, name, &node, &cookie);
        // The rpc client sees the node go away mid-call; only the foreground
        // node's own exit status is the contract here.
        let rpc = launcher_command(&output_dir, name)
            .args(["rpc", entry])
            .env("RELEASE_NODE", &node)
            .env("RELEASE_COOKIE", &cookie)
            .output()
            .expect("spawn bin/<name> rpc");

        let deadline = std::time::Instant::now() + std::time::Duration::from_mins(1);
        let mut status = None;
        while std::time::Instant::now() < deadline {
            if let Ok(Some(st)) = foreground.0.try_wait() {
                status = Some(st);
                break;
            }
            std::thread::sleep(std::time::Duration::from_millis(300));
        }
        let status = status.unwrap_or_else(|| {
            panic!(
                "`{entry}` did not stop the node; rpc stdout={} stderr={}",
                String::from_utf8_lossy(&rpc.stdout),
                String::from_utf8_lossy(&rpc.stderr)
            )
        });
        assert_eq!(
            status.code(),
            Some(expected_status),
            "`{entry}` should end the foreground node with status {expected_status}"
        );
        let mut stdout = String::new();
        std::io::Read::read_to_string(
            &mut foreground.0.stdout.take().expect("piped stdout"),
            &mut stdout,
        )
        .expect("read the node's stdout");
        for printed in ["line nil", "rest \"\"", "logged after the read"] {
            assert!(stdout.contains(printed), "no `{printed}` in:\n{stdout}");
        }
    }
}

/// BT-7406: `Program exit: N` while the service starts ends a release's node with `N`,
/// wherever it is sent. A root `initialize` that raises ends it with 1.
#[test]
fn release_foreground_program_exit_during_the_start_bt_7406() {
    let project = crate::cli_run::startup_failure_fixture_project();
    let output_dir = project.path().join("dist");
    cli_common::beamtalk()
        .current_dir(project.path())
        .args(["release", "--output"])
        .arg(&output_dir)
        .timeout(std::time::Duration::from_mins(3))
        .assert()
        .success();

    let name = "cli_subprocess_fixture";
    for (mode, status) in [
        ("exit", 3),
        ("exit0", 0),
        ("child exit", 6),
        ("nested exit", 6),
        // Sent while the root's `initialize` hangs, by an actor that the start doesn't wait for.
        ("step exit", 6),
        ("initialize exit", 7),
        // An actor spawned by a message that the root's `initialize` waits for.
        ("message exit", 6),
        ("initialize crash", 1),
    ] {
        let mut foreground = launcher_command(&output_dir, name);
        foreground
            .current_dir(project.path())
            .arg("foreground")
            .env("RELEASE_NODE", format!("bt7406_{}", std::process::id()))
            .env("RELEASE_COOKIE", "bt7406")
            .env("BOOT_MODE", mode);
        let output = cli_common::output_within(foreground, std::time::Duration::from_mins(1))
            .unwrap_or_else(|e| panic!("`{mode}` did not end the node: {e}"));
        let text = format!(
            "{}{}",
            String::from_utf8_lossy(&output.stdout),
            String::from_utf8_lossy(&output.stderr)
        );
        assert_eq!(output.status.code(), Some(status), "`{mode}`:\n{text}");
        assert_eq!(
            text.contains("BOOT_WIRING is broken"),
            mode == "initialize crash",
            "`{mode}`:\n{text}"
        );
        crate::cli_run::assert_boot_first_terminated(project.path(), mode);
        // The program asked for its end, so nothing reports a crash.
        assert!(
            status == 1
                || !(text.contains("CRASH REPORT") || text.contains("beamtalk_script_exit")),
            "`{mode}`:\n{text}"
        );
    }
    let initialized = project.path().join("initialized.txt");
    assert!(!initialized.exists(), "a start that failed ran on");
}

/// The launcher script to run on this platform: `bin/<name>` (POSIX `sh`,
/// directly executable) on Unix, `bin/<name>.cmd` on Windows.
#[cfg(unix)]
fn launcher_command(release_dir: &std::path::Path, name: &str) -> Command {
    Command::new(release_dir.join("bin").join(name))
}

#[cfg(windows)]
fn launcher_command(release_dir: &std::path::Path, name: &str) -> Command {
    Command::new(release_dir.join("bin").join(format!("{name}.cmd")))
}

/// `launcher_command` with a distinct `RELEASE_NODE` per call site. Every
/// fixture release shares the package name `cli_subprocess_fixture`, which is
/// also the launcher's default node name, so release tests that run `eval` /
/// `ping` / `version` under Rust's parallel test execution collided on that
/// name ("name ... seems to be in use by another Erlang node"; intermittent
/// on Windows CI, BT-3659). `tag` must differ per call site.
fn isolated_launcher(release_dir: &std::path::Path, name: &str, tag: &str) -> Command {
    let mut cmd = launcher_command(release_dir, name);
    cmd.env(
        "RELEASE_NODE",
        format!("bt3659_{tag}_{}", std::process::id()),
    );
    cmd
}

/// Build a releasable fixture (with `Smoke`) at `output_dir`, returning it.
fn build_release_fixture(project: &std::path::Path, output_dir: &std::path::Path) {
    make_releasable(project);
    add_smoke_class(project);
    cli_common::add_log_main_class(project);
    cli_common::beamtalk()
        .current_dir(project)
        .args(["release", "--output"])
        .arg(output_dir)
        .timeout(std::time::Duration::from_mins(3))
        .assert()
        .success();
}

/// Spawns `bin/<name> foreground` and polls `ping` until the node is live,
/// panicking with captured stdout/stderr on an early exit or a timeout — the
/// boot-and-wait sequence every launcher lifecycle test needs (BT-3573's
/// default-ERTS lifecycle test and BT-3619's `--no-include-erts` counterpart
/// both spawn the same node and wait for the same signal; only the release
/// build that produced `output_dir` differs between them).
///
/// `node` becomes this instance's `RELEASE_NODE` (`launcher.sh`'s
/// `node_sname()` falls back to the release name otherwise) — every caller
/// that spawns a fixture release under this name must pass a distinct
/// `node`, since `fixture_project()` hardcodes the same package name for
/// every test and Rust's default parallel test execution can run two such
/// foregrounds at once; without distinct `-sname`s they'd race to register
/// the same name with the host's shared epmd and one would never come up.
fn spawn_foreground_and_wait_for_ping(
    output_dir: &std::path::Path,
    name: &str,
    node: &str,
    cookie: &str,
) -> ForegroundGuard {
    spawn_foreground_and_wait_for_ping_with_env(output_dir, name, node, cookie, &[])
}

/// [`spawn_foreground_and_wait_for_ping`] with `env` added to the
/// `foreground` and every `ping` (the `RELEASE_DISTRIBUTION=tls` settings,
/// BT-5233).
pub(crate) fn spawn_foreground_and_wait_for_ping_with_env(
    output_dir: &std::path::Path,
    name: &str,
    node: &str,
    cookie: &str,
    env: &[(&str, &std::ffi::OsStr)],
) -> ForegroundGuard {
    spawn_foreground_and_wait_for_ping_in(output_dir, name, node, cookie, env, None)
}

/// [`spawn_foreground_and_wait_for_ping_with_env`] with the `foreground` and
/// every `ping` run from `cwd` when given (BT-5381: an operator, and uat,
/// run the launcher from inside the release directory).
fn spawn_foreground_and_wait_for_ping_in(
    output_dir: &std::path::Path,
    name: &str,
    node: &str,
    cookie: &str,
    env: &[(&str, &std::ffi::OsStr)],
    cwd: Option<&std::path::Path>,
) -> ForegroundGuard {
    let launcher = || {
        let mut cmd = launcher_command(output_dir, name);
        if let Some(cwd) = cwd {
            cmd.current_dir(cwd);
        }
        cmd
    };
    let child = launcher()
        .arg("foreground")
        .envs(env.iter().copied())
        .env("RELEASE_NODE", node)
        .env("RELEASE_COOKIE", cookie)
        .stdout(std::process::Stdio::piped())
        .stderr(std::process::Stdio::piped())
        .spawn()
        .expect("spawn bin/<name> foreground");
    // Guarantees `wait()` runs on every exit path (including an early
    // `panic!`/`assert!` below) — an unreaped child a test process spawned
    // is exactly the zombie-process hazard `clippy::zombie_processes` warns
    // about, and callers have several early-return branches before their
    // explicit `stop`-then-`wait()` sequence reaps it in the ordinary case.
    let mut foreground = ForegroundGuard(child);

    // Poll `ping` until the node is live (or the child exited early, which
    // is itself a failure worth surfacing directly rather than timing out).
    // 60s, not a shorter window: cheap insurance against a slow CI boot
    // under contention.
    let deadline = std::time::Instant::now() + std::time::Duration::from_mins(1);
    let mut pinged = false;
    let mut last_ping_output: Option<std::process::Output> = None;
    while std::time::Instant::now() < deadline {
        if let Ok(Some(status)) = foreground.0.try_wait() {
            let mut stdout = String::new();
            let mut stderr = String::new();
            if let Some(mut out) = foreground.0.stdout.take() {
                let _ = std::io::Read::read_to_string(&mut out, &mut stdout);
            }
            if let Some(mut err) = foreground.0.stderr.take() {
                let _ = std::io::Read::read_to_string(&mut err, &mut stderr);
            }
            panic!(
                "bin/<name> foreground exited early: {status:?}\nstdout={stdout}\nstderr={stderr}"
            );
        }
        let ping = launcher()
            .arg("ping")
            .envs(env.iter().copied())
            .env("RELEASE_NODE", node)
            .env("RELEASE_COOKIE", cookie)
            .output()
            .expect("spawn bin/<name> ping");
        if ping.status.success() {
            pinged = true;
            break;
        }
        last_ping_output = Some(ping);
        std::thread::sleep(std::time::Duration::from_millis(300));
    }
    if !pinged {
        // Kill the still-running foreground node first so its pipes close
        // and whatever it already wrote (a distribution/boot error, if any)
        // can be read back in full, instead of guessing blind at a second
        // CI-only failure mode.
        let _ = foreground.0.kill();
        let _ = foreground.0.wait();
        let mut fg_stdout = String::new();
        let mut fg_stderr = String::new();
        if let Some(mut out) = foreground.0.stdout.take() {
            let _ = std::io::Read::read_to_string(&mut out, &mut fg_stdout);
        }
        if let Some(mut err) = foreground.0.stderr.take() {
            let _ = std::io::Read::read_to_string(&mut err, &mut fg_stderr);
        }
        panic!(
            "node never came up in time for `ping` to succeed; \
             cookie={cookie:?}; last ping attempt: {last_ping_output:?}; \
             foreground stdout so far={fg_stdout:?}; \
             foreground stderr so far={fg_stderr:?}"
        );
    }
    // BT-5126: `ping` only succeeded because the node booted with
    // `RELEASE_COOKIE`; assert the running BEAM's own argv (`ps` and
    // `/proc/<pid>/cmdline`) never carried it — not via `-setcookie`,
    // `ERL_AFLAGS` or `-args_file`.
    #[cfg(unix)]
    beamtalk_workspace::test_argv::assert_not_in_argv(foreground.0.id(), cookie);
    // BT-5185: nor any other cookie (a placeholder the node is reachable
    // with while it boots), and the cookie is not in the environment the
    // BEAM was started with, which every process it starts (epmd included)
    // inherits; the private cookie home is gone once the node is up.
    #[cfg(target_os = "linux")]
    {
        let pid = foreground.0.id();
        let cmdline = std::fs::read(format!("/proc/{pid}/cmdline")).expect("read cmdline");
        assert!(
            !cmdline.split(|b| *b == 0).any(|a| a == b"-setcookie"),
            "no -setcookie may be in the node's argv"
        );
        let environ = std::fs::read(format!("/proc/{pid}/environ")).expect("read environ");
        let vars: Vec<String> = environ
            .split(|b| *b == 0)
            .map(|v| String::from_utf8_lossy(v).into_owned())
            .collect();
        assert!(
            vars.iter()
                .all(|v| !v.starts_with("RELEASE_COOKIE=") && !v.contains(cookie)),
            "the cookie must not be in the node's environment"
        );
        let home = vars
            .iter()
            .find_map(|v| v.strip_prefix("BEAMTALK_COOKIE_HOME="))
            .expect("the node booted from a private cookie home");
        // `ping` answers only after boot, so the directory should already be
        // gone; the poll tolerates a slow filesystem.
        let deadline = std::time::Instant::now() + std::time::Duration::from_secs(30);
        while std::path::Path::new(home).exists() && std::time::Instant::now() < deadline {
            std::thread::sleep(std::time::Duration::from_millis(100)); // sleep: poll for the node's restore step
        }
        assert!(
            !std::path::Path::new(home).exists(),
            "the node removes its private cookie home once up"
        );
    }
    foreground
}

/// Sends `bin/<name> stop` and waits for the foreground process to exit —
/// the shared graceful-shutdown sequence every launcher lifecycle test ends
/// with. `node` must be the same `RELEASE_NODE` the foreground instance was
/// started with (see `spawn_foreground_and_wait_for_ping`'s doc comment).
pub(crate) fn stop_and_wait_for_exit(
    foreground: &mut ForegroundGuard,
    output_dir: &std::path::Path,
    name: &str,
    node: &str,
    cookie: &str,
) {
    stop_and_wait_for_exit_with_env(foreground, output_dir, name, node, cookie, &[]);
}

/// [`stop_and_wait_for_exit`] with `env` added to `stop` (BT-5233).
fn stop_and_wait_for_exit_with_env(
    foreground: &mut ForegroundGuard,
    output_dir: &std::path::Path,
    name: &str,
    node: &str,
    cookie: &str,
    env: &[(&str, &std::ffi::OsStr)],
) {
    stop_and_wait_for_exit_in(foreground, output_dir, name, node, cookie, env, None);
}

/// [`stop_and_wait_for_exit_with_env`] with `stop` run from `cwd` when given.
fn stop_and_wait_for_exit_in(
    foreground: &mut ForegroundGuard,
    output_dir: &std::path::Path,
    name: &str,
    node: &str,
    cookie: &str,
    env: &[(&str, &std::ffi::OsStr)],
    cwd: Option<&std::path::Path>,
) {
    let mut stop = launcher_command(output_dir, name);
    if let Some(cwd) = cwd {
        stop.current_dir(cwd);
    }
    let stop = stop
        .arg("stop")
        .envs(env.iter().copied())
        .env("RELEASE_NODE", node)
        .env("RELEASE_COOKIE", cookie)
        .output()
        .expect("spawn bin/<name> stop");
    assert!(
        stop.status.success(),
        "stop failed: stdout={} stderr={}",
        String::from_utf8_lossy(&stop.stdout),
        String::from_utf8_lossy(&stop.stderr)
    );

    // BT-6907: on every platform `stop` finds the node's process to wait for.
    let stop_stderr = String::from_utf8_lossy(&stop.stderr);
    assert!(
        !stop_stderr.contains("cannot be seen from here"),
        "stop did not wait: {stop_stderr}"
    );
    // BT-6907: `stop` returned, so the node (which the launcher `exec`s on
    // Unix) has already exited, and normally.
    #[cfg(unix)]
    {
        let status = foreground.0.try_wait().expect("poll foreground");
        assert_eq!(
            status.map(|s| s.code()),
            Some(Some(0)),
            "the node had not exited with status 0 when `stop` returned"
        );
    }

    let stop_deadline = std::time::Instant::now() + std::time::Duration::from_mins(1);
    let mut stopped = false;
    while std::time::Instant::now() < stop_deadline {
        if let Ok(Some(_status)) = foreground.0.try_wait() {
            stopped = true;
            break;
        }
        std::thread::sleep(std::time::Duration::from_millis(300));
    }
    assert!(stopped, "bin/<name> foreground did not exit after `stop`");
}

#[test]
fn release_writes_launcher_scripts_test() {
    let project = cli_common::fixture_project();
    let output_dir = project.path().join("dist");
    build_release_fixture(project.path(), &output_dir);

    let sh_path = output_dir.join("bin").join("cli_subprocess_fixture");
    let cmd_path = output_dir.join("bin").join("cli_subprocess_fixture.cmd");
    assert!(sh_path.is_file(), "missing {sh_path:?}");
    assert!(cmd_path.is_file(), "missing {cmd_path:?}");

    #[cfg(unix)]
    {
        use std::os::unix::fs::PermissionsExt;
        let mode = std::fs::metadata(&sh_path).unwrap().permissions().mode();
        assert_eq!(mode & 0o777, 0o755, "bin/<name> must be executable");
    }

    let sh_content = std::fs::read_to_string(&sh_path).unwrap();
    for verb in [
        "foreground",
        "stop",
        "ping",
        "remote_console",
        "eval",
        "rpc",
        "version",
    ] {
        assert!(
            sh_content.contains(verb),
            "bin/<name> missing verb '{verb}'"
        );
    }
    // Neither script hardcodes the build machine's own release path — both
    // resolve `ROOT` relative to their own location at runtime.
    assert!(!sh_content.contains(output_dir.to_str().unwrap()));
    let cmd_content = std::fs::read_to_string(&cmd_path).unwrap();
    assert!(!cmd_content.contains(output_dir.to_str().unwrap()));
}

/// Full launcher lifecycle over a real, running release node: `foreground`
/// boots it, `ping` observes it live, `eval` dispatches into a **separate**
/// throwaway VM, `rpc` dispatches into the **running** node over
/// distribution, and `stop` shuts it down gracefully (ADR 0125 §1.7).
#[test]
#[allow(clippy::too_many_lines)]
fn release_launcher_foreground_ping_eval_rpc_stop_lifecycle_test() {
    let project = cli_common::fixture_project();
    let output_dir = project.path().join("dist");
    build_release_fixture(project.path(), &output_dir);

    let name = "cli_subprocess_fixture";
    // An explicit, per-test cookie: with none set, `stop`/`ping`/`rpc`'s
    // client nodes and the `foreground` node all fall back to the shared
    // `$HOME/.erlang.cookie` file, auto-generated on first use — under
    // CI's fully-parallel test suite, another test's node can race to
    // create/rewrite that same file between this node's boot (which reads
    // it once and caches the value for the life of the VM) and a later
    // `ping`/`rpc` invocation (which re-reads the file fresh each time),
    // permanently desynchronizing the two and producing an unauthenticated
    // `pang` that never recovers — this is what caused this test's
    // observed CI-only "node never came up" failures. An explicit cookie
    // removes the shared file from the picture entirely.
    let cookie = format!("bt3573_test_cookie_{}", std::process::id());
    // A distinct `RELEASE_NODE` — see `spawn_foreground_and_wait_for_ping`'s
    // doc comment: without one this collides with the BT-3619
    // `--no-include-erts` counterpart test below, which spawns the same
    // fixture project name and would otherwise race it for the same
    // `-sname` under parallel test execution.
    let node = format!("bt3573_node_{}", std::process::id());
    let mut foreground = spawn_foreground_and_wait_for_ping(&output_dir, name, &node, &cookie);

    // `eval` — a separate VM, dispatch `Smoke run`, halt with the outcome.
    let eval = isolated_launcher(&output_dir, name, "l3")
        .args(["eval", "Smoke run"])
        .output()
        .expect("spawn bin/<name> eval");
    assert!(
        eval.status.success(),
        "eval failed: stdout={} stderr={}",
        String::from_utf8_lossy(&eval.stdout),
        String::from_utf8_lossy(&eval.stderr)
    );

    // `rpc` — dispatch into the *running* node over distribution and print
    // the result (`Smoke run` => `21 + 21` => `42`).
    let rpc = launcher_command(&output_dir, name)
        .args(["rpc", "Smoke run"])
        .env("RELEASE_NODE", &node)
        .env("RELEASE_COOKIE", &cookie)
        .output()
        .expect("spawn bin/<name> rpc");
    assert!(
        rpc.status.success(),
        "rpc failed: stdout={} stderr={}",
        String::from_utf8_lossy(&rpc.stdout),
        String::from_utf8_lossy(&rpc.stderr)
    );
    let rpc_stdout = String::from_utf8_lossy(&rpc.stdout);
    assert!(
        rpc_stdout.contains("42"),
        "expected `Smoke run`'s result (42) in rpc output: {rpc_stdout}"
    );

    // BT-5377: `rpc` prints a Beamtalk value the way the REPL does (its
    // print string), never the runtime's internal tuple.
    let rpc_out = |entry: &str| {
        let out = launcher_command(&output_dir, name)
            .args(["rpc", entry])
            .env("RELEASE_NODE", &node)
            .env("RELEASE_COOKIE", &cookie)
            .output()
            .unwrap_or_else(|e| panic!("spawn bin/<name> rpc {entry:?}: {e}"));
        assert!(
            out.status.success(),
            "rpc {entry:?} failed: stdout={} stderr={}",
            String::from_utf8_lossy(&out.stdout),
            String::from_utf8_lossy(&out.stderr)
        );
        String::from_utf8_lossy(&out.stdout).trim_end().to_string()
    };
    let greeting = rpc_out("Smoke greeting");
    assert_eq!(
        greeting, "\"hello\"",
        "a String prints as its print string, not {{beamtalk_string,…}}"
    );
    let ticker = rpc_out("Ticker spawn");
    assert!(
        ticker.starts_with("Actor(Ticker, ") && ticker.ends_with(')'),
        "an actor prints as its print string, not {{beamtalk_object,…}}: {ticker}"
    );

    // BT-6934: what the entry logs is in the node's log, redacted, and not
    // among the entry's output (`crash` ends when it reads the end of stdin).
    // What it prints is output, through `Console` (`go`) or `Transcript`
    // (`goTraced`, BT-7143).
    assert_eq!(rpc_out("LogMain go"), "done\nnil");
    assert_eq!(rpc_out("LogMain crash"), "nil");
    assert_eq!(rpc_out("LogMain goTraced"), "done\nnil");

    // BT-5126 / BT-5185: `remote_console` boots with the cookie from its
    // private cookie home and restores `HOME` before the shell connects. Feed
    // it one expression, then EOF, and expect the *remote* node's name back.
    #[cfg(unix)]
    {
        use std::io::Write;
        let mut rc = launcher_command(&output_dir, name)
            .arg("remote_console")
            .env("RELEASE_NODE", &node)
            .env("RELEASE_COOKIE", &cookie)
            .stdin(std::process::Stdio::piped())
            .stdout(std::process::Stdio::piped())
            .stderr(std::process::Stdio::piped())
            .spawn()
            .expect("spawn bin/<name> remote_console");
        // Dropping stdin sends EOF; a watchdog fails the test instead of
        // hanging CI if the console never exits.
        let mut stdin = rc.stdin.take().unwrap();
        stdin
            .write_all(
                b"node().\n\
                  beamtalk_release_launcher:rpc_entry(<<\"LogMain\">>, <<\"crash\">>, []).\n",
            )
            .expect("feed remote_console");
        // BT-6958: the crash of an actor started here is shown here. Stdin
        // stays open until then: the console ends at EOF.
        let stdout = rc.stdout.take().unwrap();
        let (tx, rx) = std::sync::mpsc::channel();
        std::thread::spawn(move || {
            use std::io::BufRead;
            for line in std::io::BufReader::new(stdout)
                .lines()
                .map_while(Result::ok)
            {
                if tx.send(line).is_err() {
                    break;
                }
            }
        });
        let mut text = String::new();
        while !(text.contains("vault broke") && text.contains("crasher:")) {
            match rx.recv_timeout(std::time::Duration::from_secs(30)) {
                Ok(line) => text = text + &line + "\n",
                Err(e) => {
                    let _ = rc.kill();
                    let _ = rc.wait();
                    panic!("remote_console did not show the crash ({e}):\n{text}");
                }
            }
        }
        drop(stdin);
        let deadline = std::time::Instant::now() + std::time::Duration::from_secs(30);
        while rc.try_wait().expect("poll remote_console").is_none() {
            if std::time::Instant::now() > deadline {
                let _ = rc.kill();
                let _ = rc.wait();
                panic!("remote_console did not exit within 30s of stdin EOF");
            }
            std::thread::sleep(std::time::Duration::from_millis(100)); // sleep: poll for exit under the watchdog
        }
        let out = rc.wait_with_output().expect("remote_console output");
        for line in rx {
            text = text + &line + "\n";
        }
        assert!(text.contains("[redacted]"), "nothing redacted:\n{text}");
        assert!(
            !text.contains("hunter2"),
            "a secret on the console:\n{text}"
        );
        assert!(
            text.contains(&format!("{node}@localhost")),
            "remote_console must reach the running node with the real cookie: \
             stdout={text} stderr={}",
            String::from_utf8_lossy(&out.stderr)
        );
    }

    // `rpc "Beamtalk releaseInfo"` — ADR 0125 §1.1/§1.8's other headline
    // example, verbatim (BT-3576, BT-3612): a parity-neutral reflective
    // send, always available (no compiler needed), naming the release, its
    // version and the toolchain OTP release. `Beamtalk` is a workspace
    // sealed stateless class whose API is entirely class-side (ADR 0129),
    // so run-entry dispatches it like any other class.
    let rpc_release_info = |receiver: &str| {
        let entry = format!("{receiver} releaseInfo");
        let out = launcher_command(&output_dir, name)
            .args(["rpc", &entry])
            .env("RELEASE_NODE", &node)
            .env("RELEASE_COOKIE", &cookie)
            .output()
            .unwrap_or_else(|e| panic!("spawn bin/<name> rpc {entry:?}: {e}"));
        assert!(
            out.status.success(),
            "rpc {entry:?} failed: stdout={} stderr={}",
            String::from_utf8_lossy(&out.stdout),
            String::from_utf8_lossy(&out.stderr)
        );
        let stdout = String::from_utf8_lossy(&out.stdout).into_owned();
        for expected in [
            "release => <<\"cli_subprocess_fixture\">>",
            "release_version => <<\"0.1.0\">>",
            "otp_release =>",
        ] {
            assert!(
                stdout.contains(expected),
                "expected {expected:?} in `rpc {entry:?}` output: {stdout}"
            );
        }
        stdout
    };
    rpc_release_info("Beamtalk");

    // `eval "Beamtalk releaseInfo"` — the same singleton resolution in
    // `eval`'s separate throwaway VM (BT-3612); `eval` prints nothing on
    // success, so the exit status is the whole contract.
    let eval_release_info = isolated_launcher(&output_dir, name, "l4")
        .args(["eval", "Beamtalk releaseInfo"])
        .output()
        .expect("spawn bin/<name> eval \"Beamtalk releaseInfo\"");
    assert!(
        eval_release_info.status.success(),
        "eval \"Beamtalk releaseInfo\" failed: stdout={} stderr={}",
        String::from_utf8_lossy(&eval_release_info.stdout),
        String::from_utf8_lossy(&eval_release_info.stderr)
    );

    // `stop` — graceful `init:stop()` over distribution; the foreground
    // process must exit on its own shortly after.
    stop_and_wait_for_exit(&mut foreground, &output_dir, name, &node, &cookie);
    let mut log = String::new();
    let mut stdout = foreground.0.stdout.take().expect("foreground stdout");
    std::io::Read::read_to_string(&mut stdout, &mut log).expect("read foreground stdout");
    for expected in ["a wärning", "an error", "vault broke", "[redacted]"] {
        assert!(log.contains(expected), "no {expected:?} in the log:\n{log}");
    }
    assert!(!log.contains("hunter2"), "a secret in the log:\n{log}");
    // BT-6954: `goTraced`, once.
    assert_eq!(log.matches("a trace").count(), 1, "log:\n{log}");
    assert!(
        !log.contains("before") && !log.contains("after"),
        "log:\n{log}"
    );
}

/// BT-6907: a node with output queued for a child that stopped reading it
/// still exits, with status 255 because the output is lost. `stop` does not say that
/// the node has stopped before that: given too short a limit it fails and names the
/// process. The node of an `eval` exits too, with the program's own status (BT-6929).
#[cfg(unix)]
#[test]
fn release_stop_ends_a_node_with_a_full_port_test() {
    use std::io::Write;
    let project = cli_common::fixture_project();
    let output_dir = project.path().join("dist");
    build_release_fixture(project.path(), &output_dir);

    let name = "cli_subprocess_fixture";
    let cookie = format!("bt6907_test_cookie_{}", std::process::id());
    let node = format!("bt6907_node_{}", std::process::id());
    let mut foreground = spawn_foreground_and_wait_for_ping(&output_dir, name, &node, &cookie);
    let launcher = |verb: &str| {
        let mut cmd = launcher_command(&output_dir, name);
        cmd.arg(verb)
            .env("RELEASE_NODE", &node)
            .env("RELEASE_COOKIE", &cookie);
        cmd
    };

    // `spawn`, so that the port does not close with the shell.
    let mut console = launcher("remote_console")
        .stdin(std::process::Stdio::piped())
        .stdout(std::process::Stdio::piped())
        .stderr(std::process::Stdio::piped())
        .spawn()
        .expect("spawn bin/<name> remote_console");
    console
        .stdin
        .take()
        .unwrap()
        .write_all(
            b"Shell = self().\n\
              spawn(fun() -> \
                Port = open_port({spawn_executable, \"/bin/sleep\"}, [{args, [\"120\"]}]), \
                true = port_command(Port, binary:copy(<<\"x\">>, 1000000), [nosuspend]), \
                Shell ! {queued, element(2, erlang:port_info(Port, queue_size)) > 0}, \
                receive never -> ok end \
              end).\n\
              receive {queued, true} -> list_to_atom(\"port_\" ++ \"full\") after 30000 -> no end.\n",
        )
        .expect("feed remote_console");
    let console = console.wait_with_output().expect("remote_console output");
    let text = String::from_utf8_lossy(&console.stdout);
    assert!(text.contains("port_full"), "no full port: {text}");

    let stop = launcher("stop")
        .env("RELEASE_STOP_TIMEOUT", "1")
        .output()
        .expect("spawn bin/<name> stop");
    let stderr = String::from_utf8_lossy(&stop.stderr);
    assert_eq!(stop.status.code(), Some(1), "stderr={stderr}");
    let pid = foreground.0.id();
    assert!(
        stderr.contains(&format!("(PID {pid}) was not seen to exit within 1 s")),
        "stderr={stderr}"
    );

    assert_eq!(exit_code_within_a_minute(&mut foreground), Some(255));

    // `eval` runs in a node of its own, which does not load `vm.args`. The flags
    // give it a full port before it runs the entry.
    let full_port = r#"-eval 'S = self(), spawn(fun() ->
        P = open_port({spawn_executable, "/bin/sleep"}, [{args, ["120"]}]),
        true = port_command(P, binary:copy(<<0>>, 1000000), [nosuspend]),
        S ! {queued, element(2, erlang:port_info(P, queue_size)) > 0},
        timer:sleep(infinity)
    end), receive {queued, true} -> ok end.'"#;
    let mut eval = ForegroundGuard(
        launcher("eval")
            .arg("Beamtalk releaseInfo")
            .env("ERL_AFLAGS", full_port.replace('\n', " "))
            .spawn()
            .expect("spawn bin/<name> eval"),
    );
    assert_eq!(exit_code_within_a_minute(&mut eval), Some(0));
}

/// The exit status of `node`, which must end well before the 120 s its full
/// port's reader lives.
#[cfg(unix)]
fn exit_code_within_a_minute(node: &mut ForegroundGuard) -> Option<i32> {
    let deadline = std::time::Instant::now() + std::time::Duration::from_mins(1);
    loop {
        if let Some(status) = node.0.try_wait().expect("poll the node") {
            return status.code();
        }
        assert!(
            std::time::Instant::now() < deadline,
            "the full port kept the node alive"
        );
        std::thread::sleep(std::time::Duration::from_millis(100)); // sleep: poll for exit
    }
}

/// BT-5406 / BT-5408: `ping` answers only once the release has booted, so an
/// `rpc` straight after the first `pong` resolves the release's *own* classes
/// (it used to say `Unknown class` for ~0.7 s), and a genuinely unknown class
/// gets a hint that does not send the operator to a REPL.
#[test]
fn release_launcher_rpc_resolves_own_class_straight_after_ping_test() {
    let project = cli_common::fixture_project();
    let output_dir = project.path().join("dist");
    build_release_fixture(project.path(), &output_dir);

    let name = "cli_subprocess_fixture";
    let cookie = format!("bt5406_test_cookie_{}", std::process::id());
    let node = format!("bt5406_node_{}", std::process::id());
    let mut foreground = spawn_foreground_and_wait_for_ping(&output_dir, name, &node, &cookie);

    // Straight after the first `pong`, no readiness probing: every rpc to the
    // release's own class must succeed, first time.
    for attempt in 0..3 {
        let rpc = launcher_command(&output_dir, name)
            .args(["rpc", "Smoke run"])
            .env("RELEASE_NODE", &node)
            .env("RELEASE_COOKIE", &cookie)
            .output()
            .expect("spawn bin/<name> rpc");
        assert!(
            rpc.status.success(),
            "attempt {attempt}: `rpc \"Smoke run\"` straight after ping failed: stdout={} stderr={}",
            String::from_utf8_lossy(&rpc.stdout),
            String::from_utf8_lossy(&rpc.stderr)
        );
        assert!(
            String::from_utf8_lossy(&rpc.stdout).contains("42"),
            "attempt {attempt}: expected 42, got {}",
            String::from_utf8_lossy(&rpc.stdout)
        );
    }

    // A class that does not exist: still an error, but a release-appropriate one.
    let missing = launcher_command(&output_dir, name)
        .args(["rpc", "NoSuchReleaseClass run"])
        .env("RELEASE_NODE", &node)
        .env("RELEASE_COOKIE", &cookie)
        .output()
        .expect("spawn bin/<name> rpc");
    assert_eq!(missing.status.code(), Some(1));
    let stderr = String::from_utf8_lossy(&missing.stderr);
    assert!(
        stderr.contains("No class is called `NoSuchReleaseClass`."),
        "stderr: {stderr}"
    );
    for banned in ["repl", "--connect", "beamtalk run", "workspace"] {
        assert!(
            !stderr.to_lowercase().contains(banned),
            "a release's unknown-class hint must not mention `{banned}`: {stderr}"
        );
    }

    stop_and_wait_for_exit(&mut foreground, &output_dir, name, &node, &cookie);
}

/// BT-5381: an in-place restart upgrade (beamtalk-uat J4 "restart upgrade").
/// The release is built into a fixed directory, booted, pinged and stopped,
/// then built into the same directory again. The node's epmd outlives the
/// node. On Windows it used to run from `<dir>\erts-*\bin`, so the directory
/// could not be moved aside ("os error 32"). epmd runs on a private port
/// (`ERL_EPMD_PORT`), as in the uat test, so that no epmd already running on
/// the host can serve the node, and the test stops it at the end. On Windows
/// the launcher runs with no `epmd.exe` on PATH, as on a host with no Erlang
/// installed: it must then start a per-user copy of the bundled one. Every
/// launcher verb runs from inside the release directory, as in uat: epmd
/// inherits erl's working directory, and on Windows a process's working
/// directory keeps that directory from being moved, just as its executable
/// does.
#[test]
fn release_output_in_place_after_stop_test() {
    let project = cli_common::fixture_project();
    let output_dir = project.path().join("deploy");
    build_release_fixture(project.path(), &output_dir);

    let name = "cli_subprocess_fixture";
    let cookie = format!("bt5381_test_cookie_{}", std::process::id());
    let node = format!("bt5381_node_{}", std::process::id());
    let epmd = cli_common::PrivateEpmd::new();
    let epmd_port = epmd.0.to_string();
    let path = path_without_epmd();
    let mut env: Vec<(&str, &std::ffi::OsStr)> = vec![("ERL_EPMD_PORT", epmd_port.as_ref())];
    // A fresh LOCALAPPDATA, so every run makes the per-user epmd copy and
    // leaves nothing behind.
    let local_app_data = project.path().join("localappdata");
    if cfg!(windows) {
        env.push(("PATH", path.as_os_str()));
        env.push(("LOCALAPPDATA", local_app_data.as_os_str()));
    }

    let mut foreground = spawn_foreground_and_wait_for_ping_in(
        &output_dir,
        name,
        &node,
        &cookie,
        &env,
        Some(&output_dir),
    );
    stop_and_wait_for_exit_in(
        &mut foreground,
        &output_dir,
        name,
        &node,
        &cookie,
        &env,
        Some(&output_dir),
    );

    // The same output again, with epmd still running.
    cli_common::beamtalk()
        .current_dir(project.path())
        .env("ERL_EPMD_PORT", &epmd_port)
        .args(["release", "--output"])
        .arg(&output_dir)
        .timeout(std::time::Duration::from_mins(3))
        .assert()
        .success();

    // The new release boots in place and answers.
    let mut foreground = spawn_foreground_and_wait_for_ping_in(
        &output_dir,
        name,
        &node,
        &cookie,
        &env,
        Some(&output_dir),
    );
    stop_and_wait_for_exit_in(
        &mut foreground,
        &output_dir,
        name,
        &node,
        &cookie,
        &env,
        Some(&output_dir),
    );
}

/// The entries of `release_upgrade_reads_a_value_older_than_its_field_test` for a value.
const VALUE_PROBE: &str = "\
Object subclass: ValueProbe

  class save => (File writeBinary: \"old.bin\" contents: (Binary serialize: Setting new)) unwrap

  class restored =>
    self report: (Binary deserialize: (File readBinary: \"old.bin\") unwrap) to: \"restored.txt\"

  class hotLoaded =>
    setting := Setting new
    mark := Beamtalk codeMark
    before := Beamtalk codeChangedSince: mark
    (Erlang code) load_abs: #'bt@cli_subprocess_fixture@setting'
    after := Beamtalk codeChangedSince: mark
    (File writeAll: \"mark.txt\" contents: #(before, after) printString) unwrap
    self report: setting to: \"hot.txt\"

  class report: setting to: path =>
    owner := [setting owner] on: Error do: [:e | e kind]
    found := #(setting retries, setting twice, setting fieldAt: #retries, owner, setting)
    (File writeAll: path contents: found printString) unwrap
";

/// The actor of `release_upgrade_reads_a_value_older_than_its_field_test`, in the old release.
const METER_OLD: &str = "\
Actor subclass: Meter
  state: count = 0

  step => self.count := self.count + 1
  reading => self.count
  dropped => #dropped
";

/// In the new release `step` adds ten, `reading` is now `total`, `doubled` is new and `dropped`
/// is gone.
const METER_NEW: &str = "\
Actor subclass: Meter
  state: count = 0

  step => self.count := self.count + 10
  total => self.count
  doubled => self.count * 2
";

/// Sends every selector of both versions to one actor, before and after the new module is loaded.
const METER_PROBE: &str = "\
Object subclass: MeterProbe

  class upgraded =>
    meter := Meter spawn
    before := self ask: meter
    (Erlang code) load_abs: #'bt@cli_subprocess_fixture@meter'
    after := self ask: meter
    (File writeAll: \"meter.txt\" contents: #(before, after) printString) unwrap

  class ask: meter =>
    #(#step, #reading, #total, #doubled, #dropped) collect: [:selector |
      [meter perform: selector] on: Error do: [:e | e kind]
    ]
";

/// The constructor of `release_upgrade_reads_a_value_older_than_its_field_test`. It goes on in its
/// own code once the block has answered. `VERSION` differs between the two releases.
const MAKER: &str = "\
Object subclass: Maker

  class new: block => #(block value, self version)
  class startLink => ((Erlang gen_udp) open: 0) unwrap
  class version => VERSION
";

/// Loads `Maker` twice while one process is in a constructor of it and another, the probe's own,
/// holds the port that an earlier one opened. Each load is what `l/1` of the Erlang shell does.
const MAKER_PROBE: &str = "\
Object subclass: MakerProbe

  class upgraded =>
    port := Maker startLink
    busy := [Maker new: [
      (Erlang erlang) register: #makerBusy pid: (Erlang erlang) self
      Timer sleep: 60000
    ]] fork
    [((Erlang erlang) whereis: #makerBusy) =:= #undefined] whileTrue: [Timer sleep: 5]
    first := self loadedWith: port during: busy
    second := self loadedWith: port during: busy
    (File writeAll: \"maker.txt\" contents: #(first, second) printString) unwrap

  class loadedWith: port during: busy =>
    (Erlang code) purge: #'bt@cli_subprocess_fixture@maker'
    loaded := (Erlang code) load_abs: #'bt@cli_subprocess_fixture@maker'
    owner := (Erlang erlang) port_info: port item: #connected
    #(
      (loaded at: 1) =:= #module,
      busy isAlive,
      (owner at: 2) =:= (Erlang erlang) self,
      (Maker new: [#made])
    )
";

/// Builds a release of `project` in its directory `dir`.
fn release_into(project: &std::path::Path, dir: &str) -> std::path::PathBuf {
    let output_dir = project.join(dir);
    cli_common::beamtalk()
        .current_dir(project)
        .args(["release", "--output"])
        .arg(&output_dir)
        .timeout(std::time::Duration::from_mins(3))
        .assert()
        .success();
    output_dir
}

/// Copies `module` of a release into `dir`.
fn copy_module(release: &std::path::Path, module: &str, dir: &std::path::Path) {
    let beam = format!("{module}.beam");
    let path = walk_files(release)
        .into_iter()
        .find(|path| path.ends_with(&beam))
        .unwrap_or_else(|| panic!("the release holds {beam}"));
    std::fs::copy(release.join(path), dir.join(&beam)).expect("copy a module of the release");
}

/// BT-6773: a `Value` built by one release is read by the next, which added
/// fields to its class. A release upgrades by restart, so the instance gets
/// there through whatever stored it (here a file). A module of the new release
/// loaded into the running old one meets an instance already in memory. Both
/// read the added field's default, through a getter, a method and `fieldAt:`.
///
/// BT-6715: the same with an actor that is running when its module of the new
/// release is loaded. That release changed, renamed, added and removed a method.
/// Each method is a function of its own, so the module's functions differ. The
/// actor keeps its state, answers with the new methods, and does not understand
/// the two old names.
///
/// BT-7200: the same with a constructor that runs while its class's module is
/// loaded twice. The process in it ends with the second load, which needs the
/// place of the code it runs. The port that another process got from an earlier
/// constructor of the class stays open, and new constructors run the new code.
///
/// The two releases take most of this test's time, so the cases share them.
#[test]
fn release_upgrade_reads_a_value_older_than_its_field_test() {
    const HEADER: &str =
        "// Copyright 2026 James Casey\n// SPDX-License-Identifier: Apache-2.0\n\n";
    const NAME: &str = "cli_subprocess_fixture";
    const MODULE: &str = "bt@cli_subprocess_fixture@setting";
    const EXPECTED: &str = "#(3, 6, 3, #shape_migration_failed, Setting(name: \"a\", owner: <unassigned>, retries: 3))";

    let project = cli_common::fixture_project();
    let root = project.path();
    make_releasable(root);
    let write = |file: &str, body: &str| {
        std::fs::write(root.join("src").join(file), format!("{HEADER}{body}"))
            .expect("write a fixture class");
    };
    // Runs `entry`, which writes `<report>`, and answers what it wrote.
    let eval = |release_dir: &std::path::Path, tag: &str, entry: &str, report: &str| {
        let out = isolated_launcher(release_dir, NAME, tag)
            .current_dir(root)
            .args(["eval", entry])
            .output()
            .expect("spawn bin/<name> eval");
        assert!(
            out.status.success(),
            "eval `{entry}` failed: stdout={} stderr={}",
            String::from_utf8_lossy(&out.stdout),
            String::from_utf8_lossy(&out.stderr)
        );
        std::fs::read(root.join(report)).expect("the entry's report")
    };

    write("ValueProbe.bt", VALUE_PROBE);
    write(
        "Setting.bt",
        "typed Value subclass: Setting\n\
         \x20\x20field: name :: String = \"a\"\n",
    );
    write("MeterProbe.bt", METER_PROBE);
    write("Meter.bt", METER_OLD);
    write("MakerProbe.bt", MAKER_PROBE);
    write("Maker.bt", &MAKER.replace("VERSION", "1"));
    let old_release = release_into(root, "dist-old");
    eval(&old_release, "value_save", "ValueProbe save", "old.bin");

    write(
        "Setting.bt",
        "typed Value subclass: Setting\n\
         \x20\x20field: name :: String = \"a\"\n\
         \x20\x20field: retries :: Integer = 3\n\
         \x20\x20field: owner :: String\n\
         \n\
         \x20\x20twice -> Integer => self.retries * 2\n",
    );
    write("Meter.bt", METER_NEW);
    write("Maker.bt", &MAKER.replace("VERSION", "2"));
    let new_release = release_into(root, "dist-new");
    let restored = eval(
        &new_release,
        "value_restored",
        "ValueProbe restored",
        "restored.txt",
    );
    assert_eq!(String::from_utf8_lossy(&restored), EXPECTED);

    for module in [
        MODULE,
        "bt@cli_subprocess_fixture@meter",
        "bt@cli_subprocess_fixture@maker",
    ] {
        copy_module(&new_release, module, root);
    }
    let hot = eval(&old_release, "value_hot", "ValueProbe hotLoaded", "hot.txt");
    assert_eq!(String::from_utf8_lossy(&hot), EXPECTED);
    // BT-6758: the hot load moved the code mark before it returned.
    assert_eq!(
        std::fs::read_to_string(root.join("mark.txt")).expect("the mark report"),
        "#(false, true)"
    );

    let meter = eval(&old_release, "meter", "MeterProbe upgraded", "meter.txt");
    assert_eq!(
        String::from_utf8_lossy(&meter),
        "#(#(1, 1, #does_not_understand, #does_not_understand, #dropped), \
         #(11, #does_not_understand, 11, 22, #does_not_understand))"
    );

    let maker = eval(&old_release, "maker", "MakerProbe upgraded", "maker.txt");
    assert_eq!(
        String::from_utf8_lossy(&maker),
        "#(#(true, true, true, #(#made, 2)), #(true, false, true, #(#made, 2)))"
    );
}

/// `PATH` without the directories that hold an `epmd.exe` (BT-5381).
fn path_without_epmd() -> std::ffi::OsString {
    let path = std::env::var_os("PATH").unwrap_or_default();
    let kept: Vec<_> = std::env::split_paths(&path)
        .filter(|dir| !dir.join("epmd.exe").is_file())
        .collect();
    std::env::join_paths(kept).expect("PATH entries rejoin")
}

/// Write TLS distribution option files for the BT-5233 tests into `dir`, with
/// a throwaway CA, server and client certificate from
/// `public_key:pkix_test_data/1` (no `openssl` needed, so this runs on every
/// platform): `good.conf` sets everything the opt-in requires; each other file
/// leaves out one setting. Host-name checking stays on (BT-5730 refuses
/// any `server_name_indication`): each peer certificate carries an
/// `iPAddress` subjectAltName for `127.0.0.1`, the test's `RELEASE_HOST`.
fn write_tls_optfiles(dir: &std::path::Path) {
    std::fs::create_dir_all(dir).unwrap();
    let eval = r#"[Dir] = init:get_plain_arguments(),
        Cert = [{digest, sha256}, {key, {namedCurve, secp256r1}}],
        San = {'Extension', {2,5,29,17}, false, [{iPAddress, <<127,0,0,1>>}]},
        Chain = #{root => Cert, intermediates => [], peer => Cert ++ [{extensions, [San]}]},
        #{server_config := S, client_config := C} =
            public_key:pkix_test_data(#{server_chain => Chain, client_chain => Chain}),
        Keep = fun(Opts) -> [O || {K, _} = O <- Opts, lists:member(K, [cert, key, cacerts])] end,
        Srv = Keep(S),
        Cli = Keep(C),
        Write = fun(File, Term) ->
            ok = file:write_file(filename:join(Dir, File), io_lib:format("~p.~n", [Term]))
        end,
        Write("good.conf", [{server, Srv ++ [{verify, verify_peer}, {fail_if_no_peer_cert, true}]},
                            {client, Cli ++ [{verify, verify_peer}]}]),
        Write("no_fail_if_no_peer_cert.conf", [{server, Srv ++ [{verify, verify_peer}]},
                                               {client, Cli ++ [{verify, verify_peer}]}]),
        Write("no_server_verify.conf", [{server, Srv ++ [{fail_if_no_peer_cert, true}]},
                                        {client, Cli ++ [{verify, verify_peer}]}]),
        Write("no_client_verify.conf", [{server, Srv ++ [{verify, verify_peer}, {fail_if_no_peer_cert, true}]},
                                        {client, Cli}]),
        Write("no_hostname_check.conf", [{server, Srv ++ [{verify, verify_peer}, {fail_if_no_peer_cert, true}]},
                                         {client, Cli ++ [{verify, verify_peer}, {server_name_indication, disable}]}]),
        halt()."#;
    let status = beamtalk_process::erl::ErlCommand::probe(&beamtalk_cli::env::Env::from_process())
        .args(["-noshell", "-eval", eval, "-extra"])
        .arg(dir)
        .status()
        .expect("spawn erl to write the TLS option files");
    assert!(status.success(), "writing the TLS option files failed");
}

/// BT-5233 (ADR 0126 amendment D2): with `RELEASE_DISTRIBUTION=tls` the
/// launcher refuses to start when the option file is missing or leaves out
/// `verify_peer` on either side or `fail_if_no_peer_cert`, each with an
/// actionable error and before any node starts; with a valid opt-in the node
/// boots on TLS distribution under `-name`, and `ping`, `rpc`,
/// `remote_console` and `stop` reach it over TLS with the same option file.
#[test]
#[allow(clippy::too_many_lines)]
fn release_launcher_tls_distribution_opt_in_test() {
    let project = cli_common::fixture_project();
    let output_dir = project.path().join("dist");
    build_release_fixture(project.path(), &output_dir);
    let tls_dir = project.path().join("tls");
    write_tls_optfiles(&tls_dir);
    let name = "cli_subprocess_fixture";
    let cookie = format!("bt5233_test_cookie_{}", std::process::id());
    let node = format!("bt5233_node_{}", std::process::id());

    // On Unix the node listens on every interface, a different value from
    // `vm.args`'s loopback pin, so `remote_console` below can show the
    // launcher's `-kernel inet_dist_use_interface` won (first-wins). epmd
    // follows the interface, so the test runs its own epmd on a private port
    // and stops it at the end: the host's shared epmd is never widened.
    let interface = if cfg!(unix) { "0.0.0.0" } else { "127.0.0.1" };
    let epmd = cli_common::PrivateEpmd::new();
    let epmd_port = epmd.0.to_string();
    let tls_env = |optfile: &std::path::Path| -> Vec<(&'static str, std::ffi::OsString)> {
        vec![
            ("ERL_EPMD_PORT", epmd_port.clone().into()),
            ("RELEASE_DISTRIBUTION", "tls".into()),
            ("RELEASE_HOST", "127.0.0.1".into()),
            ("RELEASE_DIST_INTERFACE", interface.into()),
            ("RELEASE_SSL_DIST_OPTFILE", optfile.as_os_str().to_owned()),
        ]
    };

    // Each refusal names its fix, and no node starts (`foreground` returns).
    for (file, expected) in [
        ("absent.conf", "does not exist"),
        (
            "no_fail_if_no_peer_cert.conf",
            "{fail_if_no_peer_cert, true} to the server list",
        ),
        (
            "no_server_verify.conf",
            "{verify, verify_peer} to the server list",
        ),
        (
            "no_client_verify.conf",
            "{verify, verify_peer} to the client list",
        ),
        (
            "no_hostname_check.conf",
            "remove server_name_indication from the client list",
        ),
    ] {
        let out = launcher_command(&output_dir, name)
            .arg("foreground")
            .envs(tls_env(&tls_dir.join(file)))
            .env("RELEASE_NODE", &node)
            .env("RELEASE_COOKIE", &cookie)
            .output()
            .expect("spawn bin/<name> foreground");
        let stderr = String::from_utf8_lossy(&out.stderr);
        assert_eq!(out.status.code(), Some(2), "{file}: {stderr}");
        assert!(
            stderr.contains("RELEASE_DISTRIBUTION=tls is set") && stderr.contains(expected),
            "{file}: {stderr}"
        );
    }
    // A weaker `-ssl_dist_opt` in `vm.args` (a `[release] vm-args` overlay)
    // overrides the option file in the node, so the check counts it too.
    let vm_args = output_dir.join("releases").join("0.1.0").join("vm.args");
    let original_vm_args = std::fs::read_to_string(&vm_args).expect("read vm.args");
    std::fs::write(
        &vm_args,
        format!("{original_vm_args}\n-ssl_dist_opt server_verify verify_none\n"),
    )
    .expect("write vm.args");
    let out = launcher_command(&output_dir, name)
        .arg("foreground")
        .envs(tls_env(&tls_dir.join("good.conf")))
        .env("RELEASE_NODE", &node)
        .env("RELEASE_COOKIE", &cookie)
        .output()
        .expect("spawn bin/<name> foreground");
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert_eq!(out.status.code(), Some(2), "vm.args override: {stderr}");
    assert!(
        stderr.contains("{verify, verify_peer} to the server list"),
        "vm.args override: {stderr}"
    );
    // BT-5260: the check reads only the distribution flags from `vm.args`, so
    // an overlay with `-sname` (would start distribution in the check VM) and
    // `-detached` (would silence its output) still reports the option file's
    // real problem, not a confusing "printed no settings".
    std::fs::write(
        &vm_args,
        format!("{original_vm_args}\n-sname bt5260_stray\n-detached\n-eval \"halt(7).\"\n"),
    )
    .expect("write vm.args");
    let out = launcher_command(&output_dir, name)
        .arg("foreground")
        .envs(tls_env(&tls_dir.join("no_client_verify.conf")))
        .env("RELEASE_NODE", &node)
        .env("RELEASE_COOKIE", &cookie)
        .output()
        .expect("spawn bin/<name> foreground");
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert_eq!(out.status.code(), Some(2), "stray vm.args flags: {stderr}");
    assert!(
        stderr.contains("{verify, verify_peer} to the client list")
            && !stderr.contains("printed no settings"),
        "stray vm.args flags: {stderr}"
    );
    std::fs::write(&vm_args, original_vm_args).expect("restore vm.args");

    // The client verbs refuse the same way.
    let out = launcher_command(&output_dir, name)
        .arg("ping")
        .envs(tls_env(&tls_dir.join("no_client_verify.conf")))
        .env("RELEASE_NODE", &node)
        .env("RELEASE_COOKIE", &cookie)
        .output()
        .expect("spawn bin/<name> ping");
    assert_eq!(out.status.code(), Some(2));
    // Plain TCP off-host is not offered.
    let out = launcher_command(&output_dir, name)
        .arg("ping")
        .env("RELEASE_DISTRIBUTION", "tcp")
        .output()
        .expect("spawn bin/<name> ping");
    assert_eq!(out.status.code(), Some(2));
    assert!(String::from_utf8_lossy(&out.stderr).contains("plain TCP off-host is not offered"));

    // A valid opt-in: the node and its clients run TLS distribution.
    let good = tls_env(&tls_dir.join("good.conf"));
    let env: Vec<(&str, &std::ffi::OsStr)> =
        good.iter().map(|(k, v)| (*k, v.as_os_str())).collect();
    let mut foreground =
        spawn_foreground_and_wait_for_ping_with_env(&output_dir, name, &node, &cookie, &env);

    #[cfg(target_os = "linux")]
    {
        let pid = foreground.0.id();
        let cmdline = std::fs::read(format!("/proc/{pid}/cmdline")).expect("read cmdline");
        let args: Vec<String> = cmdline
            .split(|b| *b == 0)
            .map(|a| String::from_utf8_lossy(a).into_owned())
            .collect();
        let after = |flag: &str| {
            args.iter()
                .position(|a| a == flag)
                .and_then(|i| args.get(i + 1).cloned())
        };
        assert_eq!(
            after("-name"),
            Some(format!("{node}@127.0.0.1")),
            "{args:?}"
        );
        assert_eq!(
            after("-proto_dist").as_deref(),
            Some("inet_tls"),
            "{args:?}"
        );
        assert!(!args.iter().any(|a| a == "-sname"), "{args:?}");
    }

    // `ping` only answered once the release finished booting, so the first
    // `rpc` resolves the project's `Smoke` (BT-5406).
    let rpc = launcher_command(&output_dir, name)
        .args(["rpc", "Smoke run"])
        .envs(env.iter().copied())
        .env("RELEASE_NODE", &node)
        .env("RELEASE_COOKIE", &cookie)
        .output()
        .expect("spawn bin/<name> rpc");
    let rpc_stdout = String::from_utf8_lossy(&rpc.stdout);
    assert!(
        rpc.status.success() && rpc_stdout.contains("42"),
        "rpc over TLS failed: stdout={rpc_stdout} stderr={}",
        String::from_utf8_lossy(&rpc.stderr)
    );
    // The check's notes (here: an epmd is already running, with every
    // interface named) are for `foreground` only, not each client call.
    assert!(
        !String::from_utf8_lossy(&rpc.stderr).contains("note:"),
        "client verbs must not repeat the check's notes: {}",
        String::from_utf8_lossy(&rpc.stderr)
    );

    #[cfg(unix)]
    {
        use std::io::Write;
        let mut rc = launcher_command(&output_dir, name)
            .arg("remote_console")
            .envs(env.iter().copied())
            .env("RELEASE_NODE", &node)
            .env("RELEASE_COOKIE", &cookie)
            .stdin(std::process::Stdio::piped())
            .stdout(std::process::Stdio::piped())
            .stderr(std::process::Stdio::piped())
            .spawn()
            .expect("spawn bin/<name> remote_console");
        let mut stdin = rc.stdin.take().unwrap();
        stdin
            .write_all(
                b"{node(), init:get_argument(proto_dist), \
                  application:get_env(kernel, inet_dist_use_interface)}.\n",
            )
            .expect("feed remote_console");
        drop(stdin);
        let deadline = std::time::Instant::now() + std::time::Duration::from_secs(30);
        while rc.try_wait().expect("poll remote_console").is_none() {
            if std::time::Instant::now() > deadline {
                let _ = rc.kill();
                let _ = rc.wait();
                panic!("remote_console did not exit within 30s of stdin EOF");
            }
            std::thread::sleep(std::time::Duration::from_millis(100)); // sleep: poll for exit under the watchdog
        }
        let out = rc.wait_with_output().expect("remote_console output");
        let text = String::from_utf8_lossy(&out.stdout);
        assert!(
            text.contains(&format!("{node}@127.0.0.1"))
                && text.contains("inet_tls")
                && text.contains("{ok,{0,0,0,0}}"),
            "remote_console must reach the TLS node: stdout={text} stderr={}",
            String::from_utf8_lossy(&out.stderr)
        );
    }

    // A loopback client (no opt-in) cannot reach the TLS node, and does not
    // hold it up: the next TLS client gets one try, no retry, so a stall
    // longer than its handshake timeout (`net_setuptime`) fails the test
    // (BT-5256). The plain client shares the node's epmd, so it dials the TLS
    // listener with a plain handshake. On every platform, against this node
    // (epmd on every interface): the client sees that an epmd answers and does
    // not start a second, loopback-only one beside it, which macOS would let
    // bind and which would then answer every loopback lookup without knowing
    // the node (BT-5264; Linux refuses that bind).
    plain_client_probe(&output_dir, name, &node, &cookie, &epmd_port, &env);

    stop_and_wait_for_exit_with_env(&mut foreground, &output_dir, name, &node, &cookie, &env);
}

/// BT-5256: a plain loopback `ping` (no TLS opt-in, sharing the node's epmd)
/// must not reach the TLS node `node`, and a TLS `ping` right after it must,
/// on its first try: one non-TLS client must not stall the TLS listener.
/// BT-5264: that second `ping` also shows the plain client left the node's
/// epmd in charge of loopback. On macOS, where a second epmd could bind
/// loopback beside a wildcard one, it would report the node down.
fn plain_client_probe(
    output_dir: &std::path::Path,
    name: &str,
    node: &str,
    cookie: &str,
    epmd_port: &str,
    tls_env: &[(&str, &std::ffi::OsStr)],
) {
    let plain = launcher_command(output_dir, name)
        .arg("ping")
        .env("ERL_EPMD_PORT", epmd_port)
        .env("RELEASE_NODE", node)
        .env("RELEASE_COOKIE", cookie)
        .output()
        .expect("spawn bin/<name> ping");
    assert!(
        !plain.status.success(),
        "a plain loopback ping must not reach the TLS node"
    );
    let ping = launcher_command(output_dir, name)
        .arg("ping")
        .envs(tls_env.iter().copied())
        .env("RELEASE_NODE", node)
        .env("RELEASE_COOKIE", cookie)
        .output()
        .expect("spawn bin/<name> ping");
    assert!(
        ping.status.success(),
        "the TLS node must still answer after a plain client: {}",
        String::from_utf8_lossy(&ping.stderr)
    );
}

/// BT-3619: `bin/<name> foreground` under `--no-include-erts` (host ERTS) —
/// the exact combination the bug report reproduces on (macOS aarch64,
/// mise-managed OTP 28.5), but no existing test exercised end to end.
/// `release_no_include_erts_skips_erts_and_still_boots_test` boots the same
/// release by hand-invoking `erl -boot_var RELEASE_DIR <dir>` with the
/// *build-time* path, bypassing the launcher's own runtime `RELEASE_DIR`
/// computation entirely (`launcher.sh`'s `ROOT`, resolved via `pwd -P` from
/// the script's own on-disk location); the lifecycle test just above only
/// exercises the launcher against the default, bundled-ERTS build. This is
/// the missing combination — the actual user-facing path the report's
/// `bin/<name> foreground` repro steps describe.
#[test]
fn release_launcher_foreground_boots_under_no_include_erts_test() {
    let project = cli_common::fixture_project();
    let output_dir = project.path().join("dist");
    make_releasable(project.path());
    add_smoke_class(project.path());
    cli_common::beamtalk()
        .current_dir(project.path())
        .args(["release", "--no-include-erts", "--output"])
        .arg(&output_dir)
        .timeout(std::time::Duration::from_mins(3))
        .assert()
        .success();

    let name = "cli_subprocess_fixture";
    let cookie = format!("bt3619_test_cookie_{}", std::process::id());
    // A distinct `RELEASE_NODE` — see `spawn_foreground_and_wait_for_ping`'s
    // doc comment: without one this collides with the default-ERTS
    // lifecycle test above, which spawns the same fixture project name and
    // would otherwise race it for the same `-sname` under parallel test
    // execution.
    let node = format!("bt3619_node_{}", std::process::id());
    let mut foreground = spawn_foreground_and_wait_for_ping(&output_dir, name, &node, &cookie);
    stop_and_wait_for_exit(&mut foreground, &output_dir, name, &node, &cookie);
}

/// The `eval` verb's separate throwaway VM never starts the project's own
/// root supervisor (ADR 0125 §1.7) — verified by checking a fixture class
/// registered with the OTP application controller (`FixtureSup`, the root
/// supervisor `make_releasable` declares) never comes up, while `eval`
/// still dispatches successfully against a plain class (`Smoke`).
#[test]
fn release_launcher_eval_does_not_start_project_app_test() {
    let project = cli_common::fixture_project();
    let output_dir = project.path().join("dist");
    build_release_fixture(project.path(), &output_dir);

    let name = "cli_subprocess_fixture";
    let eval = isolated_launcher(&output_dir, name, "l5")
        .args(["eval", "Smoke run"])
        .output()
        .expect("spawn bin/<name> eval");
    assert!(
        eval.status.success(),
        "eval failed: stdout={} stderr={}",
        String::from_utf8_lossy(&eval.stdout),
        String::from_utf8_lossy(&eval.stderr)
    );
    // A second, independent `eval` call must also succeed: if the first one
    // had left a `-sname`'d/distribution-bound node behind (e.g. because it
    // wrongly started the project's own app, which nothing here supervises
    // past this call), a stray port/name clash would be the likely symptom
    // on the second attempt.
    let eval2 = isolated_launcher(&output_dir, name, "l6")
        .args(["eval", "Smoke run"])
        .output()
        .expect("spawn bin/<name> eval (second run)");
    assert!(
        eval2.status.success(),
        "second eval failed: stdout={} stderr={}",
        String::from_utf8_lossy(&eval2.stdout),
        String::from_utf8_lossy(&eval2.stderr)
    );
}

/// ADR 0125 §3.2's OTP-major boot check, exercised end-to-end via the
/// launcher: a faked out-of-range `required_otp` in `beamtalk-provenance.json`
/// under `--no-include-erts` (host ERTS) refuses to boot with the ADR's
/// named-versions message, and exits non-zero.
#[test]
fn release_launcher_refuses_out_of_range_otp_via_provenance_test() {
    let project = cli_common::fixture_project();
    let output_dir = project.path().join("dist");
    make_releasable(project.path());
    add_smoke_class(project.path());
    cli_common::beamtalk()
        .current_dir(project.path())
        .args(["release", "--no-include-erts", "--output"])
        .arg(&output_dir)
        .timeout(std::time::Duration::from_mins(3))
        .assert()
        .success();

    let provenance_path = output_dir
        .join("releases")
        .join("0.1.0")
        .join("beamtalk-provenance.json");
    let mut provenance: serde_json::Value =
        serde_json::from_str(&std::fs::read_to_string(&provenance_path).unwrap()).unwrap();
    // Force a window this host's OTP cannot possibly be inside.
    provenance["required_otp"]["min"] = serde_json::json!(1);
    provenance["required_otp"]["max"] = serde_json::json!(2);
    std::fs::write(
        &provenance_path,
        serde_json::to_string_pretty(&provenance).unwrap(),
    )
    .unwrap();

    let name = "cli_subprocess_fixture";
    let out = isolated_launcher(&output_dir, name, "l7")
        .arg("ping")
        .output()
        .expect("spawn bin/<name> ping");
    assert!(
        !out.status.success(),
        "expected the OTP boot check to refuse and exit non-zero"
    );
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert!(
        stderr.contains("cannot start on Erlang/OTP"),
        "unexpected stderr: {stderr}"
    );
    assert!(stderr.contains("Required: Erlang/OTP 1-2"), "{stderr}");
}

/// ADR 0125 §2.3 (BT-3574): `beamtalk release --upgrade-from` builds the
/// 1.4.0 release, then compares it against a real, previously built 1.3.0
/// release directory — a `shapeVersion:` bump with no `migrateFromV1:`
/// (**error**) and a deleted class (**warning**) — and asserts the printed
/// report verbatim, plus the non-zero exit code an error finding requires.
#[test]
#[allow(clippy::too_many_lines)]
fn release_upgrade_from_reports_missing_migration_and_removed_class_verbatim() {
    let project = cli_common::fixture_project();
    make_releasable(project.path());
    std::fs::write(
        project.path().join("src/Widget.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         Actor subclass: Widget\n\
         \x20\x20state: id :: String = \"\"\n",
    )
    .expect("write src/Widget.bt");
    std::fs::write(
        project.path().join("src/LegacyQuote.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         Actor subclass: LegacyQuote\n\
         \x20\x20state: notes :: String = \"\"\n",
    )
    .expect("write src/LegacyQuote.bt");
    let manifest_path = project.path().join("beamtalk.toml");
    let manifest = std::fs::read_to_string(&manifest_path).unwrap();
    std::fs::write(
        &manifest_path,
        manifest.replace("version = \"0.1.0\"", "version = \"1.3.0\""),
    )
    .unwrap();

    // Build the 1.3.0 release — the "previous" release the upgrade check
    // compares against.
    let prev_dir = project.path().join("dist-1.3.0");
    cli_common::beamtalk()
        .current_dir(project.path())
        .args(["release", "--output"])
        .arg(&prev_dir)
        .timeout(std::time::Duration::from_mins(3))
        .assert()
        .success()
        .stdout(contains("Built release cli_subprocess_fixture-1.3.0"));

    // Move to 1.4.0: Widget gains `shapeVersion: 2` with no
    // `migrateFromV1:` (an unmigrated bump — an **error**), LegacyQuote is
    // deleted (a **warning**).
    let manifest = std::fs::read_to_string(&manifest_path).unwrap();
    std::fs::write(
        &manifest_path,
        manifest.replace("version = \"1.3.0\"", "version = \"1.4.0\""),
    )
    .unwrap();
    std::fs::write(
        project.path().join("src/Widget.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         Actor subclass: Widget\n\
         \x20\x20shapeVersion: 2\n\
         \x20\x20state: id :: String = \"\"\n",
    )
    .expect("rewrite src/Widget.bt");
    std::fs::remove_file(project.path().join("src/LegacyQuote.bt")).expect("delete LegacyQuote.bt");

    // Build the 1.4.0 release with --upgrade-from pointed at the real 1.3.0
    // release directory just built above.
    let new_dir = project.path().join("dist-1.4.0");
    cli_common::beamtalk()
        .current_dir(project.path())
        .args(["release", "--output"])
        .arg(&new_dir)
        .arg("--upgrade-from")
        .arg(&prev_dir)
        .timeout(std::time::Duration::from_mins(3))
        .assert()
        .failure()
        .stdout(contains(
            "Upgrade check: cli_subprocess_fixture 1.3.0 → 1.4.0",
        ))
        .stdout(contains("Shape changes requiring migration"))
        .stdout(contains("Widget"))
        .stdout(contains("v1 → v2   migrateFromV1: MISSING   error"))
        .stdout(contains("Removed classes"))
        .stdout(contains("LegacyQuote"))
        .stdout(contains("warning"))
        .stdout(contains("Toolchain"))
        .stdout(contains("1 error, 1 warning."))
        .stderr(contains("Upgrade check found blocking shape errors"));
}

/// The "no shapes.json on the previous release" fallback (ADR 0125 §2.3):
/// pointing `--upgrade-from` at a release directory with no
/// `releases/<vsn>/shapes.json` still produces a real report, via the §2.2
/// extractor run over that release's own staged `lib/*/ebin` on the fly —
/// never "unknown".
#[test]
fn release_upgrade_from_falls_back_to_on_the_fly_extraction_when_shapes_json_is_missing() {
    let project = cli_common::fixture_project();
    make_releasable(project.path());
    let manifest_path = project.path().join("beamtalk.toml");
    let manifest = std::fs::read_to_string(&manifest_path).unwrap();
    std::fs::write(
        &manifest_path,
        manifest.replace("version = \"0.1.0\"", "version = \"1.3.0\""),
    )
    .unwrap();

    let prev_dir = project.path().join("dist-1.3.0");
    cli_common::beamtalk()
        .current_dir(project.path())
        .args(["release", "--output"])
        .arg(&prev_dir)
        .timeout(std::time::Duration::from_mins(3))
        .assert()
        .success();

    // Simulate a release built before ADR 0125 shipped shapes.json.
    let prev_shapes_json = prev_dir.join("releases").join("1.3.0").join("shapes.json");
    assert!(prev_shapes_json.is_file());
    std::fs::remove_file(&prev_shapes_json).unwrap();

    let manifest = std::fs::read_to_string(&manifest_path).unwrap();
    std::fs::write(
        &manifest_path,
        manifest.replace("version = \"1.3.0\"", "version = \"1.4.0\""),
    )
    .unwrap();

    let new_dir = project.path().join("dist-1.4.0");
    cli_common::beamtalk()
        .current_dir(project.path())
        .args(["release", "--output"])
        .arg(&new_dir)
        .arg("--upgrade-from")
        .arg(&prev_dir)
        .timeout(std::time::Duration::from_mins(3))
        .assert()
        .success()
        .stdout(contains(
            "Upgrade check: cli_subprocess_fixture 1.3.0 → 1.4.0",
        ))
        .stdout(contains("0 errors, 0 warnings."));
}

/// `--upgrade-from` also accepts a `.tar.gz` tarball of a previous release
/// (ADR 0125 §2.3), not just an unpacked directory — the tarball is the
/// artifact `beamtalk release` actually distributes, so pointing at the
/// directory alone would leave the more common real-world input untested.
#[test]
fn release_upgrade_from_accepts_a_tarball() {
    let project = cli_common::fixture_project();
    make_releasable(project.path());
    let manifest_path = project.path().join("beamtalk.toml");
    let manifest = std::fs::read_to_string(&manifest_path).unwrap();
    std::fs::write(
        &manifest_path,
        manifest.replace("version = \"0.1.0\"", "version = \"1.3.0\""),
    )
    .unwrap();

    cli_common::beamtalk()
        .current_dir(project.path())
        .args(["release", "--output"])
        .arg(project.path().join("dist-1.3.0"))
        .timeout(std::time::Duration::from_mins(3))
        .assert()
        .success();
    let prev_tarball = project.path().join("cli_subprocess_fixture-1.3.0.tar.gz");
    assert!(
        prev_tarball.is_file(),
        "expected a tarball at {prev_tarball:?}"
    );

    let manifest = std::fs::read_to_string(&manifest_path).unwrap();
    std::fs::write(
        &manifest_path,
        manifest.replace("version = \"1.3.0\"", "version = \"1.4.0\""),
    )
    .unwrap();

    cli_common::beamtalk()
        .current_dir(project.path())
        .args(["release", "--output"])
        .arg(project.path().join("dist-1.4.0"))
        .arg("--upgrade-from")
        .arg(&prev_tarball)
        .timeout(std::time::Duration::from_mins(3))
        .assert()
        .success()
        .stdout(contains(
            "Upgrade check: cli_subprocess_fixture 1.3.0 → 1.4.0",
        ))
        .stdout(contains("0 errors, 0 warnings."));
}

/// BT-5134: `--upgrade-from` may name the very output being replaced — the
/// previous release is read from where it was parked during the rebuild.
#[test]
fn release_upgrade_from_the_output_being_replaced() {
    let project = cli_common::fixture_project();
    make_releasable(project.path());
    let manifest_path = project.path().join("beamtalk.toml");
    let manifest = std::fs::read_to_string(&manifest_path).unwrap();
    std::fs::write(
        &manifest_path,
        manifest.replace("version = \"0.1.0\"", "version = \"1.3.0\""),
    )
    .unwrap();
    let dist = project.path().join("dist");
    cli_common::beamtalk()
        .current_dir(project.path())
        .args(["release", "--output"])
        .arg(&dist)
        .timeout(std::time::Duration::from_mins(3))
        .assert()
        .success();

    let manifest = std::fs::read_to_string(&manifest_path).unwrap();
    std::fs::write(
        &manifest_path,
        manifest.replace("version = \"1.3.0\"", "version = \"1.4.0\""),
    )
    .unwrap();
    cli_common::beamtalk()
        .current_dir(project.path())
        .args(["release", "--output"])
        .arg(&dist)
        .arg("--upgrade-from")
        .arg(&dist)
        .timeout(std::time::Duration::from_mins(3))
        .assert()
        .success()
        .stdout(contains(
            "Upgrade check: cli_subprocess_fixture 1.3.0 → 1.4.0",
        ));
    assert!(dist.join("releases/1.4.0").is_dir());
    assert!(!dist.join("releases/1.3.0").exists());
    assert!(!project.path().join("dist.beamtalk-previous").exists());

    // A typo is rejected before any build.
    cli_common::beamtalk()
        .current_dir(project.path())
        .args(["release", "--upgrade-from"])
        .arg(project.path().join("nope"))
        .assert()
        .failure()
        // miette word-wraps the message to terminal width, so a long temp path
        // (Windows' `C:\Users\RUNNER~1\AppData\Local\Temp\...`) splits
        // "does not exist" across lines; match unwrapped fragments instead.
        .stderr(contains("--upgrade-from").and(contains("Pass a previous")));
}

/// BT-5072: a package's own `native/*.erl`, a path dependency's `native/*.erl`
/// and a dependency's `priv/` file all reach the release. Before the fix the
/// native beams were never staged (`undef` at the first `(Erlang foo)` call)
/// and no `priv/` directory was copied for any non-host app.
#[test]
#[allow(clippy::too_many_lines)] // one straight-line fixture build plus assertions
fn release_stages_native_modules_and_dependency_priv_test() {
    let root = tempfile::tempdir().expect("tempdir");
    let helper = root.path().join("helper");
    std::fs::create_dir_all(helper.join("src")).unwrap();
    std::fs::create_dir_all(helper.join("native")).unwrap();
    std::fs::create_dir_all(helper.join("priv")).unwrap();
    std::fs::write(
        helper.join("beamtalk.toml"),
        "[package]\nname = \"helper\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    std::fs::write(
        helper.join("src/HelperThing.bt"),
        "Object subclass: HelperThing\n\n  class one => 1\n",
    )
    .unwrap();
    std::fs::write(helper.join("priv/data.txt"), "from-dep-priv").unwrap();
    std::fs::write(helper.join("README.md"), "# Helper").unwrap();
    std::fs::write(
        helper.join("native/helper_native.erl"),
        "%% Copyright 2026 James Casey\n\
         %% SPDX-License-Identifier: Apache-2.0\n\
         -module(helper_native).\n\
         -moduledoc \"Fixture dependency native module (BT-5072).\".\n\
         -export([priv_text/0, priv_dir/0]).\n\
         -doc \"Reads priv/data.txt through code:priv_dir/1.\".\n\
         priv_text() ->\n\
         \x20   {ok, Bin} = file:read_file(filename:join(code:priv_dir(helper), \"data.txt\")),\n\
         \x20   Bin.\n\
         -doc \"The resolved priv dir.\".\n\
         priv_dir() -> code:priv_dir(helper).\n",
    )
    .unwrap();

    let app = root.path().join("app");
    std::fs::create_dir_all(app.join("src")).unwrap();
    std::fs::create_dir_all(app.join("native")).unwrap();
    std::fs::write(
        app.join("beamtalk.toml"),
        "[package]\n\
         name = \"native_release_fixture\"\n\
         version = \"0.1.0\"\n\
         \n\
         [application]\n\
         supervisor = \"FixtureSup\"\n\
         \n\
         [dependencies]\n\
         helper = { path = \"../helper\" }\n",
    )
    .unwrap();
    std::fs::write(
        app.join("src/FixtureSup.bt"),
        "Supervisor subclass: FixtureSup\n\n  childSpecs => #()\n",
    )
    .unwrap();
    std::fs::write(
        app.join("native/foo.erl"),
        "%% Copyright 2026 James Casey\n\
         %% SPDX-License-Identifier: Apache-2.0\n\
         -module(foo).\n\
         -moduledoc \"Fixture project native module (BT-5072).\".\n\
         -export([answer/0]).\n\
         -doc \"The answer.\".\n\
         answer() -> 42.\n",
    )
    .unwrap();
    std::fs::write(
        app.join("src/Smoke.bt"),
        "Object subclass: Smoke\n\
         \n\
         \x20 class own => Program exit: (Erlang foo) answer\n\
         \x20 class dep => Program exit: (Erlang helper_native) priv_text size\n\
         \x20 class readme => Program exit: (Package named: \"helper\") readme size\n\
         \x20 class none => Program exit:\n\
         \x20   ((Package named: \"native_release_fixture\") readme isNil ifTrue: [3] ifFalse: [4])\n",
    )
    .unwrap();

    let output_dir = root.path().join("dist");
    cli_common::beamtalk()
        .current_dir(&app)
        .args(["release", "--output"])
        .arg(&output_dir)
        .timeout(std::time::Duration::from_mins(3))
        .assert()
        .success();

    let lib = output_dir.join("lib");
    let project_ebin = lib.join("native_release_fixture-0.1.0/ebin");
    assert!(
        project_ebin.join("foo.beam").is_file(),
        "project native beam not staged into {}",
        project_ebin.display()
    );
    // BT-5784: the dependency's native beam is staged into the dependency's
    // own app `ebin`, once — never the project's.
    let dep_ebin = lib.join("helper-0.1.0/ebin");
    assert!(
        dep_ebin.join("helper_native.beam").is_file(),
        "dependency native beam not staged into its own app's {}",
        dep_ebin.display()
    );
    assert!(
        !project_ebin.join("helper_native.beam").exists(),
        "dependency native beam staged into the project's {}",
        project_ebin.display()
    );
    let dep_priv = std::fs::read_dir(&lib)
        .unwrap()
        .filter_map(Result::ok)
        .find(|e| e.file_name().to_string_lossy().starts_with("helper-"))
        .map(|e| e.path().join("priv/data.txt"))
        .expect("helper app staged");
    assert_eq!(
        std::fs::read_to_string(&dep_priv).expect("dep priv/data.txt staged"),
        "from-dep-priv"
    );
    // BT-5134: the *tarball* carries them too (`systools:make_tar` archives
    // only what each `.app` lists, so the directory alone proves nothing).
    // The tarball sits beside the output: `<release name>-<vsn>.tar.gz`.
    let tarball = root.path().join("native_release_fixture-0.1.0.tar.gz");
    let mut archive = tar::Archive::new(flate2::read::GzDecoder::new(
        std::fs::File::open(&tarball).expect("release tarball"),
    ));
    let entries: Vec<String> = archive
        .entries()
        .unwrap()
        .filter_map(Result::ok)
        .map(|e| e.path().unwrap().to_string_lossy().into_owned())
        .collect();
    for wanted in [
        "lib/native_release_fixture-0.1.0/ebin/foo.beam",
        "lib/helper-0.1.0/ebin/helper_native.beam",
        "lib/helper-0.1.0/priv/data.txt",
        // BT-7474
        "lib/helper-0.1.0/ebin/README.md",
    ] {
        assert!(
            entries.iter().any(|e| e.trim_start_matches("./") == wanted),
            "tarball is missing {wanted}; entries: {entries:#?}"
        );
    }
    // Each native beam is in the tarball once, in its own app (BT-5784).
    for beam in ["/foo.beam", "/helper_native.beam"] {
        let placed: Vec<&String> = entries.iter().filter(|e| e.ends_with(beam)).collect();
        assert_eq!(placed.len(), 1, "{beam} in the tarball: {placed:#?}");
    }
    // Only the computed closure is staged: no test-support apps.
    for entry in std::fs::read_dir(&lib).unwrap().filter_map(Result::ok) {
        let name = entry.file_name().to_string_lossy().into_owned();
        assert!(
            !name.contains("test_support"),
            "test-only app staged into the release: {name}"
        );
    }

    // And it actually runs: both native modules resolve in the booted release.
    // `eval` adopts `Program exit: N` as its exit code, so each probe reports
    // its native call's result that way: 42, and the length of priv/data.txt.
    for (tag, expr, expected) in [
        ("n1", "Smoke own", 42),
        ("n2", "Smoke dep", 13),   // "from-dep-priv".len()
        ("n3", "Smoke readme", 8), // "# Helper".len()
        ("n4", "Smoke none", 3),
    ] {
        let eval = isolated_launcher(&output_dir, "native_release_fixture", tag)
            .args(["eval", expr])
            .output()
            .expect("spawn bin/<name> eval");
        let stdout = String::from_utf8_lossy(&eval.stdout);
        let stderr = String::from_utf8_lossy(&eval.stderr);
        assert_eq!(
            eval.status.code(),
            Some(expected),
            "eval `{expr}`: stdout={stdout} stderr={stderr}"
        );
    }
}

// ---------------------------------------------------------------------------
// BT-5560: `rpc` / `eval` pass shell and cmd.exe metacharacters through
// ---------------------------------------------------------------------------

/// Add an `Echo` entry class whose `echo:` answers the argument list it was
/// handed, so `rpc` shows exactly what arrived.
fn add_echo_class(project: &std::path::Path) {
    std::fs::write(
        project.join("src/Echo.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         /// Echoes an rpc argument back (BT-5560).\n\
         Object subclass: Echo\n\
         \x20\x20/// The arguments, unchanged.\n\
         \x20\x20class echo: s => s\n\
         \n\
         \x20\x20/// Exit 7 unless the one argument is $BT5560_EXPECT (compared as print\n\
         \x20\x20/// strings: an entry argument is a plain binary, a String is tagged).\n\
         \x20\x20class check: s =>\n\
         \x20\x20\x20\x20((s size =:= 1)\n\
         \x20\x20\x20\x20\x20\x20and: [s first printString =:= (System getEnv: \"BT5560_EXPECT\") printString])\n\
         \x20\x20\x20\x20\x20\x20\x20\x20ifFalse: [Program exit: 7]\n",
    )
    .expect("write src/Echo.bt");
}

/// Quote one argument for a `.cmd` file run by `cmd.exe /d /s /c "<line>"`
/// the way cross-spawn (and beamtalk-uat's `escapeCmdArgument`) does: quote
/// it for the program's own argv parser (MSVCRT rules), then `^`-escape
/// every cmd.exe metacharacter, the quotes included, so the outer cmd.exe
/// passes it to the launcher unchanged and expands nothing.
#[cfg(windows)]
fn escape_cmd_argument(arg: &str) -> String {
    let mut quoted = String::from("\"");
    let mut backslashes = 0;
    for c in arg.chars() {
        match c {
            '\\' => backslashes += 1,
            '"' => {
                quoted.push_str(&"\\".repeat(backslashes * 2 + 1));
                quoted.push('"');
                backslashes = 0;
            }
            _ => {
                quoted.push_str(&"\\".repeat(backslashes));
                quoted.push(c);
                backslashes = 0;
            }
        }
    }
    quoted.push_str(&"\\".repeat(backslashes * 2));
    quoted.push('"');
    let mut escaped = String::new();
    for c in quoted.chars() {
        if "()%!^\"<>&|".contains(c) {
            escaped.push('^');
        }
        escaped.push(c);
    }
    escaped
}

/// `bin/<name> <verb> <entry>` the way a user on this platform runs it: the
/// POSIX script directly, or the `.cmd` through `cmd.exe` with the entry
/// escaped so that the outer cmd.exe hands it to the launcher unchanged
/// (what is under test is the launcher's own handling of it).
fn launcher_verb(release_dir: &std::path::Path, name: &str, verb: &str, entry: &str) -> Command {
    #[cfg(windows)]
    {
        use std::os::windows::process::CommandExt as _;
        let script = release_dir.join("bin").join(format!("{name}.cmd"));
        let script = script.to_str().expect("UTF-8 release path");
        assert!(
            !script.contains(['%', '"']),
            "cannot quote a launcher path holding % or \": {script}"
        );
        let line = format!(
            "\"{script}\" {} {}",
            escape_cmd_argument(verb),
            escape_cmd_argument(entry)
        );
        let mut cmd = Command::new("cmd.exe");
        cmd.raw_arg("/d /s /c").raw_arg(format!("\"{line}\""));
        cmd
    }
    #[cfg(not(windows))]
    {
        let mut cmd = launcher_command(release_dir, name);
        cmd.args([verb, entry]);
        cmd
    }
}

/// Arguments that run a command if a launcher hands them to `sh` or to
/// cmd.exe unescaped (beamtalk-uat `adversarial/injection.test.ts`'s set,
/// plus parentheses). None contains whitespace: the launcher splits the entry
/// on whitespace, so `${IFS}` stands in for a space for sh, and `;` for
/// cmd.exe. A payload that runs creates an entry under `marks`.
fn hostile_args(marks: &std::path::Path) -> Vec<(&'static str, String)> {
    let posix = marks.to_str().expect("UTF-8 temp path").replace('\\', "/");
    let native = marks.to_str().expect("UTF-8 temp path");
    assert!(
        !native.contains(char::is_whitespace),
        "the marks dir must not hold whitespace: {native}"
    );
    let sh = |tag: &str| format!("mkdir${{IFS}}{posix}/{tag}");
    let cmd = |tag: &str| format!("md;{native}\\{tag}");
    vec![
        ("command substitution", format!("$({})", sh("subst"))),
        ("backticks", format!("`{}`", sh("backtick"))),
        (
            "sh ; | &&",
            format!("x;{}|{}&&{}", sh("semi"), sh("pipe"), sh("and")),
        ),
        ("sh redirect", format!("x>{posix}/redirect")),
        ("quotes and backslash", "a'b\"c\\d".to_string()),
        ("cmd & |", format!("x&{}|{}", cmd("amp"), cmd("bar"))),
        ("cmd variables", "%PATH%!PATH!%COMSPEC%".to_string()),
        (
            "cmd caret and quotes",
            format!("^&{}\"&{}&\"", cmd("caret"), cmd("quote")),
        ),
        ("cmd redirect", format!("x>{native}\\cmdredirect")),
        ("parentheses", format!("p(a)r)&{}", cmd("paren"))),
        // cmd.exe substitutes active FOR variables inside expanded text.
        ("percent sequences", "%Y-%m-%d_%Z%~dpY".to_string()),
        ("trailing percent", "x%".to_string()),
        // UTF-8 whatever the locale (BT-6926); launcher.cmd round-trips the
        // entry through a file in UTF-8, whatever the console code page.
        ("non-ASCII", "日本語-é-€".to_string()),
    ]
}

/// What a payload left under `marks`, if anything ran.
fn payloads_that_ran(marks: &std::path::Path) -> Vec<String> {
    std::fs::read_dir(marks)
        .expect("read marks dir")
        .filter_map(|e| e.ok().map(|e| e.file_name().to_string_lossy().into_owned()))
        .collect()
}

/// BT-5560 (beamtalk-uat `launcher rpc and eval pass shell and cmd.exe
/// metacharacters through verbatim and run nothing`): every hostile argument
/// reaches the entry method as one unchanged argument, through `eval`
/// (`Echo check:` compares it) and `rpc` (`Echo echo:` answers it), and none
/// of them runs anything. On Windows this goes through
/// `bin/<name>.cmd`, whose `%~1` expansion used to let cmd.exe re-parse it.
#[test]
#[allow(clippy::too_many_lines)]
fn release_launcher_rpc_and_eval_pass_metacharacters_verbatim_test() {
    const VERB_LIMIT: std::time::Duration = std::time::Duration::from_mins(2);
    let project = cli_common::fixture_project();
    let output_dir = project.path().join("dist");
    make_releasable(project.path());
    add_echo_class(project.path());
    cli_common::beamtalk()
        .current_dir(project.path())
        .args(["release", "--output"])
        .arg(&output_dir)
        .timeout(std::time::Duration::from_mins(3))
        .assert()
        .success();
    let name = "cli_subprocess_fixture";
    let marks = tempfile::tempdir().expect("marks dir");
    let args = hostile_args(marks.path());

    for (what, arg) in &args {
        // `Echo check:` exits 7 unless the argument arrived unchanged. It
        // reads the expected value with `System getEnv:`, which raises a type
        // error for a non-ASCII value on Windows; there only `rpc` below
        // checks the argument (it runs the same capture in launcher.cmd).
        let selector = if arg.is_ascii() { "check:" } else { "echo:" };
        let mut eval = launcher_verb(&output_dir, name, "eval", &format!("Echo {selector} {arg}"));
        eval.env(
            "RELEASE_NODE",
            format!("bt5560_eval_{}", std::process::id()),
        )
        .env("BT5560_EXPECT", arg);
        // Bounded, so a launcher that hangs on an argument fails here, naming it.
        let out = cli_common::output_within(eval, VERB_LIMIT)
            .unwrap_or_else(|e| panic!("eval, {what} ({arg}): {e}"));
        assert!(
            out.status.success(),
            "eval, {what} ({arg}): {}; stdout={} stderr={}",
            out.status,
            String::from_utf8_lossy(&out.stdout),
            String::from_utf8_lossy(&out.stderr)
        );
        assert_eq!(
            payloads_that_ran(marks.path()),
            Vec::<String>::new(),
            "eval, {what}"
        );
    }

    let cookie = format!("bt5560_cookie_{}", std::process::id());
    let node = format!("bt5560_node_{}", std::process::id());
    let mut foreground = spawn_foreground_and_wait_for_ping(&output_dir, name, &node, &cookie);
    let rpc = |entry: &str| {
        let mut rpc = launcher_verb(&output_dir, name, "rpc", entry);
        rpc.env("RELEASE_NODE", &node)
            .env("RELEASE_COOKIE", &cookie);
        cli_common::output_within(rpc, VERB_LIMIT).unwrap_or_else(|e| panic!("rpc {entry:?}: {e}"))
    };
    // `ping` answers before the release's own classes are loaded (BT-5406).
    let ready_deadline = std::time::Instant::now() + std::time::Duration::from_mins(1);
    loop {
        let probe = rpc("Echo echo: ready");
        if probe.status.success() {
            break;
        }
        assert!(
            std::time::Instant::now() < ready_deadline,
            "Echo never became available: stderr={}",
            String::from_utf8_lossy(&probe.stderr)
        );
        // sleep: poll interval while the release loads its own classes
        std::thread::sleep(std::time::Duration::from_millis(300));
    }

    for (what, arg) in &args {
        let out = rpc(&format!("Echo echo: {arg}"));
        let stdout = String::from_utf8_lossy(&out.stdout);
        assert!(
            out.status.success(),
            "rpc, {what} ({arg}): stdout={stdout} stderr={}",
            String::from_utf8_lossy(&out.stderr)
        );
        // BT-5377: the answer is the argument list's print string, `#("…")`.
        // `escape_string_literal` spells a string's content as `printString`
        // does for text without control characters (ADR 0138).
        let want = format!(
            "#(\"{}\")",
            beamtalk_core::unparse::escape_string_literal(arg)
        );
        assert_eq!(
            stdout.trim_end(),
            want,
            "rpc, {what}: the argument as the node got it"
        );
        assert_eq!(
            payloads_that_ran(marks.path()),
            Vec::<String>::new(),
            "rpc, {what}"
        );
    }

    stop_and_wait_for_exit(&mut foreground, &output_dir, name, &node, &cookie);
    assert_eq!(payloads_that_ran(marks.path()), Vec::<String>::new());
}
