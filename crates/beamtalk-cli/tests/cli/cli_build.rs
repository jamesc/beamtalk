// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Subprocess tests for `beamtalk build`.
//!
//! Verifies exit code, the `_build/` artefact set produced by a successful
//! build, and error output when sources fail to parse.

use crate::cli_common;

use predicates::prelude::*;
use predicates::str::contains;

/// ADR 0075 end-to-end regression: a project with a
/// `stubs/` directory must build successfully — `stubs/*.bt` is scanned
/// separately by `load_project_stub_registry` and must never reach the
/// ordinary compile pipeline, where `declare native:` is a hard error
/// ("only valid in stubs/ directory"). A prior version of this feature
/// only exercised `load_project_stub_registry` in isolation and missed
/// that `find_source_files` swept `stubs/` into `env.source_files` too.
#[test]
fn build_succeeds_with_project_local_stubs_directory() {
    let project = cli_common::fixture_project();
    std::fs::create_dir_all(project.path().join("stubs")).expect("mkdir stubs");
    std::fs::write(
        project.path().join("stubs/lists.bt"),
        "declare native: lists\n  reverse: list :: List -> List\n",
    )
    .expect("write stubs/lists.bt");

    cli_common::beamtalk()
        .current_dir(project.path())
        .arg("build")
        .assert()
        .success();
}

/// Companion to the above: the stub isn't just tolerated, it's actually
/// consumed — a stubbed function's argument-type mismatch is caught by the
/// type checker (via the function/arity-level registry override), proving
/// `stubs/` is both excluded from ordinary compilation and loaded into the
/// FFI type registry in the same build.
#[test]
fn build_enforces_stub_declared_argument_types() {
    let project = cli_common::fixture_project();
    std::fs::create_dir_all(project.path().join("stubs")).expect("mkdir stubs");
    std::fs::write(
        project.path().join("stubs/lists.bt"),
        "declare native: lists\n  reverse: list :: List -> List\n",
    )
    .expect("write stubs/lists.bt");
    std::fs::write(
        project.path().join("src/StubUser.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         result := Erlang lists reverse: 42.\n",
    )
    .expect("write src/StubUser.bt");

    cli_common::beamtalk()
        .current_dir(project.path())
        .arg("build")
        .assert()
        .stderr(contains("expects List").and(contains("got Integer")));
}

/// BT-4378 AC: the package that types its native FFI only through
/// `stubs/*.bt`, under `[diagnostics] type = "error"`, gets the same verdict
/// from `beamtalk build` as from the workspace `load_project` path — the
/// compiler port's
/// `load_project_parity::compile_file_types_ffi_through_project_stubs_like_build`
/// compiles the same checked-in fixture: accepted with the stub, rejected
/// for the untyped FFI call once the stub is gone.
#[test]
fn build_types_ffi_through_project_stubs_like_load_project() {
    let project = cli_common::copied_fixture_project("tests/parity/projects/stubbed_ffi");
    cli_common::beamtalk()
        .current_dir(project.path())
        .arg("build")
        .assert()
        .success()
        .stderr(contains("inferred as Dynamic").not());

    // A plain (non-`--force`) rebuild: the incremental cache keys on the stub
    // tiers, so removing `stubs/` recompiles the unchanged source (BT-4393).
    std::fs::remove_dir_all(project.path().join("stubs")).expect("remove stubs/");
    cli_common::beamtalk()
        .current_dir(project.path())
        .arg("build")
        .assert()
        .failure()
        .stderr(contains("inferred as Dynamic").and(contains("untyped")));
}

#[test]
fn plain_rebuild_follows_stub_edits() {
    // BT-4393: editing a stub between two plain `beamtalk build` runs must
    // recompile the (unchanged) source against the new stub, not replay the
    // previous build's verdict.
    let project = cli_common::copied_fixture_project("tests/parity/projects/stubbed_ffi");
    let stub = project.path().join("stubs/stubbed_ffi_native.bt");
    let original = std::fs::read_to_string(&stub).expect("read stub");
    let build = || {
        cli_common::beamtalk()
            .current_dir(project.path())
            .arg("build")
            .assert()
    };

    build()
        .success()
        .stderr(contains("inferred as Dynamic").not());

    // The stub no longer declares `answer/0`, so the call is untyped again.
    std::fs::write(&stub, original.replace("answer ->", "renamed ->")).expect("edit stub");
    build()
        .failure()
        .stderr(contains("inferred as Dynamic").and(contains("untyped")));

    // Restoring the stub brings the clean verdict back.
    std::fs::write(&stub, &original).expect("restore stub");
    build()
        .success()
        .stderr(contains("inferred as Dynamic").not());
}

#[test]
fn build_clean_project_produces_beam_artefacts() {
    let project = cli_common::fixture_project();
    cli_common::beamtalk()
        .current_dir(project.path())
        .arg("build")
        .assert()
        .success();

    // Successful builds emit at least one .beam under _build/.
    let build_dir = project.path().join("_build");
    let beam = find_first_beam(&build_dir);
    assert!(
        beam.is_some(),
        "expected a .beam under _build/; tree:\n{:#?}",
        cli_common::tree_snapshot(&build_dir, &[])
            .into_iter()
            .map(|(path, _)| path)
            .collect::<Vec<_>>()
    );
}

#[test]
fn build_emits_error_for_unparseable_source() {
    let project = cli_common::fixture_project();
    std::fs::write(
        project.path().join("src/Bad.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         this is not valid beamtalk syntax\n",
    )
    .unwrap();

    cli_common::beamtalk()
        .current_dir(project.path())
        .arg("build")
        .assert()
        .failure()
        .stderr(contains("Failed to compile").or(contains("error")));
}

#[test]
fn build_force_recompiles_unchanged_sources() {
    let project = cli_common::fixture_project();
    cli_common::beamtalk()
        .current_dir(project.path())
        .arg("build")
        .assert()
        .success();

    // Second pass without --force is a no-op…
    cli_common::beamtalk()
        .current_dir(project.path())
        .arg("build")
        .assert()
        .success()
        // Incremental builds report "unchanged — nothing to compile" on stderr.
        .stderr(contains("unchanged").or(contains("nothing to compile")));

    // …but --force re-runs the full pipeline.
    cli_common::beamtalk()
        .current_dir(project.path())
        .args(["build", "--force"])
        .assert()
        .success();
}

/// Acceptance criterion, exercised through the real `beamtalk build`
/// subprocess rather than the internal `detect_changes`/`partition_files`
/// unit tests: rewriting a source file with byte-for-byte identical content
/// (e.g. `touch`, or an editor save-without-edit) bumps its mtime but must
/// not trigger recompilation — only a genuine content change should. An
/// mtime-keyed cache would recompile on the touch alone; a content-hash-keyed
/// one must not.
#[test]
fn build_touch_without_content_change_is_not_recompiled() {
    let project = cli_common::fixture_project();
    let greeter = project.path().join("src/Greeter.bt");
    let original = std::fs::read_to_string(&greeter).unwrap();

    cli_common::beamtalk()
        .current_dir(project.path())
        .arg("build")
        .assert()
        .success();

    // Rewrite the exact same bytes — this changes the file's mtime (most
    // filesystems have at best millisecond, often only second, resolution,
    // so sleep past that) but not its content.
    std::thread::sleep(std::time::Duration::from_millis(1100));
    std::fs::write(&greeter, &original).unwrap();

    cli_common::beamtalk()
        .current_dir(project.path())
        .arg("build")
        .assert()
        .success()
        .stderr(contains("unchanged").or(contains("nothing to compile")));

    // A genuine content change on the same file must still be recompiled.
    std::fs::write(&greeter, format!("{original}\n  goodbye => \"goodbye\"\n")).unwrap();

    cli_common::beamtalk()
        .current_dir(project.path())
        .arg("build")
        .assert()
        .success()
        // Only `src/Greeter.bt` is a build source in this fixture (the test
        // file under `test/` isn't part of `beamtalk build`'s source set),
        // so a genuine change to it recompiles the project's one file —
        // i.e. NOT the "all unchanged" no-op message from the touch above.
        .stderr(contains("unchanged").not());
}

/// Acceptance criterion: an unchanged file's previously-known
/// diagnostics must still be reported on every `build` invocation, not just
/// the one that first recompiled it. Skipping diagnostic computation
/// entirely for an unchanged file would let a real diagnostic (even a
/// non-fatal `Hint`, as here) show once and then silently vanish from
/// every subsequent plain `build` until something forced a full recompile.
#[test]
fn build_replays_diagnostics_for_unchanged_file_on_every_run() {
    let project = cli_common::fixture_project();
    let greeter = project.path().join("src/Greeter.bt");
    let original = std::fs::read_to_string(&greeter).unwrap();
    // A DNU is only a `Hint` (non-fatal) — the build must still succeed both
    // times, exercising the exact "shown once, then vanishes" trap this test
    // guards against, rather than an error that would fail the build outright.
    std::fs::write(
        &greeter,
        format!("{original}\n  typo => 3 fooBarBaz: 1 quux: 2\n"),
    )
    .unwrap();

    // First build actually compiles the file and reports the diagnostic.
    cli_common::beamtalk()
        .current_dir(project.path())
        .arg("build")
        .assert()
        .success()
        .stderr(contains(" has no "));

    // Second build sees no content change and skips recompilation — the
    // diagnostic must still be reported, replayed from the incremental cache.
    cli_common::beamtalk()
        .current_dir(project.path())
        .arg("build")
        .assert()
        .success()
        .stderr(
            contains("unchanged")
                .or(contains("nothing to compile"))
                .and(contains(" has no ")),
        );

    // A third build confirms this isn't a one-time carry-over from the first
    // (changed) build's own in-process state.
    cli_common::beamtalk()
        .current_dir(project.path())
        .arg("build")
        .assert()
        .success()
        .stderr(contains(" has no "));
}

/// A diagnostics-cache miss for an otherwise
/// unchanged file (simulating a fresh sidecar right after upgrading to this
/// feature, corruption, or a version bump) must self-heal within the *same*
/// build — recompiling just that file — rather than silently reporting
/// nothing for it until its content changes or `--force` is used.
#[test]
fn build_recompiles_unchanged_file_on_diagnostics_cache_miss() {
    let project = cli_common::fixture_project();
    let greeter = project.path().join("src/Greeter.bt");
    let original = std::fs::read_to_string(&greeter).unwrap();
    std::fs::write(
        &greeter,
        format!("{original}\n  typo => 3 fooBarBaz: 1 quux: 2\n"),
    )
    .unwrap();

    // First build populates both the beam-hash and diagnostics sidecars.
    cli_common::beamtalk()
        .current_dir(project.path())
        .arg("build")
        .assert()
        .success()
        .stderr(contains(" has no "));

    let diagnostics_cache = project
        .path()
        .join("_build/dev/ebin/.beamtalk-diagnostics-cache.json");
    assert!(
        diagnostics_cache.exists(),
        "expected a diagnostics cache sidecar at {diagnostics_cache:?} after the first build"
    );
    std::fs::remove_file(&diagnostics_cache).unwrap();

    // Second build: the beam-hash cache still says Greeter.bt is unchanged,
    // but the diagnostics cache has no entry for it — this must trigger a
    // real recompile of just that file (not a silent "nothing to compile"
    // that drops the diagnostic).
    cli_common::beamtalk()
        .current_dir(project.path())
        .arg("build")
        .assert()
        .success()
        .stderr(contains(" has no ").and(contains("nothing to compile").not()));

    // Third build: the diagnostics cache is repopulated, so this returns to
    // the normal unchanged/replay path.
    cli_common::beamtalk()
        .current_dir(project.path())
        .arg("build")
        .assert()
        .success()
        .stderr(contains(" has no ").and(contains("unchanged").or(contains("nothing to compile"))));
}

/// BT-4336 (buccaneer-style cache staleness): a byte-identical file must be
/// re-checked when a signature it type-checks against changes in another
/// file. `App.bt` never changes; only `Lib label`'s declared return type
/// does, which makes `App shout -> String` a type error. Before, the second
/// build replayed `App.bt`'s clean cached diagnostics and passed code a
/// REPL `load-project` rejects; only `--force` or `lint
/// --warnings-as-errors` saw the error. A doc-comment-only edit keeps the
/// signature equal and must not rebuild `App.bt`.
#[test]
fn build_rechecks_unchanged_dependent_when_dependency_signature_changes() {
    let project = tempfile::tempdir().expect("create tempdir");
    let root = project.path();
    std::fs::create_dir_all(root.join("src")).expect("mkdir src");
    std::fs::write(
        root.join("beamtalk.toml"),
        "[package]\nname = \"surface_probe\"\nversion = \"0.1.0\"\n\n\
         [diagnostics]\ntype = \"error\"\n",
    )
    .expect("write beamtalk.toml");
    let lib = root.join("src/Lib.bt");
    let write_lib = |doc: &str, return_type: &str, body: &str| {
        std::fs::write(
            &lib,
            format!("Value subclass: Lib\n\n  /// {doc}\n  label -> {return_type} => {body}\n"),
        )
        .expect("write src/Lib.bt");
    };
    write_lib("The label.", "String", "\"x\"");
    std::fs::write(
        root.join("src/App.bt"),
        "Value subclass: App\n\n  shout -> String => Lib new label\n",
    )
    .expect("write src/App.bt");

    let build = || {
        cli_common::beamtalk()
            .current_dir(root)
            .arg("build")
            .assert()
    };
    build().success();

    // Doc-only edit: the signature is unchanged, so `App.bt` is not rebuilt.
    write_lib("The label, documented.", "String", "\"x\"");
    build().success().stderr(contains("Compiling 1 of 2 files"));

    // Signature change with `App.bt` byte-identical: the build must fail.
    write_lib("The label, documented.", "Integer", "1");
    build()
        .failure()
        .stderr(contains("declares return type String, but body returns"));
}

// ---------------------------------------------------------------------------
// E0401/E0402 visibility checks must fire at build time
// ---------------------------------------------------------------------------

#[test]
fn build_fails_with_e0402_for_cross_file_internal_class_leak() {
    // Regression: `current_package` must be threaded into the
    // CLI build path, or `check_class_visibility` silently emits zero
    // diagnostics. Mirrors docs/guide-names-and-visibility.md's
    // TokenBuffer/Parser example — the internal class lives in a *sibling*
    // file from the public method that leaks it, exercising the cross-file
    // package-stamping fix (`ClassHierarchy::stamp_package_on_infos`), not
    // just same-file visibility.
    let project = cli_common::fixture_project();
    std::fs::write(
        project.path().join("src/TokenBuffer.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         internal Object subclass: TokenBuffer\n\
         \x20\x20data => nil\n",
    )
    .unwrap();
    std::fs::write(
        project.path().join("src/Parser.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         Object subclass: Parser\n\
         \x20\x20tokenize: input :: String -> TokenBuffer => nil\n",
    )
    .unwrap();

    cli_common::beamtalk()
        .current_dir(project.path())
        .arg("build")
        .assert()
        .failure()
        // miette word-wraps the message to terminal width, so match the two
        // halves separately rather than the exact single-line string.
        .stderr(
            contains("Internal class 'TokenBuffer' appears in public signature of")
                .and(contains("tokenize:'")),
        );
}

#[test]
fn build_fails_with_e0402_for_internal_type_alias_leak() {
    // Regression (ADR 0108 Semantics): a public type
    // alias whose expansion transitively reaches an internal alias must fail
    // the build with E0402, not just an LSP squiggle.
    let project = cli_common::fixture_project();
    std::fs::write(
        project.path().join("src/Types.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         internal type Priv = Integer\n\
         type Pub = Priv | String\n",
    )
    .unwrap();

    cli_common::beamtalk()
        .current_dir(project.path())
        .arg("build")
        .assert()
        .failure()
        // See the comment in the class-leak test above re: miette wrapping.
        .stderr(
            contains("Internal type alias 'Priv' appears in the expansion of public type alias")
                .and(contains("'Pub'")),
        );
}

// ---------------------------------------------------------------------------
// Genuine cross-package alias collision must be reported once
// ---------------------------------------------------------------------------

#[test]
fn build_reports_genuine_cross_package_alias_collision_exactly_once() {
    // `beamtalk lint` dedupes repeat sightings of a genuine cross-package
    // alias collision across its whole per-file loop. This test proves
    // `beamtalk build` needs no equivalent fix: `execute_build_passes`'s
    // Pass 2 loop (`build.rs`)
    // propagates each file's compile error with `?`, so it stops at the
    // *first* file whose `AliasRegistry::add_pre_loaded` seeding rediscovers
    // the collision — the diagnostic is inherently printed once, then the
    // whole build aborts, rather than surviving to re-diagnose it on every
    // subsequent file the way an error-tolerant pass (like lint) would.
    //
    // `--force` bypasses incremental change detection so every file is a
    // "changed" file, matching the acceptance criterion's "full/clean build,
    // no incremental skip".
    let root = tempfile::tempdir().expect("create tempdir");

    for (pkg, rhs) in [("producer_a", "String"), ("producer_b", "Integer")] {
        let dir = root.path().join(pkg);
        std::fs::create_dir_all(dir.join("src")).unwrap();
        std::fs::write(
            dir.join("beamtalk.toml"),
            format!("[package]\nname = \"{pkg}\"\nversion = \"0.1.0\"\n"),
        )
        .unwrap();
        std::fs::write(dir.join("src/types.bt"), format!("type Shared = {rhs}\n")).unwrap();
    }

    let consumer_dir = root.path().join("consumer");
    std::fs::create_dir_all(consumer_dir.join("src")).unwrap();
    std::fs::write(
        consumer_dir.join("beamtalk.toml"),
        "[package]\nname = \"consumer\"\nversion = \"0.1.0\"\n\n\
         [dependencies]\n\
         producer_a = { path = \"../producer_a\" }\n\
         producer_b = { path = \"../producer_b\" }\n",
    )
    .unwrap();
    for i in 1..=5 {
        std::fs::write(
            consumer_dir.join(format!("src/File{i}.bt")),
            format!("Object subclass: File{i}\n  foo => 1\n"),
        )
        .unwrap();
    }

    cli_common::beamtalk()
        .current_dir(&consumer_dir)
        .args(["build", "--force"])
        .assert()
        .failure()
        .stderr(contains("Pre-loaded type alias `Shared` collides"))
        // Count on a short, unwrapped prefix rather than the full sentence —
        // miette word-wraps the message to terminal width, so "collides
        // with another type alias" and "of the same name" can land on
        // separate lines and defeat a substring match spanning the wrap.
        .stderr(predicate::function(|out: &str| {
            out.matches("Pre-loaded type alias `Shared` collides")
                .count()
                == 1
        }));
}

/// BT-4022: an FFI call to the package's own `native/*.erl` module must
/// not warn `Unknown Erlang module`, while a genuinely unknown module
/// still does. The fixture has never been built (`_build/` does not exist
/// when the command starts), so this also pins the collection ordering:
/// project-known modules are gathered *after* native compilation, once
/// rebar3/erlc have produced the ebin dirs Pass 2 analysis reads.
#[test]
fn build_knows_own_native_module_but_warns_on_unknown() {
    let project = cli_common::fixture_project();
    std::fs::create_dir_all(project.path().join("native")).expect("mkdir native");
    std::fs::write(
        project.path().join("native/my_nif.erl"),
        "%% Copyright 2026 James Casey\n\
         %% SPDX-License-Identifier: Apache-2.0\n\
         -module(my_nif).\n\
         -moduledoc \"Fixture native module for the BT-4022 build test.\".\n\
         -export([ping/0]).\n\
         -doc \"Returns `pong`.\".\n\
         ping() -> pong.\n",
    )
    .expect("write native/my_nif.erl");
    std::fs::write(
        project.path().join("src/FfiUser.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         native_result := Erlang my_nif ping.\n\
         unknown_result := Erlang definitely_unknown_xyz ping.\n",
    )
    .expect("write src/FfiUser.bt");

    cli_common::beamtalk()
        .current_dir(project.path())
        .arg("build")
        .assert()
        .success()
        .stderr(contains("Unknown Erlang module `definitely_unknown_xyz`"))
        .stderr(contains("Unknown Erlang module `my_nif`").not());
}

/// BT-4225: a path dependency's warnings stay its own (cargo shows none for
/// a dependency) — the `untyped FFI` flood a downstream build printed, and an
/// unknown-module warning, never reach the downstream package's output. That
/// the dependency's FFI calls are typed at all is pinned separately by
/// `dependency_type_registry_loads_dep_stubs_and_otp_specs`.
#[test]
fn build_does_not_show_a_dependencys_warnings() {
    let root = tempfile::tempdir().expect("create tempdir");

    let dep_dir = root.path().join("ffidep");
    std::fs::create_dir_all(dep_dir.join("src")).unwrap();
    std::fs::write(
        dep_dir.join("beamtalk.toml"),
        "[package]\nname = \"ffidep\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    std::fs::write(
        dep_dir.join("src/options.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         sealed typed Value subclass: Options\n  \
           field: items :: List = #()\n\
         \n  \
           named -> Object =>\n    \
             Erlang proplists get_value: #name with: self.items\n\
         \n  \
           probe -> Object =>\n    \
             Erlang definitely_unknown_xyz ping\n",
    )
    .unwrap();

    let consumer_dir = root.path().join("consumer");
    std::fs::create_dir_all(consumer_dir.join("src")).unwrap();
    std::fs::write(
        consumer_dir.join("beamtalk.toml"),
        "[package]\nname = \"consumer\"\nversion = \"0.1.0\"\n\n\
         [dependencies]\n\
         ffidep = { path = \"../ffidep\" }\n",
    )
    .unwrap();
    std::fs::write(
        consumer_dir.join("src/main.bt"),
        "Object subclass: Main\n  run => 1\n",
    )
    .unwrap();

    cli_common::beamtalk()
        .current_dir(&consumer_dir)
        .arg("build")
        .assert()
        .success()
        .stderr(contains("untyped FFI").not())
        .stderr(contains("definitely_unknown_xyz").not());
}

/// BT-7111: a dependency's own `[diagnostics]` table does not apply when it is
/// built for another package. A library with `type = "error"` that gets a new
/// type warning from a newer compiler fails its own build, but not the builds
/// of the packages that depend on it: they cannot change its source.
#[test]
fn a_dependencys_diagnostics_table_does_not_fail_its_users_builds() {
    let root = tempfile::tempdir().expect("create tempdir");
    let package = |name: &str, manifest: &str, file: &str, source: &str| {
        let dir = root.path().join(name);
        std::fs::create_dir_all(dir.join("src")).unwrap();
        std::fs::write(
            dir.join("beamtalk.toml"),
            format!("[package]\nname = \"{name}\"\nversion = \"0.1.0\"\n\n{manifest}"),
        )
        .unwrap();
        std::fs::write(dir.join("src").join(file), source).unwrap();
        dir
    };
    let library = package(
        "strictlib",
        "[diagnostics]\ntype = \"error\"\n",
        "chooser.bt",
        "typed Value subclass: Chooser\n  \
           class first -> Comparable => Chooser new\n",
    );
    let consumer = package(
        "consumer",
        "[dependencies]\nstrictlib = { path = \"../strictlib\" }\n",
        "main.bt",
        "Object subclass: Main\n  run => 1\n",
    );
    let mismatch = "declares return type Comparable";

    cli_common::beamtalk()
        .current_dir(&library)
        .arg("build")
        .assert()
        .failure()
        .stderr(contains(mismatch));
    cli_common::beamtalk()
        .current_dir(&consumer)
        .args(["build", "--warnings-as-errors"])
        .assert()
        .success()
        .stderr(contains(mismatch).not());
}

/// BT-4387: the root package's `class_corpus.json` lists only the root's own
/// classes. MCP loads it alongside every `_build/deps/*/class_corpus.json`,
/// so a dependency class listed by the root too would appear twice.
#[test]
fn build_root_class_corpus_lists_only_its_own_classes() {
    let root = tempfile::tempdir().expect("create tempdir");

    let dep_dir = root.path().join("helperdep");
    std::fs::create_dir_all(dep_dir.join("src")).unwrap();
    std::fs::write(
        dep_dir.join("beamtalk.toml"),
        "[package]\nname = \"helperdep\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    std::fs::write(
        dep_dir.join("src/helper.bt"),
        "Object subclass: Helper\n  assist => 1\n",
    )
    .unwrap();

    let consumer_dir = root.path().join("consumer");
    std::fs::create_dir_all(consumer_dir.join("src")).unwrap();
    std::fs::write(
        consumer_dir.join("beamtalk.toml"),
        "[package]\nname = \"consumer\"\nversion = \"0.1.0\"\n\n\
         [dependencies]\n\
         helperdep = { path = \"../helperdep\" }\n",
    )
    .unwrap();
    std::fs::write(
        consumer_dir.join("src/main.bt"),
        "Helper subclass: Main\n  run => self assist\n",
    )
    .unwrap();

    cli_common::beamtalk()
        .current_dir(&consumer_dir)
        .arg("build")
        .assert()
        .success();

    let corpus_classes = |path: std::path::PathBuf| -> Vec<String> {
        let text = std::fs::read_to_string(&path)
            .unwrap_or_else(|e| panic!("read {}: {e}", path.display()));
        let json: serde_json::Value = serde_json::from_str(&text).unwrap();
        json.as_array()
            .unwrap()
            .iter()
            .map(|c| c["name"].as_str().unwrap().to_string())
            .collect()
    };
    let build = consumer_dir.join("_build");
    let root_classes = corpus_classes(build.join("dev/class_corpus.json"));
    let dep_classes = corpus_classes(build.join("deps/helperdep/class_corpus.json"));
    assert_eq!(root_classes, ["Main"], "root corpus: {root_classes:?}");
    assert_eq!(
        dep_classes,
        ["Helper"],
        "dependency corpus: {dep_classes:?}"
    );

    // What MCP loads: the root corpus, then every dependency's.
    let all: Vec<&String> = root_classes.iter().chain(&dep_classes).collect();
    let unique: std::collections::BTreeSet<&&String> = all.iter().collect();
    assert_eq!(unique.len(), all.len(), "duplicate corpus entries: {all:?}");
}

/// BT-6769: a sealed method cannot be overridden from another file of the same
/// package, nor when the superclass comes from a dependency's compiled package.
/// The dependency is built first, so only its class metadata is read. `check`,
/// `build` and an incremental `build` after the superclass seals the method agree.
#[test]
fn build_rejects_overriding_a_method_sealed_in_another_file_or_dependency() {
    let root = tempfile::tempdir().expect("create tempdir");
    let write_package = |name, deps, files| write_package(root.path(), name, deps, files);

    write_package(
        "sealeddep",
        "",
        &[(
            "dep_base.bt",
            "Object subclass: DepBase\n  sealed frozen => 1\n\n  class sealed make => 1\n",
        )],
    );
    let consumer = write_package(
        "consumer",
        "\n[dependencies]\nsealeddep = { path = \"../sealeddep\" }\n",
        &[
            (
                "local_base.bt",
                "Object subclass: LocalBase\n  answer => 1\n",
            ),
            (
                "local_sub.bt",
                "LocalBase subclass: LocalSub\n  answer => 2\n",
            ),
        ],
    );
    run(&consumer, "build").success();

    // Incremental: only the superclass's file changes.
    let sealed_base = "Object subclass: LocalBase\n  sealed answer => 1\n";
    std::fs::write(consumer.join("src/local_base.bt"), sealed_base).unwrap();
    for command in ["build", "check"] {
        run(&consumer, command)
            .failure()
            .stderr(contains("Cannot override sealed method `answer`"));
    }

    let open_base = "Object subclass: LocalBase\n  answer => 1\n";
    std::fs::write(consumer.join("src/local_base.bt"), open_base).unwrap();
    for (method, selector) in [("frozen => 2", "frozen"), ("class make => 2", "make")] {
        std::fs::write(
            consumer.join("src/dep_sub.bt"),
            format!("DepBase subclass: DepSub\n  {method}\n"),
        )
        .unwrap();
        for command in ["build", "check"] {
            run(&consumer, command)
                .failure()
                .stderr(contains(format!(
                    "Cannot override sealed method `{selector}`"
                )))
                .stderr(contains("sealeddep"));
        }
    }
}

/// BT-6731: whether a dependency's class can add fields at run time reaches the
/// package that uses it, through the dependency's compiled metadata. A subclass
/// of one that can is not checked for undeclared fields; of one that cannot, it is.
#[test]
fn undeclared_field_check_knows_which_dependency_classes_can_add_fields() {
    let root = tempfile::tempdir().expect("create tempdir");
    write_package(
        root.path(),
        "fielddep",
        "",
        &[
            (
                "dep_open.bt",
                "Actor subclass: DepOpen\n  state: n :: Integer = 0\n  \
                 fill => self fieldAt: #extra put: 1\n",
            ),
            (
                "dep_closed.bt",
                "Actor subclass: DepClosed\n  state: n :: Integer = 0\n  fill => self.n := 1\n",
            ),
        ],
    );
    let consumer = write_package(
        root.path(),
        "consumer",
        "\n[dependencies]\nfielddep = { path = \"../fielddep\" }\n",
        &[(
            "open_sub.bt",
            "DepOpen subclass: OpenSub\n  extra => self.extra\n",
        )],
    );
    for command in ["build", "check", "lint"] {
        run(&consumer, command).success();
    }

    std::fs::write(
        consumer.join("src/closed_sub.bt"),
        "DepClosed subclass: ClosedSub\n  extra => self.extra\n",
    )
    .unwrap();
    for command in ["build", "check"] {
        run(&consumer, command)
            .failure()
            .stderr(contains("unknown field `extra` on `ClosedSub`"))
            .stderr(contains("on `OpenSub`").not());
    }
}

/// BT-7391 (ADR 0071): another package can't name an `internal` field of a dependency's
/// class, and a field that becomes internal rebuilds and refuses the code that used it.
#[test]
fn an_internal_field_of_a_dependency_is_refused_also_in_an_incremental_build() {
    let root = tempfile::tempdir().expect("create tempdir");
    let template = |modifier: &str| {
        format!(
            "typed Value subclass: Template\n  field: name :: String = \"none\"\n  \
             {modifier}field: nodes :: List(Integer) = #()\n  size -> Integer => self.nodes size\n"
        )
    };
    let dep = write_package(
        root.path(),
        "templates",
        "",
        &[("template.bt", &template(""))],
    );
    let consumer = write_package(
        root.path(),
        "consumer",
        "\n[dependencies]\ntemplates = { path = \"../templates\" }\n",
        &[
            (
                "reader.bt",
                "Object subclass: Reader\n  read: t :: Template => t nodes\n",
            ),
            (
                "maker.bt",
                "Object subclass: Maker\n  make -> Integer => (Template name: \"x\" nodes: #()) size\n",
            ),
        ],
    );
    run(&consumer, "build").success();

    std::fs::write(dep.join("src/template.bt"), template("internal ")).unwrap();
    run(&consumer, "build").failure();
    run(&consumer, "check")
        .failure()
        .stderr(contains(
            "Method 'nodes' is internal to package 'templates' and cannot be called from 'consumer'",
        ))
        .stderr(contains("Method 'name:nodes:' is internal to package 'templates'"))
        .stderr(contains("Use 'name:' instead"));

    // The constructor over the public fields, which the class has only now, and a
    // subclass, whose own checks know the field from the compiled class only.
    std::fs::write(
        consumer.join("src/maker.bt"),
        "Object subclass: Maker\n  make -> Integer => (Template name: \"x\") size\n",
    )
    .unwrap();
    std::fs::write(
        consumer.join("src/reader.bt"),
        "Template subclass: Reader\n  read -> Object => self.nodes\n",
    )
    .unwrap();
    run(&consumer, "build").failure().stderr(contains(
        "Field 'nodes' is internal to package 'templates' and cannot be used from 'consumer'",
    ));
    std::fs::write(
        consumer.join("src/reader.bt"),
        "Template subclass: Reader\n  read -> Integer => self size\n",
    )
    .unwrap();
    run(&consumer, "build").success();
}

// ---------------------------------------------------------------------------
// Helpers
// ---------------------------------------------------------------------------

/// Writes the package `name`, with `deps` after its `[package]` table and `files` in `src`.
fn write_package(
    root: &std::path::Path,
    name: &str,
    deps: &str,
    files: &[(&str, &str)],
) -> std::path::PathBuf {
    let dir = root.join(name);
    std::fs::create_dir_all(dir.join("src")).unwrap();
    std::fs::write(
        dir.join("beamtalk.toml"),
        format!("[package]\nname = \"{name}\"\nversion = \"0.1.0\"\n{deps}"),
    )
    .unwrap();
    for (file, source) in files {
        std::fs::write(dir.join("src").join(file), source).unwrap();
    }
    dir
}

/// Runs `beamtalk <command>` in the package at `dir`.
fn run(dir: &std::path::Path, command: &str) -> assert_cmd::assert::Assert {
    cli_common::beamtalk()
        .current_dir(dir)
        .arg(command)
        .assert()
}

fn find_first_beam(root: &std::path::Path) -> Option<std::path::PathBuf> {
    let mut stack = vec![root.to_path_buf()];
    while let Some(dir) = stack.pop() {
        let Ok(entries) = std::fs::read_dir(&dir) else {
            continue;
        };
        for entry in entries.flatten() {
            let path = entry.path();
            if path.is_dir() {
                stack.push(path);
            } else if path.extension().is_some_and(|e| e == "beam") {
                return Some(path);
            }
        }
    }
    None
}

// ---------------------------------------------------------------------------
// ADR 0070 Phase 2: `pkg@Class` qualifiers must name a known package
// ---------------------------------------------------------------------------

/// A package `qualifier_consumer` that declares one path dependency
/// (`qualifier_dep`) and whose `src/App.bt` references `{qualified}`.
fn qualifier_project(qualified: &str) -> tempfile::TempDir {
    qualifier_project_with_app(&format!(
        "Object subclass: App\n  make => {qualified} new\n"
    ))
}

/// [`qualifier_project`] with `source` as `src/App.bt`.
fn qualifier_project_with_app(source: &str) -> tempfile::TempDir {
    let root = tempfile::tempdir().expect("create tempdir");

    let dep = root.path().join("qualifier_dep");
    std::fs::create_dir_all(dep.join("src")).unwrap();
    std::fs::write(
        dep.join("beamtalk.toml"),
        "[package]\nname = \"qualifier_dep\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    std::fs::write(
        dep.join("src/Widget.bt"),
        "Value subclass: Widget\n  size -> Integer => 1\n",
    )
    .unwrap();

    let app = root.path().join("app");
    std::fs::create_dir_all(app.join("src")).unwrap();
    std::fs::write(
        app.join("beamtalk.toml"),
        "[package]\nname = \"qualifier_consumer\"\nversion = \"0.1.0\"\n\n\
         [dependencies]\n\
         qualifier_dep = { path = \"../qualifier_dep\" }\n",
    )
    .unwrap();
    std::fs::write(app.join("src/App.bt"), source).unwrap();
    root
}

/// BT-7398: `pkg@Class` as a type, in an annotation and a type pattern.
#[test]
fn a_package_qualified_type_builds_runs_and_is_checked() {
    let root = qualifier_project_with_app(
        "Object subclass: App\n\n  \
         class sizeOf: w :: qualifier_dep@Widget -> stdlib@Integer => w size\n\n  \
         class kind: x :: Object -> String =>\n    \
         x match: [\n      _ :: qualifier_dep@Widget -> \"widget\";\n      _ -> \"other\"\n    ]\n",
    );
    let app = root.path().join("app");
    std::fs::create_dir_all(app.join("test")).unwrap();
    std::fs::write(
        app.join("test/app_test.bt"),
        "TestCase subclass: AppTest\n\n  \
         testTypes =>\n    \
         w :: qualifier_dep@Widget := qualifier_dep@Widget new\n    \
         self assert: (App sizeOf: w) equals: 1\n    \
         self assert: (App kind: w) equals: \"widget\"\n    \
         self assert: (App kind: 1) equals: \"other\"\n",
    )
    .unwrap();
    cli_common::beamtalk()
        .current_dir(&app)
        .arg("test")
        .assert()
        .success()
        .stdout(contains("1 passed"));

    // BT-7434: `beamtalk run` says that the package is wrong.
    cli_common::beamtalk()
        .current_dir(&app)
        .args(["run", "qualifier_dep@App", "go"])
        .assert()
        .failure()
        .stderr(contains(
            "No class is called `qualifier_dep@App`.\n\
             Hint: The loaded class App is not from package 'qualifier_dep'",
        ));

    // An unknown class of a known package is an error, as a type and in an expression.
    for method in [
        "class sizeOf: w :: qualifier_dep@Gadget -> Integer => w size",
        "class make => qualifier_dep@Gadget new",
    ] {
        std::fs::write(
            app.join("src/App.bt"),
            format!("Object subclass: App\n  {method}\n"),
        )
        .unwrap();
        cli_common::beamtalk()
            .current_dir(&app)
            .arg("check")
            .assert()
            .failure()
            .stderr(contains("No class is called").and(contains("qualifier_dep@Gadget")));
    }
}

#[test]
fn build_and_check_reject_unknown_package_qualifier() {
    let root = qualifier_project("nosuchpkg@Widget");
    let app = root.path().join("app");
    for command in ["build", "check"] {
        cli_common::beamtalk()
            .current_dir(&app)
            .arg(command)
            .assert()
            .failure()
            // miette escapes the quotes, so match the unquoted parts.
            .stderr(contains("Unknown package").and(contains("nosuchpkg@Widget")));
    }
}

#[test]
fn lint_reports_unknown_package_qualifier() {
    // `lint` prints compile-class errors but keeps its own exit-code rule
    // (non-zero only for lint findings), so assert the diagnostic, not the
    // exit status.
    let root = qualifier_project("nosuchpkg@Widget");
    cli_common::beamtalk()
        .current_dir(root.path().join("app"))
        .arg("lint")
        .assert()
        .stderr(contains("Unknown package").and(contains("nosuchpkg@Widget")));
}

#[test]
fn build_check_and_lint_accept_declared_current_and_stdlib_package_qualifiers() {
    for qualified in [
        "qualifier_dep@Widget",
        "qualifier_consumer@App",
        "stdlib@Object",
    ] {
        let root = qualifier_project(qualified);
        let app = root.path().join("app");
        for args in [&["build"][..], &["check"][..], &["lint"][..]] {
            cli_common::beamtalk()
                .current_dir(&app)
                .args(args)
                .assert()
                .stderr(contains("Unknown package").not());
        }
    }
}

#[test]
fn dependency_qualifiers_are_checked_against_the_dependencys_own_packages() {
    // root `app` -> `mid` -> `leaf`. `mid` names `leaf@Leaf` (its own
    // dependency, which the root does not declare), `mid@Mid` and
    // `stdlib@Object`; none may fail the root's build.
    let root = tempfile::tempdir().expect("create tempdir");
    let package = |name: &str, class: &str, deps: &str, source: &str| {
        let dir = root.path().join(name);
        std::fs::create_dir_all(dir.join("src")).unwrap();
        std::fs::write(
            dir.join("beamtalk.toml"),
            format!("[package]\nname = \"{name}\"\nversion = \"0.1.0\"\n\n[dependencies]\n{deps}"),
        )
        .unwrap();
        std::fs::write(dir.join(format!("src/{class}.bt")), source).unwrap();
    };
    package("leaf", "Leaf", "", "Object subclass: Leaf\n  size => 1\n");
    package(
        "mid",
        "Mid",
        "leaf = { path = \"../leaf\" }\n",
        "Object subclass: Mid\n  a => leaf@Leaf\n  b => mid@Mid\n  c => stdlib@Object\n",
    );
    package(
        "app",
        "App",
        "mid = { path = \"../mid\" }\n",
        "Object subclass: App\n  make => mid@Mid\n",
    );

    cli_common::beamtalk()
        .current_dir(root.path().join("app"))
        .arg("build")
        .assert()
        .success();
}

/// Collects every `.beam` under `<project>/_build`, keyed by path relative to
/// the project, with its bytes.
fn collect_beams(project: &std::path::Path) -> std::collections::BTreeMap<String, Vec<u8>> {
    fn walk(
        root: &std::path::Path,
        dir: &std::path::Path,
        out: &mut std::collections::BTreeMap<String, Vec<u8>>,
    ) {
        for entry in std::fs::read_dir(dir).expect("read_dir") {
            let path = entry.expect("dir entry").path();
            if path.is_dir() {
                walk(root, &path, out);
            } else if path.extension().is_some_and(|e| e == "beam") {
                let rel = path
                    .strip_prefix(root)
                    .expect("under root")
                    .to_string_lossy()
                    .replace('\\', "/");
                out.insert(rel, std::fs::read(&path).expect("read beam"));
            }
        }
    }
    let mut out = std::collections::BTreeMap::new();
    walk(project, &project.join("_build"), &mut out);
    out
}

/// BT-4940: the same project built in two different directories gives
/// byte-identical `.beam` files, and no `.beam` carries the absolute path of
/// the directory it was built in (reproducible, no build-machine leak).
#[test]
fn build_is_reproducible_across_directories_and_embeds_no_absolute_path() {
    let a = cli_common::fixture_project();
    let b = cli_common::fixture_project();
    for project in [&a, &b] {
        cli_common::beamtalk()
            .current_dir(project.path())
            .arg("build")
            .assert()
            .success();
    }
    let beams_a = collect_beams(a.path());
    let beams_b = collect_beams(b.path());
    assert!(!beams_a.is_empty(), "expected .beam output from the build");
    assert_eq!(
        beams_a.keys().collect::<Vec<_>>(),
        beams_b.keys().collect::<Vec<_>>(),
        "both builds must produce the same set of .beam files"
    );
    for (name, bytes_a) in &beams_a {
        assert!(
            beams_b.get(name) == Some(bytes_a),
            "{name} differs between the two build directories"
        );
    }
    // Compressed chunks hide literals, so check the raw bytes of the
    // directory name as well as what `beam_lib` reports for attributes.
    let needle_a = a.path().to_string_lossy().into_owned();
    for (name, bytes) in &beams_a {
        assert!(
            !bytes
                .windows(needle_a.len())
                .any(|w| w == needle_a.as_bytes()),
            "{name} embeds the absolute build path {needle_a}"
        );
    }
}

/// BT-4940: a path dependency embeds a path relative to *its own* package
/// root (`src/DepThingBt4940.bt`), not relative to the consuming project and not
/// absolute. Dependency beams are found by name under `_build`.
#[test]
fn dependency_beam_embeds_path_relative_to_its_own_package_root() {
    let root = tempfile::tempdir().unwrap();
    let dep_dir = root.path().join("dep_pkg");
    std::fs::create_dir_all(dep_dir.join("src")).unwrap();
    std::fs::write(
        dep_dir.join("beamtalk.toml"),
        "[package]\nname = \"dep_pkg\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    std::fs::write(
        dep_dir.join("src/DepThingBt4940.bt"),
        "Value subclass: DepThingBt4940\n  answer => 1\n",
    )
    .unwrap();
    let app_dir = root.path().join("app");
    std::fs::create_dir_all(app_dir.join("src")).unwrap();
    std::fs::write(
        app_dir.join("beamtalk.toml"),
        "[package]\nname = \"app\"\nversion = \"0.1.0\"\n\n\
         [dependencies]\ndep_pkg = { path = \"../dep_pkg\" }\n",
    )
    .unwrap();
    std::fs::write(
        app_dir.join("src/AppThingBt4940.bt"),
        "Value subclass: AppThingBt4940\n  answer => 2\n",
    )
    .unwrap();

    cli_common::beamtalk()
        .current_dir(&app_dir)
        .arg("build")
        .assert()
        .success();

    let beams = collect_beams(&app_dir);
    let (dep_name, dep_bytes) = beams
        .iter()
        .find(|(name, _)| name.contains("dep_thing_bt4940"))
        .expect("dependency beam under _build");
    let contains =
        |hay: &[u8], needle: &str| hay.windows(needle.len()).any(|w| w == needle.as_bytes());
    assert!(
        contains(dep_bytes, "src/DepThingBt4940.bt"),
        "{dep_name} should embed its package-relative path"
    );
    assert!(
        !contains(dep_bytes, "dep_pkg/src/DepThingBt4940.bt"),
        "{dep_name} must not be relative to the consuming project or absolute"
    );
    // The runtime finds the dependency's sources through a marker beside its
    // beams (not inside them): it names the dependency's package root.
    let marker = app_dir.join("_build/deps/dep_pkg/ebin/.beamtalk-source-root");
    let recorded = std::fs::read_to_string(&marker).expect("source-root marker");
    // BT-4957: line 1 is relative to the ebin dir (survives a moved tree),
    // line 2 absolute.
    let mut lines = recorded.lines();
    let (rel, abs) = (lines.next().unwrap(), lines.next().unwrap());
    let want = std::fs::canonicalize(&dep_dir).unwrap();
    let ebin = marker.parent().unwrap();
    assert!(
        std::path::Path::new(rel).is_relative(),
        "line 1 must be relative: {rel}"
    );
    assert_eq!(
        std::fs::canonicalize(ebin.join(rel)).unwrap(),
        want,
        "relative line must name the dependency's package root"
    );
    assert_eq!(
        std::fs::canonicalize(abs).unwrap(),
        want,
        "absolute line must name the dependency's package root"
    );
    let root_str = root.path().to_string_lossy().into_owned();
    for (name, bytes) in &beams {
        assert!(!contains(bytes, &root_str), "{name} embeds {root_str}");
    }
}

// ---------------------------------------------------------------------------
// BT-4961: a subclass of a `native:` actor must declare its own `native:`
// ---------------------------------------------------------------------------

/// Writes package `name` with one `src/<class>.bt` file per `(class, source)`.
fn write_native_package(
    root: &std::path::Path,
    name: &str,
    deps: &str,
    files: &[(&str, &str)],
) -> std::path::PathBuf {
    let dir = root.join(name);
    std::fs::create_dir_all(dir.join("src")).unwrap();
    std::fs::write(
        dir.join("beamtalk.toml"),
        format!("[package]\nname = \"{name}\"\nversion = \"0.1.0\"\n\n[dependencies]\n{deps}"),
    )
    .unwrap();
    for (class, source) in files {
        std::fs::write(dir.join(format!("src/{class}.bt")), source).unwrap();
    }
    dir
}

const BT4961_PARENT: &str =
    "Actor subclass: Bt4961Counter native: bt4961_backing\n  get -> Integer => self delegate\n";

#[test]
fn build_rejects_subclass_of_native_actor_without_native_same_package() {
    let root = tempfile::tempdir().unwrap();
    let app = write_native_package(
        root.path(),
        "app",
        "",
        &[
            ("Bt4961Counter", BT4961_PARENT),
            (
                "Bt4961Sub",
                "Bt4961Counter subclass: Bt4961Sub\n  extra => 1\n",
            ),
        ],
    );
    cli_common::beamtalk()
        .current_dir(&app)
        .arg("build")
        .assert()
        .failure()
        .stderr(contains("subclasses the").and(contains("Bt4961Counter")));
}

#[test]
fn build_rejects_subclass_of_native_actor_from_a_dependency() {
    let root = tempfile::tempdir().unwrap();
    write_native_package(root.path(), "dep", "", &[("Bt4961Counter", BT4961_PARENT)]);
    let app = write_native_package(
        root.path(),
        "app",
        "dep = { path = \"../dep\" }\n",
        &[(
            "Bt4961Sub",
            "Bt4961Counter subclass: Bt4961Sub\n  extra => 1\n",
        )],
    );
    cli_common::beamtalk()
        .current_dir(&app)
        .arg("build")
        .assert()
        .failure()
        .stderr(contains("subclasses the").and(contains("Bt4961Counter")));
}

#[test]
fn build_accepts_subclass_of_dependency_native_actor_that_redeclares_native() {
    let root = tempfile::tempdir().unwrap();
    write_native_package(root.path(), "dep", "", &[("Bt4961Counter", BT4961_PARENT)]);
    let app = write_native_package(
        root.path(),
        "app",
        "dep = { path = \"../dep\" }\n",
        &[(
            "Bt4961Sub",
            "Bt4961Counter subclass: Bt4961Sub native: bt4961_other\n  more -> Integer => self delegate\n",
        )],
    );
    cli_common::beamtalk()
        .current_dir(&app)
        .arg("build")
        .assert()
        .success();
}

// ---------------------------------------------------------------------------
// BT-4964: the same rule for `Value` / `Object` native classes
// ---------------------------------------------------------------------------

const BT4964_PARENT: &str =
    "Value subclass: Bt4964Box native: bt4964_backing\n  size -> Integer => self delegate\n";

#[test]
fn build_rejects_value_subclass_of_native_class_from_a_dependency() {
    let root = tempfile::tempdir().unwrap();
    write_native_package(root.path(), "dep", "", &[("Bt4964Box", BT4964_PARENT)]);
    let app = write_native_package(
        root.path(),
        "app",
        "dep = { path = \"../dep\" }\n",
        &[("Bt4964Sub", "Bt4964Box subclass: Bt4964Sub\n  extra => 1\n")],
    );
    cli_common::beamtalk()
        .current_dir(&app)
        .arg("build")
        .assert()
        .failure()
        .stderr(contains("subclasses the `native:` class").and(contains("Bt4964Box")));
}

#[test]
fn build_accepts_value_subclass_of_dependency_native_class_that_redeclares_native() {
    let root = tempfile::tempdir().unwrap();
    write_native_package(root.path(), "dep", "", &[("Bt4964Box", BT4964_PARENT)]);
    let app = write_native_package(
        root.path(),
        "app",
        "dep = { path = \"../dep\" }\n",
        &[(
            "Bt4964Sub",
            "Bt4964Box subclass: Bt4964Sub native: bt4964_other\n  more -> Integer => self delegate\n",
        )],
    );
    cli_common::beamtalk()
        .current_dir(&app)
        .arg("build")
        .assert()
        .success();
}

/// BT-5561 (beamtalk-uat `clean --all removes the whole _build directory,
/// never source`): after a real build, `clean --all` exits 0 with nothing on
/// stderr, `_build/` is gone (its lock file included, on Windows too), and
/// every source file is untouched.
#[test]
fn clean_all_after_build_removes_the_whole_build_dir_and_no_source() {
    let project = cli_common::fixture_project();
    cli_common::beamtalk()
        .current_dir(project.path())
        .arg("build")
        .assert()
        .success();
    let build_dir = project.path().join("_build");
    assert!(build_dir.is_dir(), "build made no _build/");
    let sources = cli_common::tree_snapshot(project.path(), &["_build"]);

    let out = cli_common::beamtalk()
        .current_dir(project.path())
        .args(["clean", "--all"])
        .output()
        .expect("run beamtalk clean --all");
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert!(out.status.success(), "clean --all failed: {stderr}");
    assert_eq!(stderr, "", "clean --all wrote to stderr");
    assert!(
        !build_dir.exists(),
        "_build/ should be gone; left: {:?}",
        cli_common::tree_snapshot(&build_dir, &[])
            .into_iter()
            .map(|(path, _)| path)
            .collect::<Vec<_>>()
    );
    assert!(
        cli_common::tree_snapshot(project.path(), &[]) == sources,
        "clean --all changed something outside _build/"
    );
}

/// BT-5785: unknown keys in a *dependency's* `beamtalk.toml` are ignored
/// with one user-visible warning per dependency and key
/// (docs/beamtalk-packages.md) — on a default `beamtalk build`'s stderr, not
/// only under `-v` — naming the dependency's manifest, even though a build
/// reads that manifest several times. stdout stays empty.
#[test]
fn build_warns_once_per_unknown_key_in_a_dependency_manifest() {
    let root = tempfile::tempdir().expect("create tempdir");
    let dep = root.path().join("newer_dep");
    std::fs::create_dir_all(dep.join("src")).unwrap();
    std::fs::write(
        dep.join("beamtalk.toml"),
        "[package]\nname = \"newer_dep\"\nversion = \"0.1.0\"\n\
         future-package-key = \"from a newer beamtalk\"\n\n\
         [future-table]\nsetting = 1\n",
    )
    .unwrap();
    std::fs::write(
        dep.join("src/newer_thing.bt"),
        "Object subclass: NewerThing\n",
    )
    .unwrap();

    let app = root.path().join("app");
    std::fs::create_dir_all(app.join("src")).unwrap();
    std::fs::write(
        app.join("beamtalk.toml"),
        "[package]\nname = \"app\"\nversion = \"0.1.0\"\n\n\
         [dependencies]\nnewer_dep = { path = \"../newer_dep\" }\n",
    )
    .unwrap();
    std::fs::write(app.join("src/app_thing.bt"), "Object subclass: AppThing\n").unwrap();

    let output = cli_common::beamtalk()
        .current_dir(&app)
        .arg("build")
        .output()
        .expect("run beamtalk build");
    let stderr = String::from_utf8_lossy(&output.stderr).replace('\\', "/");
    assert!(output.status.success(), "build failed:\n{stderr}");
    assert!(output.stdout.is_empty(), "stdout must stay empty");
    for key in ["future-package-key", "future-table"] {
        let warned = stderr
            .lines()
            .filter(|l| {
                l.starts_with("warning:")
                    && l.contains(key)
                    && l.contains("newer_dep/beamtalk.toml")
            })
            .count();
        assert_eq!(
            warned, 1,
            "expected one warning about `{key}` naming newer_dep/beamtalk.toml:\n{stderr}"
        );
    }
}

/// BT-5881: a `uses:` clause naming a requirements-only protocol declared in
/// another source file of the package builds. The user's file name sorts both
/// before and after the protocol's, since file order must not matter.
#[test]
fn build_resolves_requirements_only_protocol_from_another_file_bt_5881() {
    for class in ["Ant", "Zebra"] {
        let project = cli_common::fixture_project();
        let src = project.path().join("src");
        std::fs::write(
            src.join("Speaker.bt"),
            "// Copyright 2026 James Casey\n\
             // SPDX-License-Identifier: Apache-2.0\n\
             \n\
             Protocol define: Speaker\n\
             \x20\x20greet -> String\n",
        )
        .unwrap();
        std::fs::write(
            src.join(format!("{class}.bt")),
            format!(
                "// Copyright 2026 James Casey\n\
                 // SPDX-License-Identifier: Apache-2.0\n\
                 \n\
                 Object subclass: {class}\n\
                 \x20\x20uses: Speaker\n\
                 \n\
                 \x20\x20greet -> String => \"...\"\n"
            ),
        )
        .unwrap();

        cli_common::beamtalk()
            .current_dir(project.path())
            .arg("build")
            .assert()
            .success()
            .stderr(contains("unknown protocol").not());
    }
}

/// BT-6808: a build that changes nothing leaves the native beams of the package and
/// its dependencies alone, and a node running from the same `_build` can load them at
/// every moment of a build, also of one that writes them again.
#[test]
fn a_node_can_load_a_dependencys_native_module_while_builds_run() {
    let root = tempfile::tempdir().expect("tempdir");
    write_native_package(
        root.path(),
        "dep",
        "",
        &[("Bt6808Dep", "Object subclass: Bt6808Dep\n")],
    );
    let app = write_native_package(
        root.path(),
        "app",
        "dep = { path = \"../dep\" }\n",
        &[("Bt6808App", "Object subclass: Bt6808App\n")],
    );
    let native = root.path().join("dep/native");
    std::fs::create_dir_all(native.join("include")).expect("mkdir native");
    let header = native.join("include/bt6808.hrl");
    std::fs::write(&header, "-define(VALUE, 1).\n").expect("write header");
    std::fs::write(
        native.join("bt6808_native.erl"),
        "-module(bt6808_native).\n-include(\"bt6808.hrl\").\n\
         -export([value/0]).\nvalue() -> ?VALUE.\n",
    )
    .expect("write native module");
    let build = || {
        cli_common::beamtalk()
            .current_dir(&app)
            .arg("build")
            .assert()
            .success();
    };
    build();

    let ebin = app.join("_build/dev/native/ebin");
    let beam = ebin.join("bt6808_native.beam");
    let first = std::fs::read(&beam).expect("read beam");
    let stop = root.path().join("stop");
    let node = std::process::Command::new("erl")
        .args(["-noshell", "-pa"])
        .arg(&ebin)
        .args([
            "-eval",
            "Stop = os:getenv(\"BT6808_STOP\"), \
             Loop = fun(Self) -> \
                 code:purge(bt6808_native), \
                 case code:load_file(bt6808_native) of \
                     {module, _} -> \
                         case filelib:is_file(Stop) of \
                             true -> halt(0); \
                             false -> Self(Self) \
                         end; \
                     Error -> io:format(\"~p\", [Error]), halt(1) \
                 end \
             end, \
             Loop(Loop).",
        ])
        .env("BT6808_STOP", &stop)
        .stdout(std::process::Stdio::piped())
        .spawn()
        .expect("start erl");

    let written = || std::fs::metadata(&beam).and_then(|m| m.modified()).unwrap();
    let before = written();
    build();
    assert_eq!(
        written(),
        before,
        "an unchanged native beam was written again"
    );
    std::fs::write(&header, "-define(VALUE, 2).\n").expect("write header");
    build();
    assert_ne!(std::fs::read(&beam).expect("read beam"), first);

    std::fs::write(&stop, "").expect("write stop file");
    let output = node.wait_with_output().expect("wait for erl");
    assert!(
        output.status.success(),
        "the node could not load the module: {}",
        String::from_utf8_lossy(&output.stdout)
    );
}

/// A path dependency next to the project whose directory name starts with the
/// project's own (`app` and `app_dep`): `erlc` drops its working directory from a
/// source path without checking that a separator follows, and looked for
/// `_dep/native/...` (BT-6828). A header next to the module is found, and a build
/// with no change compiles nothing.
#[test]
fn a_native_dependency_named_after_the_project_directory_builds() {
    let root = tempfile::tempdir().expect("tempdir");
    write_native_package(
        root.path(),
        "app_dep",
        "",
        &[("Bt6828Dep", "Object subclass: Bt6828Dep\n")],
    );
    let app = write_native_package(
        root.path(),
        "app",
        "app_dep = { path = \"../app_dep\" }\n",
        &[("Bt6828App", "Object subclass: Bt6828App\n")],
    );
    for (package, module) in [("app", "bt6828_own"), ("app_dep", "bt6828_dep")] {
        let native = root.path().join(package).join("native");
        std::fs::create_dir_all(&native).expect("mkdir native");
        std::fs::write(native.join(format!("{module}.hrl")), "-define(VALUE, 1).\n")
            .expect("write header");
        let source = native.join(format!("{module}.erl"));
        std::fs::write(
            &source,
            format!(
                "-module({module}).\n-include(\"{module}.hrl\").\n\
                 -export([value/0]).\nvalue() -> ?VALUE.\n"
            ),
        )
        .expect("write native module");
        // A file as new as the compile is not trusted, so date both back.
        let past = std::time::SystemTime::now() - std::time::Duration::from_mins(1);
        for file in [source, native.join(format!("{module}.hrl"))] {
            std::fs::File::options()
                .write(true)
                .open(file)
                .and_then(|f| f.set_modified(past))
                .expect("date back");
        }
    }
    let build = || {
        cli_common::beamtalk()
            .current_dir(&app)
            .arg("build")
            .assert()
            .success()
    };
    build().stderr(contains("Compiled 2 native Erlang files"));
    let ebin = app.join("_build/dev/native/ebin");
    assert!(ebin.join("bt6828_own.beam").is_file());
    assert!(ebin.join("bt6828_dep.beam").is_file());
    build().stderr(contains("native Erlang file").not());
}

/// A replayed warning from a protocol's method is shown when it fails the
/// build (ADR 0127 §3).
#[test]
fn build_shows_the_replayed_provision_warning_that_fails_it() {
    let dir = tempfile::tempdir().expect("tempdir");
    crate::cli_common::write_files(
        dir.path(),
        &[
            ("beamtalk.toml", &crate::cli_common::manifest("pr", "")),
            (
                "src/greets.bt",
                "Protocol define: Greets\n  greet -> Integer => \"hello\"\n",
            ),
            ("src/alpha.bt", "Object subclass: Alpha\n  uses: Greets\n"),
        ],
    );
    let build = |args: &[&str]| {
        crate::cli_common::beamtalk()
            .current_dir(dir.path())
            .args(args)
            .assert()
    };
    build(&["build"]).success();
    build(&["build", "--warnings-as-errors"])
        .failure()
        .stderr(predicates::str::contains("declares return type Integer"));
}

/// BT-7096: a build that stops at the first of several files says which command
/// lists the errors of all.
#[test]
fn build_that_stops_at_a_file_names_check() {
    let project = cli_common::fixture_project();
    let source = |class: &str| format!("Object subclass: {class}\n  run => [1 + ]\n");
    for class in ["Bad1", "Bad2"] {
        std::fs::write(
            project.path().join("src").join(format!("{class}.bt")),
            source(class),
        )
        .unwrap();
    }
    cli_common::beamtalk()
        .current_dir(project.path())
        .arg("build")
        .assert()
        .failure()
        .stderr(contains("Failed to compile").and(contains("`beamtalk check`")));
}

/// BT-7096: the summary counts lints, which a build does not print; it says what
/// does. And a class tuple of 0.9.0 in native code, which compiles but matches
/// nothing, is a warning in `build` and in `check`.
#[test]
fn build_names_lint_for_its_lints_and_warns_about_old_class_tuples() {
    let project = cli_common::fixture_project();
    let write = |path: &str, text: &str| {
        let path = project.path().join(path);
        std::fs::create_dir_all(path.parent().unwrap()).unwrap();
        std::fs::write(path, text).unwrap();
    };
    write(
        "src/Lints.bt",
        "Object subclass: Lints\n  run -> Integer =>\n    42\n    7\n",
    );
    write(
        "native/old_tuple.erl",
        "-module(old_tuple).\n-export([name/1]).\n\
         name({'$beamtalk_class', Name, _}) -> Name;\nname(_) -> none.\n",
    );
    let run = |command: &str| {
        let output = cli_common::beamtalk()
            .current_dir(project.path())
            .arg(command)
            .output()
            .unwrap();
        let stderr = String::from_utf8(output.stderr).unwrap();
        assert!(output.status.success(), "{stderr}");
        stderr
    };
    let build = run("build");
    assert!(build.contains("1 lint"), "{build}");
    assert!(build.contains("`beamtalk lint` shows"), "{build}");
    for stderr in [build, run("check")] {
        assert!(
            stderr.contains("old_tuple.erl:3:6: this tuple matches no class"),
            "{stderr}"
        );
    }
}
