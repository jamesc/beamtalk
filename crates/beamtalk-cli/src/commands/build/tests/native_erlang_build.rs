// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! ADR 0072 Phase 1: native Erlang compilation during build, and native-module collision detection across the root package and its dependencies.

use super::native::rebar3_program_and_prefix;
use super::*;
use beamtalk_core::build_layout::BuildLayout;
use std::ffi::OsString;
use std::path::Path;

#[test]
fn test_rebar3_path_returns_bundled_when_exists() {
    // When running from the repo root (or with BEAMTALK_RUNTIME_DIR set),
    // rebar3_path() should find the bundled copy at runtime/tools/rebar3.
    let result = rebar3_path();
    // In CI or dev, the bundled rebar3 should be present.
    // If neither bundled nor system rebar3 is available, this test will
    // fail — that's intentional, as it means the vendored copy is missing.
    assert!(
        result.is_ok(),
        "rebar3_path() should find rebar3: {result:?}"
    );

    let path = result.unwrap();
    // When running in the dev repo, the path should be the bundled copy
    assert!(
        path.ends_with("tools/rebar3"),
        "Expected bundled rebar3 path ending in 'tools/rebar3', got: {path:?}"
    );
    // BT-3624: a relative bundled path (e.g. `runtime/tools/rebar3`) breaks
    // `compile_with_rebar3()`, which spawns it via `Command::current_dir` —
    // on Unix a `/`-containing program path resolves *after* the chdir, so a
    // relative path here would be looked up under the wrong directory.
    assert!(
        path.is_absolute(),
        "rebar3_path() must return an absolute path, got: {path:?}"
    );
}

/// BT-5077: the bundled rebar3 is an escript; Windows cannot exec a shebang,
/// so there it must run as `escript <path>`. Unix runs it directly.
#[test]
fn rebar3_bundled_escript_runs_via_escript_on_windows_only() {
    let bundled = Path::new(r"C:\beamtalk\lib\beamtalk\tools\rebar3");
    let (program, prefix) = rebar3_program_and_prefix(bundled, true);
    assert_eq!(program, OsString::from("escript"));
    assert_eq!(prefix, vec![bundled.as_os_str().to_owned()]);

    let (program, prefix) = rebar3_program_and_prefix(bundled, false);
    assert_eq!(program, bundled.as_os_str().to_owned());
    assert!(prefix.is_empty());
}

/// A Windows system rebar3 (`rebar3.cmd` / `rebar3.exe`) is launchable and
/// must not be wrapped in `escript`.
#[test]
fn rebar3_windows_launchers_run_directly() {
    for name in ["rebar3.cmd", "rebar3.EXE", "rebar3.bat"] {
        let path = Path::new(name);
        let (program, prefix) = rebar3_program_and_prefix(path, true);
        assert_eq!(program, path.as_os_str().to_owned(), "{name}");
        assert!(prefix.is_empty(), "{name}");
    }
}

// ---- ADR 0072 Phase 1: native Erlang compilation in build ----

#[test]
fn test_build_without_native_dir_is_unaffected() {
    let env = &beamtalk_cli::env::Env::from_process();
    // Packages without native/ should build exactly as before.
    let temp = TempDir::new().unwrap();
    let project_path = create_test_project(&temp);
    let src_path = project_path.join("src");
    write_test_file(&src_path.join("main.bt"), "main := [42].");
    write_test_file(
        &project_path.join("beamtalk.toml"),
        "[package]\nname = \"no_native\"\nversion = \"0.1.0\"\n",
    );

    let result = build(env, project_path.as_str(), &default_options(), false);

    if let Err(e) = result {
        let error_msg = format!("{e:?}");
        if error_msg.contains("escript not found") {
            eprintln!("Skipping test - escript not installed in CI environment");
            return;
        }
        panic!("Build failed with unexpected error: {e:?}");
    }

    // native ebin should NOT be created
    let test_layout = BuildLayout::new(&project_path);
    let native_ebin = test_layout.native_ebin_dir();
    assert!(
        !native_ebin.exists(),
        "native ebin should not be created when no native/ directory exists"
    );
}

#[test]
fn test_build_prunes_orphaned_native_package_locks() {
    // BT-4549: a lock carrying [[native_package]] entries that nothing in the
    // dependency graph declares (e.g. a dependency dropped its native deps)
    // must be pruned by the build, or the runtime tries to boot them.
    use crate::commands::deps::lockfile::{Lockfile, NativePackageLock};

    let env = &beamtalk_cli::env::Env::from_process();
    let temp = TempDir::new().unwrap();
    let project_path = create_test_project(&temp);
    let src_path = project_path.join("src");
    write_test_file(&src_path.join("main.bt"), "main := [42].");
    write_test_file(
        &project_path.join("beamtalk.toml"),
        "[package]\nname = \"orphan_native\"\nversion = \"0.1.0\"\n",
    );
    let mut lockfile = Lockfile::new();
    lockfile.insert_native(NativePackageLock::hex("gun", "2.1.3", "def456"));
    lockfile.insert_native(NativePackageLock::hex("cowlib", "2.13.0", "abc123"));
    lockfile.write(&project_path).unwrap();

    let result = build(env, project_path.as_str(), &default_options(), false);

    if let Err(e) = result {
        let error_msg = format!("{e:?}");
        if error_msg.contains("escript not found") {
            eprintln!("Skipping test - escript not installed in CI environment");
            return;
        }
        panic!("Build failed with unexpected error: {e:?}");
    }

    assert!(
        Lockfile::collect_hex_dep_names(&project_path)
            .unwrap()
            .is_empty(),
        "orphaned native package locks should be pruned by the build"
    );
}

#[test]
#[ignore = "requires erlc"]
fn test_build_with_native_erlang() {
    let env = &beamtalk_cli::env::Env::from_process();
    // ADR 0072 Phase 1: build should discover and compile native/*.erl files
    let temp = TempDir::new().unwrap();
    let project_path = create_test_project(&temp);
    let src_path = project_path.join("src");

    // Create beamtalk.toml
    write_test_file(
        &project_path.join("beamtalk.toml"),
        "[package]\nname = \"with_native\"\nversion = \"0.1.0\"\n",
    );

    // Create a .bt source file
    write_test_file(&src_path.join("main.bt"), "main := [42].");

    // Create native/ with an Erlang module
    let native_dir = project_path.join("native");
    fs::create_dir(&native_dir).unwrap();
    write_test_file(
        &native_dir.join("hello_native.erl"),
        "-module(hello_native).\n-export([greet/0]).\ngreet() -> <<\"hello\">>.\n",
    );

    let result = build(env, project_path.as_str(), &default_options(), false);
    assert!(result.is_ok(), "Build should succeed: {result:?}");

    // Native BEAM file should exist in _build/dev/native/ebin/
    let test_layout = BuildLayout::new(&project_path);
    let native_beam = test_layout.native_ebin_dir().join("hello_native.beam");
    assert!(
        native_beam.exists(),
        "Native BEAM file should be produced at {native_beam}"
    );

    // Regular .bt BEAM should also exist
    let bt_beam = test_layout.ebin_dir().join("bt@with_native@main.beam");
    assert!(
        bt_beam.exists(),
        "Beamtalk BEAM file should be produced at {bt_beam}"
    );

    // ADR 0072: .app file should include native_modules in env
    let app_file = test_layout.ebin_dir().join("with_native.app");
    assert!(app_file.exists(), "Expected .app file at {app_file}");
    let app_content = fs::read_to_string(&app_file).unwrap();
    assert!(
        app_content.contains("{native_modules, [hello_native]}"),
        "Generated .app should contain native_modules. Got: {app_content}"
    );
}

// ---- ADR 0072 Phase 1: native module collision detection ----

#[test]
fn test_no_collision_single_package_no_native() {
    let env = &beamtalk_cli::env::Env::from_process();
    // Packages without native/ should pass collision check trivially.
    let temp = TempDir::new().unwrap();
    let project_path = create_test_project(&temp);

    let result = check_native_module_collisions(env, &project_path, "test_pkg", &[]);
    assert!(result.is_ok(), "No native dir should pass: {result:?}");
}

#[test]
#[serial_test::parallel(cwd)]
fn test_no_collision_single_package_with_native() {
    let env = &beamtalk_cli::env::Env::from_process();
    // A single package with native modules should not trigger collision.
    let temp = TempDir::new().unwrap();
    let project_path = create_test_project(&temp);
    write_test_file(
        &project_path.join("beamtalk.toml"),
        "[package]\nname = \"my_pkg\"\nversion = \"0.1.0\"\n",
    );

    let native_dir = project_path.join("native");
    fs::create_dir(&native_dir).unwrap();
    write_test_file(
        &native_dir.join("my_helper.erl"),
        "-module(my_helper).\n-export([hello/0]).\nhello() -> ok.\n",
    );

    let result = check_native_module_collisions(env, &project_path, "my_pkg", &[]);
    assert!(result.is_ok(), "Single package should pass: {result:?}");
}

#[test]
#[serial_test::parallel(cwd)]
fn test_collision_between_root_and_dependency() {
    let env = &beamtalk_cli::env::Env::from_process();
    // Root package and a dependency both define the same native module name.
    let temp = TempDir::new().unwrap();
    let project_path = create_test_project(&temp);
    write_test_file(
        &project_path.join("beamtalk.toml"),
        "[package]\nname = \"root_pkg\"\nversion = \"0.1.0\"\n",
    );

    // Root package has native/utils.erl
    let root_native = project_path.join("native");
    fs::create_dir(&root_native).unwrap();
    write_test_file(
        &root_native.join("utils.erl"),
        "-module(utils).\n-export([]).\n",
    );

    // Dependency also has native/utils.erl
    let dep_dir = temp.path().join("dep_pkg");
    fs::create_dir_all(dep_dir.join("native")).unwrap();
    fs::create_dir_all(dep_dir.join("src")).unwrap();
    fs::write(
        dep_dir.join("native").join("utils.erl"),
        "-module(utils).\n-export([]).\n",
    )
    .unwrap();

    let dep_root = Utf8PathBuf::from_path_buf(dep_dir).unwrap();
    let deps = vec![super::super::super::deps::path::ResolvedDependency {
        name: "dep_pkg".to_string(),
        root: dep_root.clone(),
        ebin_path: dep_root.join("ebin"),
        class_module_index: HashMap::new(),
        class_infos: Vec::new(),
        protocol_infos: Vec::new(),
        protocol_defs: Vec::new(),
        protocol_sources: std::collections::HashMap::default(),
        alias_infos: Vec::new(),
        is_direct: true,
        via_chain: Vec::new(),
        stubs_dir: None,
    }];

    let result = check_native_module_collisions(env, &project_path, "root_pkg", &deps);
    assert!(result.is_err(), "Should detect collision");

    let err_msg = format!("{:?}", result.unwrap_err());
    assert!(
        err_msg.contains("utils"),
        "Error should name the conflicting module: {err_msg}"
    );
    assert!(
        err_msg.contains("root_pkg"),
        "Error should name the root package: {err_msg}"
    );
    assert!(
        err_msg.contains("dep_pkg"),
        "Error should name the dependency: {err_msg}"
    );
}

#[test]
#[serial_test::parallel(cwd)]
fn test_collision_between_two_dependencies() {
    let env = &beamtalk_cli::env::Env::from_process();
    // Two dependencies define the same native module name (root has none).
    let temp = TempDir::new().unwrap();
    let project_path = create_test_project(&temp);
    write_test_file(
        &project_path.join("beamtalk.toml"),
        "[package]\nname = \"root_pkg\"\nversion = \"0.1.0\"\n",
    );

    // first_dep has native/shared_mod.erl
    let first_dep_dir = temp.path().join("dep_a");
    fs::create_dir_all(first_dep_dir.join("native")).unwrap();
    fs::create_dir_all(first_dep_dir.join("src")).unwrap();
    fs::write(
        first_dep_dir.join("native").join("shared_mod.erl"),
        "-module(shared_mod).\n-export([]).\n",
    )
    .unwrap();

    // second_dep also has native/shared_mod.erl
    let second_dep_dir = temp.path().join("dep_b");
    fs::create_dir_all(second_dep_dir.join("native")).unwrap();
    fs::create_dir_all(second_dep_dir.join("src")).unwrap();
    fs::write(
        second_dep_dir.join("native").join("shared_mod.erl"),
        "-module(shared_mod).\n-export([]).\n",
    )
    .unwrap();

    let first_root = Utf8PathBuf::from_path_buf(first_dep_dir).unwrap();
    let second_root = Utf8PathBuf::from_path_buf(second_dep_dir).unwrap();
    let deps = vec![
        super::super::super::deps::path::ResolvedDependency {
            name: "dep_a".to_string(),
            root: first_root.clone(),
            ebin_path: first_root.join("ebin"),
            class_module_index: HashMap::new(),
            class_infos: Vec::new(),
            protocol_infos: Vec::new(),
            protocol_defs: Vec::new(),
            protocol_sources: std::collections::HashMap::default(),
            alias_infos: Vec::new(),
            is_direct: true,
            via_chain: Vec::new(),
            stubs_dir: None,
        },
        super::super::super::deps::path::ResolvedDependency {
            name: "dep_b".to_string(),
            root: second_root.clone(),
            ebin_path: second_root.join("ebin"),
            class_module_index: HashMap::new(),
            class_infos: Vec::new(),
            protocol_infos: Vec::new(),
            protocol_defs: Vec::new(),
            protocol_sources: std::collections::HashMap::default(),
            alias_infos: Vec::new(),
            is_direct: true,
            via_chain: Vec::new(),
            stubs_dir: None,
        },
    ];

    let result = check_native_module_collisions(env, &project_path, "root_pkg", &deps);
    assert!(result.is_err(), "Should detect collision between deps");

    let err_msg = format!("{:?}", result.unwrap_err());
    assert!(
        err_msg.contains("shared_mod"),
        "Error should name the module: {err_msg}"
    );
    assert!(
        err_msg.contains("dep_a"),
        "Error should name dep_a: {err_msg}"
    );
    assert!(
        err_msg.contains("dep_b"),
        "Error should name dep_b: {err_msg}"
    );
}

#[test]
#[serial_test::parallel(cwd)]
fn test_no_collision_different_native_modules() {
    let env = &beamtalk_cli::env::Env::from_process();
    // Root and dependency have native modules with different names — no collision.
    let temp = TempDir::new().unwrap();
    let project_path = create_test_project(&temp);
    write_test_file(
        &project_path.join("beamtalk.toml"),
        "[package]\nname = \"root_pkg\"\nversion = \"0.1.0\"\n",
    );

    // Root has native/root_utils.erl
    let root_native = project_path.join("native");
    fs::create_dir(&root_native).unwrap();
    write_test_file(
        &root_native.join("root_utils.erl"),
        "-module(root_utils).\n-export([]).\n",
    );

    // Dependency has native/dep_utils.erl
    let dep_dir = temp.path().join("dep_pkg");
    fs::create_dir_all(dep_dir.join("native")).unwrap();
    fs::create_dir_all(dep_dir.join("src")).unwrap();
    fs::write(
        dep_dir.join("native").join("dep_utils.erl"),
        "-module(dep_utils).\n-export([]).\n",
    )
    .unwrap();

    let dep_root = Utf8PathBuf::from_path_buf(dep_dir).unwrap();
    let deps = vec![super::super::super::deps::path::ResolvedDependency {
        name: "dep_pkg".to_string(),
        root: dep_root.clone(),
        ebin_path: dep_root.join("ebin"),
        class_module_index: HashMap::new(),
        class_infos: Vec::new(),
        protocol_infos: Vec::new(),
        protocol_defs: Vec::new(),
        protocol_sources: std::collections::HashMap::default(),
        alias_infos: Vec::new(),
        is_direct: true,
        via_chain: Vec::new(),
        stubs_dir: None,
    }];

    let result = check_native_module_collisions(env, &project_path, "root_pkg", &deps);
    assert!(
        result.is_ok(),
        "Different module names should pass: {result:?}"
    );
}

// ---- BT-5076: native module names vs OTP and the runtime namespace ----

#[test]
#[serial_test::parallel(cwd)]
fn test_native_module_named_like_otp_module_is_rejected() {
    let env = &beamtalk_cli::env::Env::from_process();
    let temp = TempDir::new().unwrap();
    let project_path = create_test_project(&temp);
    let native_dir = project_path.join("native");
    fs::create_dir(&native_dir).unwrap();
    write_test_file(
        &native_dir.join("lists.erl"),
        "-module(lists).\n-export([hello/0]).\nhello() -> ok.\n",
    );

    let err = check_native_module_collisions(env, &project_path, "my_pkg", &[]).unwrap_err();
    let msg = format!("{err:?}")
        .split_whitespace()
        .collect::<Vec<_>>()
        .join(" ")
        .replace("│ ", "");
    assert!(
        msg.contains("'lists'") && msg.contains("same name as an"),
        "{msg}"
    );
}

#[test]
#[serial_test::parallel(cwd)]
fn test_native_module_in_runtime_namespace_is_rejected() {
    let env = &beamtalk_cli::env::Env::from_process();
    let temp = TempDir::new().unwrap();
    let project_path = create_test_project(&temp);
    let native_dir = project_path.join("native");
    fs::create_dir(&native_dir).unwrap();
    write_test_file(
        &native_dir.join("beamtalk_object.erl"),
        "-module(beamtalk_object).\n-export([hello/0]).\nhello() -> ok.\n",
    );

    let err = check_native_module_collisions(env, &project_path, "my_pkg", &[]).unwrap_err();
    let msg = format!("{err:?}")
        .split_whitespace()
        .collect::<Vec<_>>()
        .join(" ")
        .replace("│ ", "");
    assert!(msg.contains("'beamtalk_' namespace"), "{msg}");
}

/// BT-5074: deleting `native/old.erl` must remove `old.beam` from the native
/// ebin, including when it was the last native module.
#[test]
#[ignore = "requires erlc"]
fn test_deleted_native_module_beam_is_removed() {
    let env = &beamtalk_cli::env::Env::from_process();
    let temp = TempDir::new().unwrap();
    let project = create_test_project(&temp);
    write_test_file(
        &project.join("beamtalk.toml"),
        "[package]\nname = \"prune_native\"\nversion = \"0.1.0\"\n",
    );
    write_test_file(&project.join("src/main.bt"), "main := [42].");
    let native = project.join("native");
    fs::create_dir(&native).unwrap();
    for m in ["keep_mod", "old_mod"] {
        write_test_file(
            &native.join(format!("{m}.erl")),
            &format!("-module({m}).\n-export([f/0]).\nf() -> ok.\n"),
        );
    }
    let ebin = BuildLayout::new(&project).native_ebin_dir();
    build(env, project.as_str(), &default_options(), false).unwrap();
    assert!(ebin.join("old_mod.beam").exists());

    fs::remove_file(native.join("old_mod.erl")).unwrap();
    build(env, project.as_str(), &default_options(), false).unwrap();
    assert!(ebin.join("keep_mod.beam").exists());
    assert!(!ebin.join("old_mod.beam").exists(), "stale native beam");

    fs::remove_file(native.join("keep_mod.erl")).unwrap();
    build(env, project.as_str(), &default_options(), false).unwrap();
    assert!(!ebin.join("keep_mod.beam").exists(), "last native beam");
}

/// BT-5074: dropping `[application]` removes the generated callback; an
/// emptied package removes its corpus files.
#[test]
#[ignore = "requires erlc"]
fn test_dropped_application_and_emptied_corpus_are_pruned() {
    let env = &beamtalk_cli::env::Env::from_process();
    let temp = TempDir::new().unwrap();
    let project = create_test_project(&temp);
    let manifest = project.join("beamtalk.toml");
    write_test_file(
        &manifest,
        "[package]\nname = \"prune_app\"\nversion = \"0.1.0\"\n\n[application]\nsupervisor = \"AppSup\"\n",
    );
    write_test_file(
        &project.join("src/app_sup.bt"),
        "Supervisor subclass: AppSup\n\n  childSpecs => #()\n",
    );
    let layout = BuildLayout::new(&project);
    let build_dir = layout.ebin_dir();
    let callback = build_dir.join("beamtalk_prune_app_app.beam");
    let class_corpus = build_dir.parent().unwrap().join("class_corpus.json");
    build(env, project.as_str(), &default_options(), false).unwrap();
    assert!(callback.exists(), "callback generated");
    assert!(class_corpus.exists(), "class corpus generated");

    write_test_file(
        &manifest,
        "[package]\nname = \"prune_app\"\nversion = \"0.1.0\"\n",
    );
    fs::remove_file(project.join("src/app_sup.bt")).unwrap();
    write_test_file(&project.join("src/main.bt"), "main := [42].");
    build(env, project.as_str(), &default_options(), false).unwrap();
    assert!(!callback.exists(), "stale callback beam removed");
    assert!(!build_dir.join("beamtalk_prune_app_app.erl").exists());
    assert!(!class_corpus.exists(), "stale class corpus removed");
}

/// BT-5074: the native ebin is shared by the project and its path
/// dependencies (BT-5072), so pruning must keep a dependency's native beams -
/// on a second build, and after the project's own last native module is gone.
#[test]
#[ignore = "requires erlc"]
fn test_native_prune_keeps_path_dependency_native_beams() {
    let env = &beamtalk_cli::env::Env::from_process();
    let temp = TempDir::new().unwrap();
    let root = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
    let helper = root.join("helper");
    fs::create_dir_all(helper.join("src")).unwrap();
    fs::create_dir_all(helper.join("native")).unwrap();
    write_test_file(
        &helper.join("beamtalk.toml"),
        "[package]\nname = \"helper\"\nversion = \"0.1.0\"\n",
    );
    write_test_file(
        &helper.join("src/helper_thing.bt"),
        "Object subclass: HelperThing\n",
    );
    write_test_file(
        &helper.join("native/helper_native.erl"),
        "-module(helper_native).\n-export([f/0]).\nf() -> ok.\n",
    );

    let app = root.join("app");
    fs::create_dir_all(app.join("src")).unwrap();
    fs::create_dir_all(app.join("native")).unwrap();
    write_test_file(
        &app.join("beamtalk.toml"),
        "[package]\nname = \"app\"\nversion = \"0.1.0\"\n\n[dependencies]\nhelper = { path = \"../helper\" }\n",
    );
    write_test_file(&app.join("src/main.bt"), "main := [42].");
    write_test_file(
        &app.join("native/app_native.erl"),
        "-module(app_native).\n-export([f/0]).\nf() -> ok.\n",
    );

    let ebin = BuildLayout::new(&app).native_ebin_dir();
    build(env, app.as_str(), &default_options(), false).unwrap();
    assert!(ebin.join("app_native.beam").exists());
    assert!(ebin.join("helper_native.beam").exists());

    // Second build prunes against the project's *and* the dependency's modules.
    build(env, app.as_str(), &default_options(), false).unwrap();
    assert!(ebin.join("app_native.beam").exists());
    assert!(
        ebin.join("helper_native.beam").exists(),
        "a path dependency's native beam must survive the prune"
    );

    // The project drops its last native module; the dependency's stays.
    fs::remove_file(app.join("native/app_native.erl")).unwrap();
    build(env, app.as_str(), &default_options(), false).unwrap();
    assert!(!ebin.join("app_native.beam").exists());
    assert!(ebin.join("helper_native.beam").exists());
}
