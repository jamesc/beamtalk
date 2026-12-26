// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-5074: cache-key coverage - native `-spec`s, build-mode flags and a failed
//! erlc batch must not let a later build treat stale output as current.

use super::*;
use beamtalk_core::build_layout::BuildLayout;

#[test]
#[ignore = "requires erlc"]
fn test_changed_native_spec_rechecks_unchanged_caller() {
    let env = &beamtalk_cli::env::Env::from_process();
    let temp = TempDir::new().unwrap();
    let project = create_test_project(&temp);
    write_test_file(
        &project.join("beamtalk.toml"),
        "[package]\nname = \"spec_key\"\nversion = \"0.1.0\"\n",
    );
    write_test_file(&project.join("src/main.bt"), "main := [Erlang foo bar].");
    let native = project.join("native");
    fs::create_dir(&native).unwrap();
    let erl = |ret: &str, body: &str| {
        write_test_file(
            &native.join("foo.erl"),
            &format!("-module(foo).\n-export([bar/0]).\n-spec bar() -> {ret}.\nbar() -> {body}.\n"),
        );
    };

    erl("integer()", "1");
    build(env, project.as_str(), &default_options(), false).unwrap();
    let layout = BuildLayout::new(&project);
    let core = layout.ebin_dir().join("bt@spec_key@main.core");
    assert!(core.exists(), "first build writes {core}");

    // A no-change rebuild must not recompile main.bt.
    fs::remove_file(&core).unwrap();
    build(env, project.as_str(), &default_options(), false).unwrap();
    assert!(
        !core.exists(),
        "an unchanged project must not recompile main.bt"
    );

    // Only the native -spec changes; main.bt is byte-identical.
    erl("binary()", "<<\"x\">>");
    build(env, project.as_str(), &default_options(), false).unwrap();
    assert!(
        core.exists(),
        "a changed native -spec must re-check the .bt caller"
    );
}

/// BT-6099: `--optimize` changes the generated code, and the provenance stamp
/// makes the switch rebuild exactly once in each direction.
#[test]
fn test_switching_optimize_rebuilds_once() {
    let env = &beamtalk_cli::env::Env::from_process();
    let temp = TempDir::new().unwrap();
    let project = create_test_project(&temp);
    write_test_file(
        &project.join("beamtalk.toml"),
        "[package]\nname = \"prof\"\nversion = \"0.1.0\"\n",
    );
    write_test_file(&project.join("src/main.bt"), "main := [1].");
    let core = BuildLayout::new(&project)
        .ebin_dir()
        .join("bt@prof@main.core");
    let dev = default_options();
    let optimized = crate::commands::OptimizeFlag { optimize: true }.apply(default_options());
    assert!(optimized.optimize_beam && !dev.optimize_beam);

    // A sentinel `.core` reappears only when main.bt is recompiled.
    let recompiled = |options: &beamtalk_core::CompilerOptions| {
        let _ = fs::remove_file(&core);
        build(env, project.as_str(), options, false).unwrap();
        core.exists()
    };

    build(env, project.as_str(), &dev, false).unwrap();
    assert!(!recompiled(&dev), "dev after dev: up to date");
    assert!(recompiled(&optimized), "dev -> optimized rebuilds");
    assert!(!recompiled(&optimized), "optimized after optimized: once");
    assert!(recompiled(&dev), "optimized -> dev rebuilds");
    assert!(!recompiled(&dev), "dev after dev: once");
}

#[test]
fn test_registry_fingerprint_tracks_spec_changes_but_not_line_numbers() {
    use beamtalk_core::semantic_analysis::type_checker::{
        FunctionSignature, InferredType, NativeTypeRegistry, TypeProvenance,
    };
    let sig = |ret: &str, line: Option<u32>| FunctionSignature {
        name: "bar".into(),
        arity: 0,
        params: Vec::new(),
        return_type: InferredType::known(ret),
        provenance: TypeProvenance::Extracted,
        line,
        declared: None,
    };
    let reg = |ret: &str, line: Option<u32>| {
        let mut r = NativeTypeRegistry::new();
        r.register_module("foo", vec![sig(ret, line)]);
        r.fingerprint()
    };
    assert_ne!(reg("Integer", Some(3)), reg("String", Some(3)));
    assert_eq!(reg("Integer", Some(3)), reg("Integer", Some(40)));
}

#[test]
fn test_build_flag_change_forces_provenance_rebuild() {
    let temp = TempDir::new().unwrap();
    let project = create_test_project(&temp);
    write_test_file(
        &project.join("beamtalk.toml"),
        "[package]\nname = \"flags\"\nversion = \"0.1.0\"\n",
    );
    write_test_file(&project.join("src/main.bt"), "main := [1].");
    let build_env = setup_build_environment(project.as_str()).unwrap();
    let plain = default_options();
    let prims = beamtalk_core::CompilerOptions {
        allow_primitives: true,
        ..default_options()
    };
    let stdlib = beamtalk_core::CompilerOptions {
        stdlib_mode: true,
        ..default_options()
    };
    // A release or escript build must not reuse beams with development checks.
    let optimized = beamtalk_core::CompilerOptions {
        optimize_beam: true,
        ..default_options()
    };

    fs::create_dir_all(build_env.layout.stamp_path().parent().unwrap()).unwrap();
    crate::commands::build_stamp::write_stamp_with_flags(
        &build_env.layout.stamp_path(),
        crate::commands::build_stamp::current_otp_version(),
        &env_build_flags(&plain),
    );
    assert!(!provenance_requires_rebuild(&build_env, &plain));
    assert!(
        provenance_requires_rebuild(&build_env, &prims),
        "--allow-primitives"
    );
    assert!(
        provenance_requires_rebuild(&build_env, &stdlib),
        "--stdlib-mode"
    );
    assert!(
        provenance_requires_rebuild(&build_env, &optimized),
        "optimized build after a development build"
    );

    crate::commands::build_stamp::write_stamp_with_flags(
        &build_env.layout.stamp_path(),
        crate::commands::build_stamp::current_otp_version(),
        &env_build_flags(&prims),
    );
    assert!(!provenance_requires_rebuild(&build_env, &prims));
    assert!(
        provenance_requires_rebuild(&build_env, &plain),
        "flag dropped again"
    );

    crate::commands::build_stamp::write_stamp_with_flags(
        &build_env.layout.stamp_path(),
        crate::commands::build_stamp::current_otp_version(),
        &env_build_flags(&optimized),
    );
    assert!(!provenance_requires_rebuild(&build_env, &optimized));
    assert!(
        provenance_requires_rebuild(&build_env, &plain),
        "dev build after an optimized one"
    );
}

#[test]
fn test_failed_batch_forgets_hashes_so_a_reverted_edit_is_recompiled() {
    let temp = TempDir::new().unwrap();
    let build_dir = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
    let mut hashes = std::collections::HashMap::new();
    hashes.insert("src/a.bt".to_string(), "hash-v1".to_string());
    hashes.insert("src/b.bt".to_string(), "hash-b".to_string());
    crate::commands::build_cache::save_beam_hash_cache(&build_dir, &hashes);

    crate::commands::build_cache::invalidate_beam_hashes(&build_dir, ["src/a.bt"]);

    let after = crate::commands::build_cache::load_beam_hash_cache(&build_dir);
    assert!(!after.contains_key("src/a.bt"), "batch member forgotten");
    assert_eq!(after.get("src/b.bt").map(String::as_str), Some("hash-b"));
}

/// BT-5794: a manifest-less build (output in `build/`) with one source file.
/// Returns the project root and the `.core` file a recompile writes.
fn manifest_less_project(env: &Env, temp: &TempDir) -> (Utf8PathBuf, Utf8PathBuf) {
    let project = create_test_project(temp);
    write_test_file(&project.join("src/main.bt"), "main := [1].");
    build(env, project.as_str(), &default_options(), false).unwrap();
    let build_dir = project.join("build");
    let core = fs::read_dir(&build_dir)
        .unwrap()
        .map(|e| Utf8PathBuf::from_path_buf(e.unwrap().path()).unwrap())
        .find(|p| p.extension() == Some("core"))
        .expect("first build writes a .core file");
    // An unchanged rebuild must not recompile, or the tests below prove nothing.
    fs::remove_file(&core).unwrap();
    build(env, project.as_str(), &default_options(), false).unwrap();
    assert!(!core.exists(), "an unchanged build must not recompile");
    (project, core)
}

/// Rewrites one field of the manifest-less build's provenance stamp, as a
/// build by another compiler or on another OTP would have left it. Seeds the
/// current toolchain's stamp first if the build wrote none, so a build that
/// ignores the stamp fails on the recompile check, not here.
fn rewrite_stamp_field(project: &Utf8Path, field: &str, value: &str) {
    let stamp = beamtalk_core::build_layout::stamp_path_in(&project.join("build"));
    if !stamp.exists() {
        crate::commands::build_stamp::write_stamp_with_flags(
            &stamp,
            crate::commands::build_stamp::current_otp_version(),
            "",
        );
    }
    let mut json: serde_json::Value =
        serde_json::from_str(&fs::read_to_string(&stamp).unwrap()).unwrap();
    json[field] = serde_json::Value::String(value.to_string());
    fs::write(&stamp, json.to_string()).unwrap();
}

/// BT-5794: a manifest-less build after a compiler change recompiles every
/// file, though no source changed. (A manifest-less build keeps no Pass 1
/// cache to discard: `build_class_index` scans its sources afresh.)
#[test]
fn test_manifest_less_compiler_change_forces_rebuild() {
    let env = &beamtalk_cli::env::Env::from_process();
    let temp = TempDir::new().unwrap();
    let (project, core) = manifest_less_project(env, &temp);

    rewrite_stamp_field(&project, "beamtalk_version", "0.0.0-another-compiler");
    build(env, project.as_str(), &default_options(), false).unwrap();
    assert!(core.exists(), "a compiler change must recompile main.bt");

    fs::remove_file(&core).unwrap();
    build(env, project.as_str(), &default_options(), false).unwrap();
    assert!(!core.exists(), "the rebuild restamps the scope as current");
}

/// BT-5794: a single-file build shares its directory's `build/` and stamp,
/// but compiles only the one file. Its stamp must not let a later build of
/// the whole directory reuse a `.beam` it never rebuilt: the sidecars it
/// writes hold only its own file, so the other file is recompiled.
#[test]
fn test_single_file_restamp_does_not_vouch_for_other_beams() {
    let env = &beamtalk_cli::env::Env::from_process();
    let temp = TempDir::new().unwrap();
    let project = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
    write_test_file(&project.join("a.bt"), "a := [1].");
    write_test_file(&project.join("b.bt"), "b := [2].");
    build(env, project.as_str(), &default_options(), false).unwrap();
    let core_of = |stem: &str| {
        fs::read_dir(project.join("build"))
            .unwrap()
            .map(|e| Utf8PathBuf::from_path_buf(e.unwrap().path()).unwrap())
            .find(|p| {
                p.extension() == Some("core") && p.as_str().ends_with(&format!("{stem}.core"))
            })
            .unwrap_or_else(|| panic!("first build writes {stem}'s .core"))
    };
    let b_core = core_of("b");
    let prims = beamtalk_core::CompilerOptions {
        allow_primitives: true,
        ..default_options()
    };

    build(env, project.join("a.bt").as_str(), &prims, false).unwrap();
    fs::remove_file(&b_core).unwrap();
    build(env, project.as_str(), &prims, false).unwrap();
    assert!(
        b_core.exists(),
        "b.bt was compiled without primitives and must be recompiled"
    );
}

/// BT-5794: building unchanged files again with `--allow-primitives` or in
/// stdlib mode recompiles them instead of reusing the `.beam` files and
/// replaying the diagnostics of the default build.
#[test]
fn test_manifest_less_build_flag_change_forces_rebuild() {
    let env = &beamtalk_cli::env::Env::from_process();
    let temp = TempDir::new().unwrap();
    let (project, core) = manifest_less_project(env, &temp);
    let prims = beamtalk_core::CompilerOptions {
        allow_primitives: true,
        ..default_options()
    };
    build(env, project.as_str(), &prims, false).unwrap();
    assert!(core.exists(), "--allow-primitives must recompile main.bt");

    fs::remove_file(&core).unwrap();
    build(env, project.as_str(), &prims, false).unwrap();
    assert!(!core.exists(), "the same flags again must not recompile");

    build(env, project.as_str(), &default_options(), false).unwrap();
    assert!(core.exists(), "dropping the flag must recompile main.bt");
}

/// BT-5794: a manifest-less build after an OTP change (which can change the
/// native type specs) recompiles every file.
#[test]
fn test_manifest_less_otp_change_forces_rebuild() {
    let env = &beamtalk_cli::env::Env::from_process();
    let temp = TempDir::new().unwrap();
    let (project, core) = manifest_less_project(env, &temp);
    assert!(
        crate::commands::build_stamp::current_otp_version().is_some(),
        "the build tests need an OTP to probe"
    );

    rewrite_stamp_field(&project, "otp_release", "0-0.0.0");
    build(env, project.as_str(), &default_options(), false).unwrap();
    assert!(core.exists(), "an OTP change must recompile main.bt");
}
