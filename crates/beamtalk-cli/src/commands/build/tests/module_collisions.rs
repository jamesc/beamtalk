// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-5074: two sources deriving one module are a build error naming both,
//! and the `.app` alias `source_file` does not depend on how the path was
//! spelled. BT-5786: a project class sharing a dependency class's name is a
//! build error naming the project file and the dependency.

use super::*;
use crate::commands::deps::path::{OtpTypeSpecs, ResolvedDependency, compile_dependency_at};

fn project_with_files(temp: &TempDir, name: &str, files: &[(&str, &str)]) -> Utf8PathBuf {
    let project = create_test_project(temp);
    write_test_file(
        &project.join("beamtalk.toml"),
        &format!("[package]\nname = \"{name}\"\nversion = \"0.1.0\"\n"),
    );
    for (file, body) in files {
        write_test_file(&project.join("src").join(file), body);
    }
    project
}

#[test]
fn test_package_build_rejects_two_files_with_one_module() {
    let temp = TempDir::new().unwrap();
    let project = project_with_files(
        &temp,
        "collide",
        &[
            ("FooBar.bt", "Object subclass: FooBar\n"),
            ("foo_bar.bt", "Object subclass: FooBarTwo\n"),
        ],
    );
    let err = build(project.as_str(), &default_options(), false).unwrap_err();
    let msg = format!("{err:?}");
    assert!(
        msg.contains("FooBar.bt")
            && msg.contains("foo_bar.bt")
            && msg.contains("bt@collide@foo_bar"),
        "error must name both files and the module: {msg}"
    );
}

#[test]
fn test_dependency_build_rejects_two_files_with_one_module() {
    let temp = TempDir::new().unwrap();
    let project_root = Utf8PathBuf::from_path_buf(temp.path().join("app")).unwrap();
    let dep_root = Utf8PathBuf::from_path_buf(temp.path().join("dep")).unwrap();
    fs::create_dir_all(dep_root.join("src")).unwrap();
    fs::create_dir_all(&project_root).unwrap();
    write_test_file(
        &dep_root.join("beamtalk.toml"),
        "[package]\nname = \"dep\"\nversion = \"0.1.0\"\n",
    );
    write_test_file(&dep_root.join("src/FooBar.bt"), "Object subclass: FooBar\n");
    write_test_file(
        &dep_root.join("src/foo_bar.bt"),
        "Object subclass: FooBarTwo\n",
    );

    let err = compile_dependency_at(
        &project_root,
        &dep_root,
        "dep",
        &default_options(),
        &[],
        &OtpTypeSpecs::default(),
    )
    .unwrap_err();
    let msg = format!("{err:?}");
    assert!(
        msg.contains("FooBar.bt") && msg.contains("foo_bar.bt") && msg.contains("bt@dep@foo_bar"),
        "error must name both files and the module: {msg}"
    );
}

#[test]
fn test_project_class_with_a_dependency_class_name_is_a_build_error() {
    let temp = TempDir::new().unwrap();
    let project = project_with_files(&temp, "mine", &[("thing.bt", "Object subclass: Thing\n")]);
    let env = setup_build_environment(project.as_str()).unwrap();
    let dep = ResolvedDependency {
        name: "other".to_string(),
        root: Utf8PathBuf::from_path_buf(temp.path().join("other")).unwrap(),
        ebin_path: Utf8PathBuf::from_path_buf(temp.path().join("other/ebin")).unwrap(),
        class_module_index: HashMap::from([("Thing".to_string(), "bt@other@thing".to_string())]),
        class_infos: Vec::new(),
        protocol_infos: Vec::new(),
        protocol_defs: Vec::new(),
        protocol_sources: HashMap::default(),
        alias_infos: Vec::new(),
        is_direct: true,
        via_chain: Vec::new(),
        stubs_dir: None,
    };
    let dep_ctx = DependencyContext {
        resolved_deps: vec![dep],
        has_native_deps: false,
    };
    // BT-5786: a project class sharing a dependency class's name is no
    // longer resolved by precedence (project first, BT-5074) — at runtime one
    // class per name loads, so it is a build error naming both sides.
    let Err(err) = build_class_index(&env, &dep_ctx, &default_options(), true) else {
        panic!("a project class named like a dependency's class must fail the build");
    };
    // Normalise path separators so the assertion holds on Windows.
    let msg = err.to_string().replace('\\', "/");
    assert!(
        msg.contains(
            "Class 'Thing' in src/thing.bt is also defined by dependency 'other' (other@Thing)"
        ),
        "{msg}"
    );
}

/// BT-5786: end to end through `build`, with a real path dependency. Before
/// the fix the build succeeded silently and the dependency's `Shared`
/// replaced the project's at runtime.
#[test]
fn test_build_rejects_project_class_with_a_dependency_class_name() {
    let temp = TempDir::new().unwrap();
    let root = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();

    let dep = root.join("other_dep");
    fs::create_dir_all(dep.join("src")).unwrap();
    write_test_file(
        &dep.join("beamtalk.toml"),
        "[package]\nname = \"other_dep\"\nversion = \"0.1.0\"\n",
    );
    write_test_file(
        &dep.join("src/shared.bt"),
        "Object subclass: Shared\n  class who => \"other_dep\"\n",
    );

    let app = root.join("own_app");
    fs::create_dir_all(app.join("src")).unwrap();
    write_test_file(
        &app.join("beamtalk.toml"),
        "[package]\nname = \"own_app\"\nversion = \"0.1.0\"\n\n\
         [dependencies]\nother_dep = { path = \"../other_dep\" }\n",
    );
    write_test_file(
        &app.join("src/shared.bt"),
        "Object subclass: Shared\n  class who => \"own_app\"\n",
    );

    let Err(err) = build(app.as_str(), &default_options(), false) else {
        panic!("a project class named like a dependency's class must fail the build");
    };
    // Normalise path separators so the assertion holds on Windows.
    let msg = err.to_string().replace('\\', "/");
    assert!(
        msg.contains(
            "Class 'Shared' in src/shared.bt is also defined by dependency 'other_dep' \
             (other_dep@Shared)"
        ),
        "{msg}"
    );
}

#[test]
fn test_alias_source_file_is_package_relative_however_the_root_is_spelled() {
    let temp = TempDir::new().unwrap();
    let project = project_with_files(
        &temp,
        "aliases",
        &[("modes.bt", "type Mode = #fast | #slow\n")],
    );
    let file = project.join("src/modes.bt");
    let rel = build_alias_metadata(std::slice::from_ref(&file), Some(&project));
    assert_eq!(rel.len(), 1);
    assert_eq!(rel[0].source_file, "src/modes.bt");

    // The same project reached through a different (non-normalised) spelling
    // of its root must give the same `.app` content.
    let dotted = Utf8PathBuf::from(format!("{project}/./"));
    let via_dotted = build_alias_metadata(&[dotted.join("src/modes.bt")], Some(&dotted));
    assert_eq!(via_dotted[0].source_file, rel[0].source_file);
}

/// BT-5890: a dependency that declares a stdlib protocol name is a build
/// error, reported together with a stdlib-class reservation violation rather
/// than only the first one found.
#[test]
fn test_dependency_with_stdlib_protocol_name_is_reported_with_class_reservations() {
    let temp = TempDir::new().unwrap();
    let project = project_with_files(&temp, "mine", &[("thing.bt", "Object subclass: Thing\n")]);
    let env = setup_build_environment(project.as_str()).unwrap();
    let printable = beamtalk_core::semantic_analysis::protocol_registry::ProtocolRegistry::extract_protocol_infos(
        &beamtalk_core::source_analysis::parse(beamtalk_core::source_analysis::lex_with_eof(
            "Protocol define: Printable\n  asString -> String\n",
        ))
        .0,
    );
    assert_eq!(printable.len(), 1);
    let dep = ResolvedDependency {
        name: "other".to_string(),
        root: Utf8PathBuf::from_path_buf(temp.path().join("other")).unwrap(),
        ebin_path: Utf8PathBuf::from_path_buf(temp.path().join("other/ebin")).unwrap(),
        class_module_index: HashMap::from([(
            "Integer".to_string(),
            "bt@other@integer".to_string(),
        )]),
        class_infos: Vec::new(),
        protocol_infos: printable,
        protocol_defs: Vec::new(),
        protocol_sources: HashMap::default(),
        alias_infos: Vec::new(),
        is_direct: true,
        via_chain: Vec::new(),
        stubs_dir: None,
    };
    let dep_ctx = DependencyContext {
        resolved_deps: vec![dep],
        has_native_deps: false,
    };
    let Err(err) = build_class_index(&env, &dep_ctx, &default_options(), true) else {
        panic!("a dependency declaring a stdlib protocol name must fail the build");
    };
    let msg = err.to_string();
    assert!(msg.contains("exports class `Integer`"), "{msg}");
    assert!(
        msg.contains("Dependency 'other' declares protocol `Printable`")
            && msg.contains("`Printable` is a stdlib protocol"),
        "{msg}"
    );
}

/// BT-5890: end to end through `build`, a project declaring a protocol named
/// like a stdlib protocol fails with the shared message.
#[test]
fn test_build_rejects_project_protocol_with_a_stdlib_protocol_name() {
    let temp = TempDir::new().unwrap();
    let project = project_with_files(
        &temp,
        "mine",
        &[(
            "printable.bt",
            "Protocol define: Printable\n  asString -> String\n",
        )],
    );
    let Err(err) = build(project.as_str(), &default_options(), false) else {
        panic!("a project protocol named like a stdlib protocol must fail the build");
    };
    // The diagnostic itself (its text is pinned by the core and LSP tests)
    // is printed to stderr; the error names the file that failed.
    let msg = err.to_string().replace('\\', "/");
    assert!(
        msg.contains("Failed to compile") && msg.contains("src/printable.bt"),
        "{msg}"
    );
}
