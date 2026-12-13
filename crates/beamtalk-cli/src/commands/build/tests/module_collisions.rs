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
    let env = &beamtalk_cli::env::Env::from_process();
    let temp = TempDir::new().unwrap();
    let project = project_with_files(
        &temp,
        "collide",
        &[
            ("FooBar.bt", "Object subclass: FooBar\n"),
            ("foo_bar.bt", "Object subclass: FooBarTwo\n"),
        ],
    );
    let err = build(env, project.as_str(), &default_options(), false).unwrap_err();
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
    let build_env = setup_build_environment(project.as_str()).unwrap();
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
    let Err(err) = build_class_index(&build_env, &dep_ctx, &default_options(), true) else {
        panic!("a project class named like a dependency's class must fail the build");
    };
    // Normalise path separators so the assertion holds on Windows.
    let msg = err.to_string().replace('\\', "/");
    assert!(
        msg.contains(
            "Class 'Thing' in src/thing.bt is also defined by dependency 'other' \
             (other@Thing, declared in bt@other@thing)"
        ),
        "{msg}"
    );
}

/// BT-5786: end to end through `build`, with a real path dependency. Before
/// the fix the build succeeded silently and the dependency's `Shared`
/// replaced the project's at runtime.
#[test]
fn test_build_rejects_project_class_with_a_dependency_class_name() {
    let env = &beamtalk_cli::env::Env::from_process();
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

    let Err(err) = build(env, app.as_str(), &default_options(), false) else {
        panic!("a project class named like a dependency's class must fail the build");
    };
    // Normalise path separators so the assertion holds on Windows.
    let msg = err.to_string().replace('\\', "/");
    assert!(
        msg.contains(
            "Class 'Shared' in src/shared.bt is also defined by dependency 'other_dep' \
             (other_dep@Shared, declared in other_dep/src/shared.bt)"
        ),
        "{msg}"
    );
}

/// Writes a path package `name` under `root` with `deps` (`name -> ../name`)
/// and the given `src/` files; returns its directory.
fn write_path_package(
    root: &Utf8Path,
    name: &str,
    deps: &[&str],
    files: &[(&str, &str)],
) -> Utf8PathBuf {
    let dir = root.join(name);
    fs::create_dir_all(dir.join("src")).unwrap();
    let mut manifest = format!("[package]\nname = \"{name}\"\nversion = \"0.1.0\"\n");
    if !deps.is_empty() {
        manifest.push_str("\n[dependencies]\n");
        manifest.extend(
            deps.iter()
                .map(|dep| format!("{dep} = {{ path = \"../{dep}\" }}\n")),
        );
    }
    write_test_file(&dir.join("beamtalk.toml"), &manifest);
    for (file, body) in files {
        write_test_file(&dir.join("src").join(file), body);
    }
    dir
}

fn synthetic_dep(
    temp: &TempDir,
    name: &str,
    classes: &[(&str, &str)],
    is_direct: bool,
) -> ResolvedDependency {
    ResolvedDependency {
        name: name.to_string(),
        root: Utf8PathBuf::from_path_buf(temp.path().join(name)).unwrap(),
        ebin_path: Utf8PathBuf::from_path_buf(temp.path().join(name).join("ebin")).unwrap(),
        class_module_index: classes
            .iter()
            .map(|(class, module)| ((*class).to_string(), (*module).to_string()))
            .collect(),
        class_infos: Vec::new(),
        protocol_infos: Vec::new(),
        protocol_defs: Vec::new(),
        protocol_sources: HashMap::default(),
        alias_infos: Vec::new(),
        is_direct,
        via_chain: Vec::new(),
        stubs_dir: None,
    }
}

/// BT-5800 point 1: two dependencies defining one class name are a build error
/// even though the root package never names the class (ADR 0070 §3 was lazy).
#[test]
fn test_build_rejects_two_dependencies_defining_one_class_name() {
    let env = &beamtalk_cli::env::Env::from_process();
    let temp = TempDir::new().unwrap();
    let root = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
    let body = "Object subclass: Parser\n  class who => \"x\"\n";
    write_path_package(&root, "json", &[], &[("parser.bt", body)]);
    write_path_package(&root, "utils", &[], &[("parser.bt", body)]);
    let app = write_path_package(
        &root,
        "app",
        &["json", "utils"],
        &[("main.bt", "Object subclass: Main\n  class run => 1\n")],
    );

    let Err(err) = build(env, app.as_str(), &default_options(), false) else {
        panic!("two dependencies defining `Parser` must fail the build");
    };
    let msg = err.to_string().replace('\\', "/");
    assert!(
        msg.contains("Class 'Parser' is defined by more than one package in the dependency graph")
            && msg.contains("'json' (json@Parser, declared in json/src/parser.bt)")
            && msg.contains("'utils' (utils@Parser, declared in utils/src/parser.bt)"),
        "{msg}"
    );
}

/// BT-5800 point 1: a dependency whose class shares a name with a class of
/// one of its own dependencies fails when that dependency is compiled
/// (`compile_dependency_at`), not only at the root.
#[test]
fn test_dependency_class_named_like_its_own_dependencys_class_is_an_error() {
    let temp = TempDir::new().unwrap();
    let root = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
    let body = "Object subclass: Parser\n  class who => \"x\"\n";
    let utils_root = write_path_package(&root, "utils", &[], &[("parser.bt", body)]);
    let json_root = write_path_package(&root, "json", &["utils"], &[("parser.bt", body)]);

    let mut utils = synthetic_dep_at(&utils_root, "utils", &[("Parser", "bt@utils@parser")]);
    utils.is_direct = false;
    let err = compile_dependency_at(
        &root.join("app"),
        &json_root,
        "json",
        &default_options(),
        &[utils],
        &OtpTypeSpecs::default(),
    )
    .unwrap_err();
    let msg = err.to_string().replace('\\', "/");
    assert!(
        msg.contains(
            "Class 'Parser' is defined by more than one package in the dependency graph: \
             'json' (json@Parser, declared in json/src/parser.bt); \
             'utils' (utils@Parser, declared in utils/src/parser.bt)"
        ),
        "{msg}"
    );
}

fn synthetic_dep_at(root: &Utf8Path, name: &str, classes: &[(&str, &str)]) -> ResolvedDependency {
    ResolvedDependency {
        name: name.to_string(),
        root: root.to_path_buf(),
        ebin_path: root.join("ebin"),
        class_module_index: classes
            .iter()
            .map(|(class, module)| ((*class).to_string(), (*module).to_string()))
            .collect(),
        class_infos: Vec::new(),
        protocol_infos: Vec::new(),
        protocol_defs: Vec::new(),
        protocol_sources: HashMap::default(),
        alias_infos: Vec::new(),
        is_direct: true,
        via_chain: Vec::new(),
        stubs_dir: None,
    }
}

/// BT-5800 point 3: a stdlib-reservation error no longer hides a clash — one
/// build reports both.
#[test]
fn test_build_reports_reservation_and_clash_errors_together() {
    let temp = TempDir::new().unwrap();
    let project = project_with_files(&temp, "mine", &[("thing.bt", "Object subclass: Thing\n")]);
    let build_env = setup_build_environment(project.as_str()).unwrap();
    let dep_ctx = DependencyContext {
        resolved_deps: vec![
            synthetic_dep(&temp, "other", &[("Thing", "bt@other@thing")], true),
            synthetic_dep(
                &temp,
                "math_ext",
                &[("Integer", "bt@math_ext@integer")],
                true,
            ),
        ],
        has_native_deps: false,
    };
    let Err(err) = build_class_index(&build_env, &dep_ctx, &default_options(), true) else {
        panic!("both errors must fail the build");
    };
    let msg = err.to_string().replace('\\', "/");
    assert!(
        msg.contains("Dependency 'math_ext' exports class `Integer` which conflicts with a stdlib")
            && msg.contains("Class 'Thing' in src/thing.bt is also defined by dependency 'other'"),
        "{msg}"
    );
}

/// BT-5800 point 4: a project class declared in several files names each.
#[test]
fn test_project_class_declared_in_two_files_names_every_file() {
    let temp = TempDir::new().unwrap();
    let project = project_with_files(
        &temp,
        "mine",
        &[
            ("a.bt", "Object subclass: Thing\n"),
            ("b.bt", "Object subclass: Thing\n"),
        ],
    );
    let build_env = setup_build_environment(project.as_str()).unwrap();
    let dep_ctx = DependencyContext {
        resolved_deps: vec![synthetic_dep(
            &temp,
            "other",
            &[("Thing", "bt@other@thing")],
            true,
        )],
        has_native_deps: false,
    };
    let Err(err) = build_class_index(&build_env, &dep_ctx, &default_options(), true) else {
        panic!("the clash must fail the build");
    };
    let msg = err.to_string().replace('\\', "/");
    assert!(
        msg.contains(
            "Class 'Thing' in src/a.bt and src/b.bt is also defined by dependency 'other'"
        ),
        "{msg}"
    );
}

/// BT-5800 point 2: a class compiled only from `test/` (a `TestCase` subclass
/// or a fixture) sharing a dependency class's name is an error too.
#[test]
fn test_test_class_with_a_dependency_class_name_is_an_error() {
    let temp = TempDir::new().unwrap();
    let project = project_with_files(&temp, "mine", &[("thing.bt", "Object subclass: Thing\n")]);
    fs::create_dir_all(project.join("test/fixtures")).unwrap();
    let test_file = project.join("test/clash_test.bt");
    write_test_file(&test_file, "Object subclass: Shared\n");
    let fixture = project.join("test/fixtures/shared.bt");
    write_test_file(&fixture, "Object subclass: Shared\n");
    let deps = vec![synthetic_dep(
        &temp,
        "other",
        &[("Shared", "bt@other@shared")],
        true,
    )];

    let err = reject_test_class_clashes(&[test_file.clone(), fixture], &project, &deps)
        .expect_err("a test/ class named like a dependency's must be rejected");
    let msg = err.to_string().replace('\\', "/");
    assert!(
        msg.contains(
            "Class 'Shared' in test/clash_test.bt and test/fixtures/shared.bt is also defined \
             by dependency 'other'"
        ),
        "{msg}"
    );

    // A unique test class is fine.
    write_test_file(&test_file, "Object subclass: Unique\n");
    reject_test_class_clashes(&[test_file], &project, &deps).unwrap();
}

/// BT-5800 point 5: the REPL / LSP verdict (`beamtalk_project`'s shared scan)
/// and `build` print the same text for the same project.
#[test]
fn test_editor_and_build_report_the_same_class_name_errors() {
    let env = &beamtalk_cli::env::Env::from_process();
    let temp = TempDir::new().unwrap();
    let root = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
    let body = "Object subclass: Parser\n  class who => \"x\"\n";
    write_path_package(&root, "json", &[], &[("parser.bt", body)]);
    write_path_package(&root, "utils", &[], &[("parser.bt", body)]);
    let app = write_path_package(&root, "app", &["json", "utils"], &[("parser.bt", body)]);

    let Err(err) = build(env, app.as_str(), &default_options(), false) else {
        panic!("the clashes must fail the build");
    };
    let build_msg = err.to_string().replace('\\', "/");

    let editor = beamtalk_project::package_class_names::package_class_diagnostics(&app, None);
    let mut messages: Vec<String> = editor
        .graph_level
        .iter()
        .map(|d| d.message.to_string())
        .collect();
    messages.extend(
        editor
            .by_file
            .values()
            .flatten()
            .map(|(_, d)| d.message.to_string()),
    );
    // One graph-level error (json vs utils) and one per dependency for the
    // project's own `Parser`.
    assert_eq!(messages.len(), 3, "{messages:?}");
    for message in messages {
        assert!(
            build_msg.contains(&message),
            "build must print `{message}`; it printed:\n{build_msg}"
        );
    }
}

/// BT-5800 review: the nested graph `app -> json -> utils` (both define
/// `Parser`) prints the same graph-level text from `build` (where the dependency
/// compile reports it) and from the shared editor scan.
#[test]
fn test_editor_and_build_report_the_same_text_for_a_nested_clash() {
    let env = &beamtalk_cli::env::Env::from_process();
    let temp = TempDir::new().unwrap();
    let root = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
    let body = "Object subclass: Parser\n  class who => \"x\"\n";
    write_path_package(&root, "utils", &[], &[("parser.bt", body)]);
    write_path_package(&root, "json", &["utils"], &[("parser.bt", body)]);
    let app = write_path_package(
        &root,
        "app",
        &["json"],
        &[("main.bt", "Object subclass: Main\n  class run => 1\n")],
    );

    let Err(err) = build(env, app.as_str(), &default_options(), false) else {
        panic!("the nested clash must fail the build");
    };
    let build_msg = err.to_string().replace('\\', "/");
    let editor = beamtalk_project::package_class_names::package_class_diagnostics(&app, None);
    assert_eq!(editor.graph_level.len(), 1, "{:?}", editor.graph_level);
    let editor_msg = editor.graph_level[0].message.to_string();
    assert!(
        build_msg.contains(&editor_msg),
        "build must print `{editor_msg}`; it printed:\n{build_msg}"
    );
}

/// BT-5800 review: with the clashing dependency itself transitive
/// (`app -> lib -> json -> utils`) `build` and the editor scan still print the
/// same text, via chain and hint included.
#[test]
fn test_editor_and_build_report_the_same_text_for_a_three_level_clash() {
    let env = &beamtalk_cli::env::Env::from_process();
    let temp = TempDir::new().unwrap();
    let root = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
    let body = "Object subclass: Parser\n  class who => \"x\"\n";
    write_path_package(&root, "utils", &[], &[("parser.bt", body)]);
    write_path_package(&root, "json", &["utils"], &[("parser.bt", body)]);
    write_path_package(
        &root,
        "lib",
        &["json"],
        &[("lib.bt", "Object subclass: Lib\n  class run => 1\n")],
    );
    let app = write_path_package(
        &root,
        "app",
        &["lib"],
        &[("main.bt", "Object subclass: Main\n  class run => 1\n")],
    );

    let Err(err) = build(env, app.as_str(), &default_options(), false) else {
        panic!("the clash must fail the build");
    };
    let build_msg = err.to_string().replace('\\', "/");
    let editor = beamtalk_project::package_class_names::package_class_diagnostics(&app, None);
    assert_eq!(editor.graph_level.len(), 1, "{:?}", editor.graph_level);
    let message = editor.graph_level[0].message.to_string();
    let hint = editor.graph_level[0].hint.clone().unwrap().to_string();
    assert!(build_msg.contains(&message), "{message}\nvs\n{build_msg}");
    assert!(build_msg.contains(&hint), "{hint}\nvs\n{build_msg}");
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
    let build_env = setup_build_environment(project.as_str()).unwrap();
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
    let Err(err) = build_class_index(&build_env, &dep_ctx, &default_options(), true) else {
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
    let env = &beamtalk_cli::env::Env::from_process();
    let temp = TempDir::new().unwrap();
    let project = project_with_files(
        &temp,
        "mine",
        &[(
            "printable.bt",
            "Protocol define: Printable\n  asString -> String\n",
        )],
    );
    let Err(err) = build(env, project.as_str(), &default_options(), false) else {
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
