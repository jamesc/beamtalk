// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Cross-file class/alias resolution tests: the class-module index, subdirectory actor spawns, inheritance, alias resolution (including stdlib-mode and manifest-less builds), and dependency protocol/alias-info merging.

use super::*;
use beamtalk_package::manifest;

#[test]
fn test_build_class_module_index_skips_unreadable_file() {
    // A path that does not exist on disk — simulates an unreadable file.
    // The function should succeed (not error) and return an empty index.
    let nonexistent = Utf8PathBuf::from("/nonexistent/no_such_file.bt");
    let result = build_class_module_index(&[nonexistent], None, "my_app");
    assert!(result.is_ok());
    let (module_index, superclass_index, _class_infos, _cached_asts) = result.unwrap();
    assert!(module_index.is_empty());
    assert!(superclass_index.is_empty());
}

#[test]
fn test_build_class_module_index_handles_parse_errors_gracefully() {
    let temp = TempDir::new().unwrap();
    let project_path = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
    let bad_file = project_path.join("bad.bt");
    // Write a file with a syntax error — parse diagnostics should be non-empty.
    write_test_file(&bad_file, "class Foo { @@@@invalid syntax }");

    // Should succeed and return whatever classes (if any) were parsed before the error.
    let result = build_class_module_index(&[bad_file], None, "my_app");
    assert!(result.is_ok());
}

/// Verify that `build_class_module_index` correctly maps actor classes
/// defined in subdirectories to their full subdirectory-qualified module names.
///
/// When a package has `src/observer/event_bus.bt` defining `EventBus`, the index
/// must map `EventBus → bt@gang_of_four@observer@event_bus` (not the heuristic
/// fallback `bt@gang_of_four@event_bus` which drops the `observer@` segment).
#[test]
fn test_build_class_module_index_subdirectory_actor_class() {
    let temp = TempDir::new().unwrap();
    let project_path = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
    let src_path = project_path.join("src");
    let observer_path = src_path.join("observer");
    fs::create_dir_all(&observer_path).unwrap();

    write_test_file(
        &observer_path.join("event_bus.bt"),
        "Actor subclass: EventBus\n  notify: e => nil\n",
    );

    let source_files = vec![observer_path.join("event_bus.bt")];
    let (index, _superclass, _class_infos, _cached_asts) =
        build_class_module_index(&source_files, Some(&src_path), "gang_of_four").unwrap();

    assert_eq!(
        index.get("EventBus").map(String::as_str),
        Some("bt@gang_of_four@observer@event_bus"),
        "EventBus in observer/ subdirectory must map to full subdirectory-qualified module name"
    );
}

/// Verify end-to-end that cross-file actor spawn uses the correct
/// subdirectory-qualified module path in the generated Core Erlang.
///
/// When `src/main.bt` calls `EventBus spawn` and `EventBus` is defined in
/// `src/observer/event_bus.bt`, the generated Core Erlang must reference
/// `bt@gang_of_four@observer@event_bus` (not `bt@gang_of_four@event_bus`).
#[test]
fn test_cross_file_subdirectory_actor_spawn_uses_correct_module() {
    let temp = TempDir::new().unwrap();
    let project_path = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
    let src_path = project_path.join("src");
    let observer_path = src_path.join("observer");
    fs::create_dir_all(&observer_path).unwrap();

    // File 1: EventBus actor in observer/ subdirectory
    write_test_file(
        &observer_path.join("event_bus.bt"),
        "Actor subclass: EventBus\n  notify: e => nil\n",
    );

    // File 2: main.bt that references EventBus spawn
    write_test_file(
        &src_path.join("main.bt"),
        "Actor subclass: Main\n  run => EventBus spawn\n",
    );

    let build_dir = project_path.join("_build/dev/ebin");
    fs::create_dir_all(&build_dir).unwrap();

    let source_files = vec![observer_path.join("event_bus.bt"), src_path.join("main.bt")];
    let (class_module_index, class_superclass_index, all_class_infos, _cached_asts) =
        build_class_module_index(&source_files, Some(&src_path), "gang_of_four").unwrap();

    // Build the class index — EventBus should map to observer subdir module
    assert_eq!(
        class_module_index.get("EventBus").map(String::as_str),
        Some("bt@gang_of_four@observer@event_bus"),
        "Index pass should map EventBus to subdirectory module"
    );

    // Compile main.bt with the index
    let core_file = build_dir.join("bt@gang_of_four@main.core");
    let options = default_options();
    compile_file(
        &src_path.join("main.bt"),
        "bt@gang_of_four@main",
        &core_file,
        &options,
        &CompileContext {
            hierarchy: ClassHierarchyContext {
                class_module_index: class_module_index.clone(),
                class_superclass_index: class_superclass_index.clone(),
                package: beamtalk_core::semantic_analysis::PackageContext::new()
                    .with_classes(all_class_infos.clone())
                    .into_shared(),
            },
            ..CompileContext::default()
        },
        None,
    )
    .unwrap();

    let core_content = fs::read_to_string(&core_file).unwrap();

    // The spawn call must reference the full subdirectory-qualified module name
    assert!(
        core_content.contains("bt@gang_of_four@observer@event_bus"),
        "Spawn call should use observer@ subdirectory module. Generated Core Erlang:\n{core_content}"
    );
    assert!(
        !core_content.contains("'bt@gang_of_four@event_bus'"),
        "Should NOT use heuristic module name that drops observer@ segment. Generated:\n{core_content}"
    );
}

/// Verify cross-file class hierarchy resolution.
///
/// When `InheritingCounter` (file 2) subclasses `Counter` (file 1) and calls
/// `self getValue`, the type checker should NOT emit a DNU warning because
/// `getValue` is inherited from `Counter` via the cross-file `ClassInfo` injection.
#[test]
fn test_cross_file_inheritance_no_false_dnu_warning() {
    let temp = TempDir::new().unwrap();
    let project_path = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
    let src_path = project_path.join("src");
    fs::create_dir_all(&src_path).unwrap();

    // File 1: Counter with getValue method and count state
    write_test_file(
        &src_path.join("counter.bt"),
        "Actor subclass: Counter\n  state: count = 0\n  getValue => self.count\n  increment => self.count := self.count + 1\n",
    );

    // File 2: InheritingCounter that calls inherited getValue
    write_test_file(
        &src_path.join("inheriting_counter.bt"),
        "Counter subclass: InheritingCounter\n  getDoubled => self getValue * 2\n",
    );

    let build_dir = project_path.join("_build/dev/ebin");
    fs::create_dir_all(&build_dir).unwrap();

    let source_files = vec![
        src_path.join("counter.bt"),
        src_path.join("inheriting_counter.bt"),
    ];
    let (class_module_index, class_superclass_index, all_class_infos, _cached_asts) =
        build_class_module_index(&source_files, Some(&src_path), "test_pkg").unwrap();

    // Verify ClassInfo extraction captured Counter's methods
    assert!(
        all_class_infos.iter().any(|ci| ci.name == "Counter"),
        "Pass 1 should extract ClassInfo for Counter"
    );
    let counter_info = all_class_infos
        .iter()
        .find(|ci| ci.name == "Counter")
        .unwrap();
    assert!(
        counter_info
            .methods
            .iter()
            .any(|m| m.selector == "getValue"),
        "Counter ClassInfo should include getValue method"
    );

    // Compile InheritingCounter with cross-file class infos — should succeed
    // (no false DNU error for getValue which is inherited from Counter)
    let core_file = build_dir.join("bt@test_pkg@inheriting_counter.core");
    let options = default_options();
    compile_file(
        &src_path.join("inheriting_counter.bt"),
        "bt@test_pkg@inheriting_counter",
        &core_file,
        &options,
        &CompileContext {
            hierarchy: ClassHierarchyContext {
                class_module_index: class_module_index.clone(),
                class_superclass_index: class_superclass_index.clone(),
                package: beamtalk_core::semantic_analysis::PackageContext::new()
                    .with_classes(all_class_infos.clone())
                    .into_shared(),
            },
            ..CompileContext::default()
        },
        None,
    )
    .expect("Cross-file inheritance should compile without errors");

    assert!(core_file.exists());
}

/// Compile `src/caller.bt` (a typed send `s area` to `Shape`) against `Shape`
/// declared in `src/shape.bt` through the package build's Pass 1 indexes, and
/// return the caller's Core Erlang.
fn compile_caller_against_shape(shape_src: &str) -> String {
    let temp = TempDir::new().unwrap();
    let project_path = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
    let src_path = project_path.join("src");
    fs::create_dir_all(&src_path).unwrap();
    write_test_file(&src_path.join("shape.bt"), shape_src);
    write_test_file(
        &src_path.join("caller.bt"),
        "Object subclass: Caller\n  run: s :: Shape => s area\n",
    );
    let build_dir = project_path.join("_build/dev/ebin");
    fs::create_dir_all(&build_dir).unwrap();

    let source_files = vec![src_path.join("shape.bt"), src_path.join("caller.bt")];
    let (class_module_index, class_superclass_index, all_class_infos, _cached_asts) =
        build_class_module_index(&source_files, Some(&src_path), "xf").unwrap();
    let core_file = build_dir.join("bt@xf@caller.core");
    compile_file(
        &src_path.join("caller.bt"),
        "bt@xf@caller",
        &core_file,
        &default_options(),
        &CompileContext {
            hierarchy: ClassHierarchyContext {
                class_module_index,
                class_superclass_index,
                package: beamtalk_core::semantic_analysis::PackageContext::new()
                    .with_classes(all_class_infos)
                    .into_shared(),
            },
            ..CompileContext::default()
        },
        None,
    )
    .expect("caller should compile");
    fs::read_to_string(&core_file).unwrap()
}

/// BT-4391: a typed send to an `abstract` class declared in another file
/// stays dynamic — no class-tag guard (no instance carries an abstract
/// class's tag) — because Pass 1's cross-file `ClassInfo` carries
/// `is_abstract`. A concrete class from the same inputs takes the guarded
/// direct call, so the abstract case is not passing for another reason.
#[test]
fn test_cross_file_abstract_class_typed_send_stays_dynamic() {
    let abstract_core =
        compile_caller_against_shape("abstract Value subclass: Shape\n  area => 0\n");
    assert!(
        !abstract_core.contains("'bt@xf@shape':'dispatch'"),
        "abstract cross-file class must not get a direct call:\n{abstract_core}"
    );
    assert!(
        !abstract_core.contains("_TTaggedRecv"),
        "abstract cross-file class must not get a class-tag guard:\n{abstract_core}"
    );

    let concrete_core = compile_caller_against_shape("Value subclass: Shape\n  area => 0\n");
    assert!(
        concrete_core.contains("'bt@xf@shape':'dispatch'('area'"),
        "concrete cross-file class takes the guarded direct call:\n{concrete_core}"
    );
}

/// Cross-file/package type-alias resolution for a manifest-based
/// package build's Pass 1.
///
/// File A declares `type Direction = ...` and a method returning it;
/// file B calls that method and passes the result as an argument to a
/// parameter typed with the *same* union spelled out directly (mirroring
/// the real `stdlib/src/actor.bt` / `stdlib/src/supervision_spec.bt`
/// `RestartStrategy` shape: the declared parameter side
/// already resolves correctly same-file, but the cross-file argument's
/// inferred type — read back from `A`'s `ClassInfo`/`MethodInfo` as an
/// opaque `"Direction"` string — must expand through the alias table via
/// `resolve_type_name_string`'s alias-awareness so it matches the union's
/// members), rather than producing a spurious "Argument 1 of
/// 'useDirection:' ... expects ..., got Direction" warning: `A new
/// heading`'s type must expand to the same union and no warning fires.
#[test]
fn test_cross_file_alias_resolution_no_false_type_mismatch() {
    let temp = TempDir::new().unwrap();
    let project_path = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
    let src_path = project_path.join("src");
    fs::create_dir_all(&src_path).unwrap();

    // File 1: declares the alias and a method that returns it. `A` is a
    // `Value` subclass so `A new` is instantiable (Object classes are
    // abstract and not directly instantiable).
    write_test_file(
        &src_path.join("a.bt"),
        "type Direction = #north | #south | #east | #west\n\
             Value subclass: A\n  heading -> Direction => #north\n",
    );

    // File 2: consumes A's alias-typed return value as an argument to a
    // parameter typed with the spelled-out equivalent union.
    write_test_file(
        &src_path.join("b.bt"),
        "Object subclass: B\n  \
             useDirection: d :: #north | #south | #east | #west => d\n  \
             test => self useDirection: A new heading\n",
    );

    let build_dir = project_path.join("_build/dev/ebin");
    fs::create_dir_all(&build_dir).unwrap();

    let source_files = vec![src_path.join("a.bt"), src_path.join("b.bt")];
    let (class_module_index, class_superclass_index, all_class_infos, _cached_asts) =
        build_class_module_index(&source_files, Some(&src_path), "test_pkg").unwrap();
    let all_alias_infos = collect_project_alias_infos(&source_files, "test_pkg");

    assert!(
        all_alias_infos.iter().any(|a| a.name == "Direction"),
        "Pass 1 should extract the Direction alias from a.bt"
    );

    // Compile B with cross-file class infos AND cross-file alias infos —
    // should produce no "Type mismatch" / "Argument ... expects" warning.
    let core_file = build_dir.join("bt@test_pkg@b.core");
    let options = default_options();
    let diagnostics = compile_file(
        &src_path.join("b.bt"),
        "bt@test_pkg@b",
        &core_file,
        &options,
        &CompileContext {
            hierarchy: ClassHierarchyContext {
                class_module_index: class_module_index.clone(),
                class_superclass_index: class_superclass_index.clone(),
                package: beamtalk_core::semantic_analysis::PackageContext::new()
                    .with_classes(all_class_infos.clone())
                    .with_aliases(all_alias_infos.clone())
                    .into_shared(),
            },
            ..CompileContext::default()
        },
        None,
    )
    .expect("Cross-file alias-typed argument should compile without errors");

    assert!(core_file.exists());
    assert!(
        diagnostics.iter().all(|d| !d.message.contains("Argument")),
        "Expected no false argument-type-mismatch diagnostic once cross-file \
             aliases are seeded, got: {diagnostics:?}"
    );

    // Negative control: WITHOUT `pre_loaded_aliases`, the same compile
    // reproduces the false positive the alias table fixes — proving this
    // test actually exercises the fix rather than a scenario that never warned.
    let core_file_unfixed = build_dir.join("bt@test_pkg@b_unfixed.core");
    let diagnostics_unfixed = compile_file(
        &src_path.join("b.bt"),
        "bt@test_pkg@b_unfixed",
        &core_file_unfixed,
        &options,
        &CompileContext {
            hierarchy: ClassHierarchyContext {
                class_module_index,
                class_superclass_index,
                // No `with_aliases` — reproduces the pre-fix gap.
                package: beamtalk_core::semantic_analysis::PackageContext::new()
                    .with_classes(all_class_infos)
                    .into_shared(),
            },
            ..CompileContext::default()
        },
        None,
    )
    .expect("Compile should still succeed (warning, not error)");
    assert!(
        diagnostics_unfixed
            .iter()
            .any(|d| d.message.contains("Argument") && d.message.contains("Direction")),
        "Expected the negative control (no pre_loaded_aliases) to reproduce \
             the false positive, got: {diagnostics_unfixed:?}"
    );
}

/// `collect_project_alias_infos` scans every
/// source file in the compilation unit, including the one currently being
/// compiled — unlike `ClassHierarchy::cross_file_class_infos`, which
/// explicitly filters out the current file's own classes before
/// injection. So compiling `a.bt` (which declares `type Direction = ...`)
/// with `pre_loaded_aliases` that *also* contains `a.bt`'s own `Direction`
/// entry must not raise a "Duplicate type alias definition" diagnostic —
/// `analyse_full`'s merge order must let the module's own declaration take
/// precedence over its duplicate pre-loaded entry.
#[test]
fn test_cross_file_alias_resolution_no_false_duplicate_for_own_alias() {
    let temp = TempDir::new().unwrap();
    let project_path = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
    let src_path = project_path.join("src");
    fs::create_dir_all(&src_path).unwrap();

    write_test_file(
        &src_path.join("a.bt"),
        "type Direction = #north | #south | #east | #west\n\
             Value subclass: A\n  heading -> Direction => #north\n",
    );

    let build_dir = project_path.join("_build/dev/ebin");
    fs::create_dir_all(&build_dir).unwrap();

    let source_files = vec![src_path.join("a.bt")];
    let (class_module_index, class_superclass_index, all_class_infos, _cached_asts) =
        build_class_module_index(&source_files, Some(&src_path), "test_pkg").unwrap();
    // Includes a.bt's own `Direction` alias, exactly as the real Pass 1
    // scan would when compiling a.bt itself.
    let all_alias_infos = collect_project_alias_infos(&source_files, "test_pkg");

    let core_file = build_dir.join("bt@test_pkg@a.core");
    let options = default_options();
    let diagnostics = compile_file(
        &src_path.join("a.bt"),
        "bt@test_pkg@a",
        &core_file,
        &options,
        &CompileContext {
            hierarchy: ClassHierarchyContext {
                class_module_index,
                class_superclass_index,
                package: beamtalk_core::semantic_analysis::PackageContext::new()
                    .with_classes(all_class_infos)
                    .with_aliases(all_alias_infos)
                    .into_shared(),
            },
            ..CompileContext::default()
        },
        None,
    )
    .expect("Compiling a file whose own alias is also pre-loaded should succeed");

    assert!(core_file.exists());
    assert!(
        diagnostics
            .iter()
            .all(|d| !d.message.contains("Duplicate type alias")),
        "Expected no false duplicate-alias diagnostic when a file's own \
             alias is also present in pre_loaded_aliases, got: {diagnostics:?}"
    );
}

/// `package_identity` is the single source of truth for "which
/// package is this build compiling", consumed by `build` (for
/// `CompilerOptions::current_package`) and `build_class_index` (for the
/// `AliasInfo::package` stamp). Those two must agree or
/// `AliasRegistry::add_pre_loaded`'s seeding-boundary check silently drops
/// every `internal` alias, so pin the mapping directly.
#[test]
fn package_identity_names_stdlib_for_manifest_less_stdlib_mode() {
    let manifest = manifest::PackageManifest {
        name: "my_pkg".to_string(),
        version: "0.1.0".to_string(),
        description: None,
        licenses: None,
        repository: None,
        documentation: None,
        strict_deps: false,
        min_beamtalk: None,
    };

    // A manifest always wins — `--stdlib-mode` never renames a real package.
    assert_eq!(package_identity(Some(&manifest), false), Some("my_pkg"));
    assert_eq!(package_identity(Some(&manifest), true), Some("my_pkg"));

    // Manifest-less: only `--stdlib-mode` has a package boundary, and it is
    // named the same way `build_stdlib::stdlib_compiler_options`
    // and the LSP's `STDLIB_PACKAGE_MARKER` name it.
    assert_eq!(
        package_identity(None, true),
        Some(beamtalk_language_service::STDLIB_PACKAGE_MARKER)
    );
    assert_eq!(package_identity(None, false), None);
}

/// Regression: `beamtalk build --stdlib-mode <dir>` over a bare
/// directory (no `beamtalk.toml`) must still collect cross-file type
/// aliases. This is exactly what `just dialyzer-specs` does — it copies
/// `stdlib/src/*.bt` flat into a temp dir and builds it. Without this,
/// `build_class_index` would return an empty `all_alias_infos` for every
/// manifest-less build, so `supervision_spec.bt`'s `field: restart ::
/// RestartStrategy = #temporary` would never see `actor.bt`'s `type
/// RestartStrategy = ...` and would draw a false state-default type mismatch.
#[test]
fn stdlib_mode_manifest_less_build_collects_cross_file_aliases() {
    let temp = TempDir::new().unwrap();
    let project_path = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();

    // Flat layout with no `beamtalk.toml` and no `src/`, mirroring
    // `dialyzer-specs`' temp dir.
    write_test_file(
        &project_path.join("actor.bt"),
        "type RestartStrategy = #permanent | #transient | #temporary\n\
             typed Value subclass: Policy\n  \
             default -> RestartStrategy => #temporary\n",
    );
    write_test_file(
        &project_path.join("supervision_spec.bt"),
        "typed Value subclass: Spec\n  \
             field: restart :: RestartStrategy = #temporary\n",
    );

    let build_env = setup_build_environment(project_path.as_str()).unwrap();
    assert!(
        build_env.pkg_manifest().is_none(),
        "test fixture must stay manifest-less to exercise the fixed path"
    );
    let dep_ctx = DependencyContext {
        resolved_deps: Vec::new(),
        has_native_deps: false,
    };

    let stdlib_options = beamtalk_core::CompilerOptions {
        stdlib_mode: true,
        ..default_options()
    };
    let index = build_class_index(&build_env, &dep_ctx, &stdlib_options, true).unwrap();
    let restart_alias = index
        .all_alias_infos
        .iter()
        .find(|a| a.name == "RestartStrategy")
        .expect("stdlib-mode build should collect cross-file aliases");
    assert_eq!(
        restart_alias.package.as_deref(),
        Some(beamtalk_language_service::STDLIB_PACKAGE_MARKER),
        "the alias stamp must match the `current_package` `build` sets, or \
             `add_pre_loaded`'s boundary check drops internal stdlib aliases"
    );

    // Control: the same manifest-less directory *without* `--stdlib-mode`
    // keeps the pre-existing same-file-only behaviour — this fix widens
    // the scope for the stdlib build only.
    let plain_index = build_class_index(&build_env, &dep_ctx, &default_options(), true).unwrap();
    assert!(
        plain_index.all_alias_infos.is_empty(),
        "a plain manifest-less directory build has no package boundary and \
             must keep same-file-only alias resolution"
    );
}

/// Regression, symptom level: with cross-file aliases seeded, a
/// `field: x :: SomeAlias = <member>` default whose alias is declared in
/// *another* file draws no "Type mismatch: state ... declared as ...,
/// default is ..." warning. The negative control (no `pre_loaded_aliases`)
/// reproduces the original false positive, proving the assertion is load
/// bearing.
///
/// The fixture alias is deliberately NOT a stdlib alias name: since BT-4039
/// seeds the baked stdlib snapshot as the last resolution tier, a fixture
/// named e.g. `RestartStrategy` would resolve through the snapshot and the
/// negative control could never reproduce its false positive.
#[test]
fn state_default_with_cross_file_alias_draws_no_type_mismatch() {
    let temp = TempDir::new().unwrap();
    let project_path = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
    let src_path = project_path.join("src");
    fs::create_dir_all(&src_path).unwrap();

    write_test_file(
        &src_path.join("policy.bt"),
        "type RestartPolicy = #permanent | #transient | #temporary\n\
             typed Value subclass: Policy\n  \
             default -> RestartPolicy => #temporary\n",
    );
    write_test_file(
        &src_path.join("spec.bt"),
        "typed Value subclass: Spec\n  \
             field: restart :: RestartPolicy = #temporary\n",
    );

    let build_dir = project_path.join("_build/dev/ebin");
    fs::create_dir_all(&build_dir).unwrap();

    let source_files = vec![src_path.join("policy.bt"), src_path.join("spec.bt")];
    let (class_module_index, class_superclass_index, all_class_infos, _cached) =
        build_class_module_index(&source_files, Some(&src_path), "test_pkg").unwrap();
    let all_alias_infos = collect_project_alias_infos(&source_files, "test_pkg");

    let options = default_options();
    let diagnostics = compile_file(
        &src_path.join("spec.bt"),
        "bt@test_pkg@spec",
        &build_dir.join("bt@test_pkg@spec.core"),
        &options,
        &CompileContext {
            hierarchy: ClassHierarchyContext {
                class_module_index: class_module_index.clone(),
                class_superclass_index: class_superclass_index.clone(),
                package: beamtalk_core::semantic_analysis::PackageContext::new()
                    .with_classes(all_class_infos.clone())
                    .with_aliases(all_alias_infos)
                    .into_shared(),
            },
            ..CompileContext::default()
        },
        None,
    )
    .expect("state default typed with a cross-file alias should compile");
    assert!(
        diagnostics
            .iter()
            .all(|d| !d.message.contains("Type mismatch: state")),
        "Expected no false state-default mismatch once cross-file aliases \
             are seeded, got: {diagnostics:?}"
    );

    // Negative control: without `pre_loaded_aliases`, `RestartPolicy`
    // stays an opaque name and the original false positive returns.
    let diagnostics_unfixed = compile_file(
        &src_path.join("spec.bt"),
        "bt@test_pkg@spec_unfixed",
        &build_dir.join("bt@test_pkg@spec_unfixed.core"),
        &options,
        &CompileContext {
            hierarchy: ClassHierarchyContext {
                class_module_index,
                class_superclass_index,
                package: beamtalk_core::semantic_analysis::PackageContext::new()
                    .with_classes(all_class_infos)
                    .into_shared(),
            },
            ..CompileContext::default()
        },
        None,
    )
    .expect("Compile should still succeed (warning, not error)");
    assert!(
        diagnostics_unfixed.iter().any(|d| {
            d.message.contains("Type mismatch: state `restart`")
                && d.message.contains("RestartPolicy")
        }),
        "Expected the negative control (no pre_loaded_aliases) to reproduce \
             the false positive, got: {diagnostics_unfixed:?}"
    );
}

/// `collect_project_protocol_infos`/`collect_all_protocol_infos`
/// and `collect_all_alias_infos` are the merge helpers `build_class_index`
/// uses to combine same-package cross-file protocol/alias metadata with
/// a dependency's exported protocol/alias metadata (`ResolvedDependency`).
/// This test exercises that merge directly — mirroring
/// `test_cross_file_alias_resolution_no_false_type_mismatch`'s pattern
/// for aliases, but for a *dependency-sourced* protocol and alias rather
/// than a same-package cross-file one — and confirms the merged sets,
/// once threaded through `pre_loaded_protocols`/`pre_loaded_aliases`,
/// let a consumer file resolve a protocol name and an alias-typed
/// annotation it never declares itself.
#[test]
fn dependency_protocol_and_alias_infos_merge_and_resolve() {
    use beamtalk_core::semantic_analysis::alias_registry::AliasInfo;
    use beamtalk_core::semantic_analysis::protocol_registry::ProtocolInfo;

    let temp = TempDir::new().unwrap();
    let project_path = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
    let src_path = project_path.join("src");
    fs::create_dir_all(&src_path).unwrap();

    // Consumer file: no protocol/alias declarations of its own, only a
    // reference to a dependency-only protocol name and a parameter
    // annotated with a dependency-only alias.
    write_test_file(
        &src_path.join("consumer.bt"),
        "Object subclass: Consumer\n  \
             useStatus: s :: Status => s\n  \
             greetableInfo => Greetable requiredMethods\n",
    );

    let build_dir = project_path.join("_build/dev/ebin");
    fs::create_dir_all(&build_dir).unwrap();

    let source_files = vec![src_path.join("consumer.bt")];
    let (class_module_index, class_superclass_index, all_class_infos, _cached) =
        build_class_module_index(&source_files, Some(&src_path), "test_pkg").unwrap();

    // Same-package cross-file collections are empty here (single file,
    // no protocol/alias declarations) — this test's focus is the
    // dependency-sourced side of the merge.
    let source_protocol_infos = collect_project_protocol_infos(&source_files);
    let source_alias_infos = collect_project_alias_infos(&source_files, "test_pkg");
    assert!(source_protocol_infos.is_empty());
    assert!(source_alias_infos.is_empty());

    // Simulate a resolved dependency exporting a `Greetable` protocol and
    // a public `Status` alias (`ResolvedDependency.protocol_infos` /
    // `.alias_infos`, as populated by `build_dep_class_index`).
    let dep_protocol_infos = vec![ProtocolInfo {
        name: "Greetable".into(),
        type_params: vec![],
        methods: vec![],
        class_methods: vec![],
        package: None,
        span: beamtalk_core::source_analysis::Span::default(),

        provided: vec![],
    }];
    let dep_alias_infos = vec![AliasInfo {
        name: "Status".into(),
        params: vec![],
        annotation: beamtalk_core::ast::TypeAnnotation::Simple(
            beamtalk_core::ast::Identifier::new(
                "Symbol",
                beamtalk_core::source_analysis::Span::default(),
            ),
        ),
        is_internal: false,
        package: Some("dep_types".into()),
        span: beamtalk_core::source_analysis::Span::default(),

        file: None,
    }];

    let all_protocol_infos =
        collect_all_protocol_infos(&[&source_protocol_infos, &dep_protocol_infos]);
    let all_alias_infos = collect_all_alias_infos(&[&source_alias_infos, &dep_alias_infos]);
    assert_eq!(all_protocol_infos.len(), 1);
    assert_eq!(all_alias_infos.len(), 1);

    let core_file = build_dir.join("bt@test_pkg@consumer.core");
    let options = default_options();
    let diagnostics = compile_file(
        &src_path.join("consumer.bt"),
        "bt@test_pkg@consumer",
        &core_file,
        &options,
        &CompileContext {
            hierarchy: ClassHierarchyContext {
                class_module_index,
                class_superclass_index,
                package: beamtalk_core::semantic_analysis::PackageContext::new()
                    .with_classes(all_class_infos)
                    .with_protocols(all_protocol_infos)
                    .with_aliases(all_alias_infos)
                    .into_shared(),
            },
            ..CompileContext::default()
        },
        None,
    )
    .expect("Compiling with dependency-merged protocol/alias infos should succeed");

    assert!(core_file.exists());
    assert!(
        diagnostics.iter().all(|d| d.category
            != Some(beamtalk_core::source_analysis::DiagnosticCategory::UnresolvedClass)),
        "Dependency-sourced Greetable/Status must not be reported unresolved \
             once merged into pre_loaded_protocols/pre_loaded_aliases, got: {diagnostics:?}"
    );
}

/// Cross-module `AliasRegistry` wiring into codegen — the
/// codegen counterpart of `test_cross_file_alias_resolution_no_false_type_mismatch`
/// above. File A declares `type Direction = ...`; file B has no alias
/// declarations of its own, only a method parameter explicitly
/// annotated `:: Direction`. Without `pre_loaded_aliases` threaded through,
/// `compile_file`'s codegen call (`write_core_erlang_with_bindings` →
/// `CodegenOptions`) would only ever build
/// `AliasRegistry::from_module_declarations(module)` — B's own
/// (empty) `type_aliases` — so this parameter's generated `-spec` would fall
/// through to `any()` even though semantic analysis already
/// resolves the reference correctly. With `pre_loaded_aliases` threaded
/// through (`ClassHierarchyContext::pre_loaded_aliases` →
/// `codegen_hierarchy` → `CodegenOptions::with_pre_loaded_aliases`), B's
/// generated `.core` file must contain a `user_type` reference to the
/// alias declared in A, plus the matching named `-type` declaration (an
/// `erlc` compile error otherwise).
#[test]
fn test_cross_file_alias_reference_emits_user_type_in_generated_core_erlang() {
    let temp = TempDir::new().unwrap();
    let project_path = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
    let src_path = project_path.join("src");
    fs::create_dir_all(&src_path).unwrap();

    write_test_file(
        &src_path.join("a.bt"),
        "type Direction = #north | #south | #east | #west\n\
             Value subclass: A\n  heading -> Direction => #north\n",
    );
    write_test_file(
        &src_path.join("b.bt"),
        "Object subclass: B\n  useDirection: d :: Direction => d\n",
    );

    let build_dir = project_path.join("_build/dev/ebin");
    fs::create_dir_all(&build_dir).unwrap();

    let source_files = vec![src_path.join("a.bt"), src_path.join("b.bt")];
    let (class_module_index, class_superclass_index, all_class_infos, _cached_asts) =
        build_class_module_index(&source_files, Some(&src_path), "test_pkg").unwrap();
    let all_alias_infos = collect_project_alias_infos(&source_files, "test_pkg");

    let core_file = build_dir.join("bt@test_pkg@b.core");
    let options = default_options();
    compile_file(
        &src_path.join("b.bt"),
        "bt@test_pkg@b",
        &core_file,
        &options,
        &CompileContext {
            hierarchy: ClassHierarchyContext {
                class_module_index,
                class_superclass_index,
                package: beamtalk_core::semantic_analysis::PackageContext::new()
                    .with_classes(all_class_infos)
                    .with_aliases(all_alias_infos)
                    .into_shared(),
            },
            ..CompileContext::default()
        },
        None,
    )
    .expect("Cross-file alias-typed parameter should compile without errors");

    let core_src = fs::read_to_string(&core_file).unwrap();
    assert!(
        core_src.contains("{'user_type', 0, 'direction', []}"),
        "parameter typed with a cross-file alias should emit a user_type reference in the \
             generated Core Erlang. Got:\n{core_src}"
    );
    assert!(
        core_src.contains("'direction'"),
        "module must declare the matching named -type for the cross-file alias. \
             Got:\n{core_src}"
    );
}

/// BT-6671: aliases of two other files with one Erlang `-type` are an error in
/// the class that uses both, naming the aliases and their files (it reached
/// `erlc` as a duplicate `-type`). A class that uses one of them compiles.
#[test]
fn colliding_alias_type_names_are_reported_where_both_are_used() {
    let temp = TempDir::new().unwrap();
    let project_path = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
    let src_path = project_path.join("src");
    let build_dir = project_path.join("_build/dev/ebin");
    fs::create_dir_all(&src_path).unwrap();
    fs::create_dir_all(&build_dir).unwrap();
    let files = [
        ("a", "type MyType = Integer\n"),
        ("b", "type My_type = String\n"),
        (
            "c",
            "Object subclass: C\n  one: x :: MyType => x\n  two: x :: My_type => x\n",
        ),
        ("d", "Object subclass: D\n  one: x :: MyType => x\n"),
        ("e", "Object subclass: E\n  two: x :: My_type => x\n"),
    ];
    let source_files: Vec<Utf8PathBuf> = files
        .iter()
        .map(|(name, source)| {
            let path = src_path.join(format!("{name}.bt"));
            write_test_file(&path, source);
            path
        })
        .collect();
    let (class_module_index, class_superclass_index, all_class_infos, _cached_asts) =
        build_class_module_index(&source_files, Some(&src_path), "test_pkg").unwrap();
    let ctx = CompileContext {
        hierarchy: ClassHierarchyContext {
            class_module_index,
            class_superclass_index,
            package: beamtalk_core::semantic_analysis::PackageContext::new()
                .with_classes(all_class_infos)
                .with_aliases(collect_project_alias_infos(&source_files, "test_pkg"))
                .into_shared(),
        },
        ..CompileContext::default()
    };
    let compile = |name: &str| {
        let module = format!("bt@test_pkg@{name}");
        compile_file(
            &src_path.join(format!("{name}.bt")),
            &module,
            &build_dir.join(format!("{module}.core")),
            &default_options(),
            &ctx,
            None,
        )
    };

    let error = format!("{:?}", compile("c").expect_err("both aliases are used"));
    // Miette may wrap the message.
    let error = error.split_whitespace().collect::<Vec<_>>().join(" ");
    for part in ["`MyType`", "`My_type`", "a.bt", "b.bt", "`my_type()`"] {
        assert!(error.contains(part), "missing {part}: {error}");
    }
    for name in ["d", "e"] {
        compile(name).unwrap_or_else(|e| panic!("{name}.bt uses one alias: {e:?}"));
    }
}

/// BT-3668: `build_class_index` flattens a cross-file trait's provided methods
/// into the `ClassInfo` of the class that `uses:` it — on a cold build and on
/// a second build where Pass 1 serves every file from its cache (no
/// `cached_asts` entry, so the file is re-read) — while leaving a same-named
/// dependency class alone and keeping Pass 1's `surface_incomplete` marker.
#[test]
fn build_class_index_flattens_cross_file_trait_provisions() {
    use beamtalk_core::semantic_analysis::class_hierarchy::ClassInfo;

    let temp = TempDir::new().unwrap();
    let project_path = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
    let src_path = project_path.join("src");
    fs::create_dir_all(&src_path).unwrap();
    write_test_file(
        &project_path.join("beamtalk.toml"),
        "[package]\nname = \"test_pkg\"\nversion = \"0.1.0\"\n",
    );
    write_test_file(
        &src_path.join("tagged.bt"),
        "Protocol define: Tagged\n  name -> String\n\n  tag -> String => self name\n",
    );
    write_test_file(
        &src_path.join("widget.bt"),
        "Object subclass: Widget\n  uses: Tagged\n  name -> String => \"w\"\n",
    );
    write_test_file(
        &src_path.join("caller.bt"),
        "Object subclass: Caller\n  describe: w :: Widget -> String => w tag\n",
    );

    let build_env = setup_build_environment(project_path.as_str()).unwrap();
    let dep_ctx = DependencyContext {
        resolved_deps: Vec::new(),
        has_native_deps: false,
    };
    let provides_tag = |infos: &[ClassInfo]| {
        let mut widgets = infos
            .iter()
            .filter(|c| c.name == "Widget" && c.package.as_deref() == Some("test_pkg"))
            .peekable();
        // Non-vacuous: a package-stamped Widget must exist and carry `tag`.
        widgets.peek().is_some() && widgets.all(|c| c.methods.iter().any(|m| m.selector == "tag"))
    };

    // Cold build: every file has a `cached_asts` entry.
    let cold = build_class_index(&build_env, &dep_ctx, &default_options(), true).unwrap();
    assert!(
        cold.all_class_infos.iter().any(|c| c.name == "Widget"),
        "Widget must be indexed"
    );
    assert!(
        provides_tag(&cold.all_class_infos),
        "cold build: Widget's ClassInfo must carry Tagged's `tag`"
    );

    // Second build: Pass 1 serves every file from its cache, so the trait
    // user is re-read from disk instead.
    let warm = build_class_index(&build_env, &dep_ctx, &default_options(), false).unwrap();
    assert!(
        warm.cached_asts.is_empty(),
        "second build must be cache-fresh: {:?}",
        warm.cached_asts.keys().collect::<Vec<_>>()
    );
    assert!(
        provides_tag(&warm.all_class_infos),
        "cache-fresh build: Widget's ClassInfo must carry Tagged's `tag`"
    );

    // Direct check of the slot filter and the `surface_incomplete` marker.
    let mut infos = warm.all_class_infos.clone();
    let widget = infos.iter().position(|c| c.name == "Widget").unwrap();
    let mut dep_widget = infos[widget].clone();
    dep_widget.package = Some("other_pkg".into());
    dep_widget.methods.retain(|m| m.selector != "tag");
    infos.push(dep_widget);
    infos[widget].surface_incomplete = true;
    infos[widget].methods.retain(|m| m.selector != "tag");
    crate::commands::build::class_index::flatten_trait_user_class_infos(
        &mut infos,
        &warm.file_protocol_uses,
        &HashMap::new(),
        &warm.all_protocol_defs,
        &warm.class_module_index,
        build_env.source_root.as_deref(),
        "test_pkg",
    );
    assert!(
        infos[widget].methods.iter().any(|m| m.selector == "tag"),
        "the package's own Widget is re-flattened"
    );
    assert!(
        infos[widget].surface_incomplete,
        "Pass 1's completeness marker is kept"
    );
    let dep = infos.last().unwrap();
    assert_eq!(dep.package.as_deref(), Some("other_pkg"));
    assert!(
        !dep.methods.iter().any(|m| m.selector == "tag"),
        "a same-named dependency class is left alone"
    );
}

/// BT-3673: flattening runs in sorted path order whatever the cache state, so
/// a class duplicated across two files gets the same `ClassInfo` whether both
/// files are cached (clean build), neither is (fully cache-fresh), or only one
/// is (incremental build).
#[test]
fn flatten_trait_user_class_infos_is_independent_of_cache_state() {
    let temp = TempDir::new().unwrap();
    let project_path = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
    let src_path = project_path.join("src");
    fs::create_dir_all(&src_path).unwrap();
    write_test_file(
        &project_path.join("beamtalk.toml"),
        "[package]\nname = \"test_pkg\"\nversion = \"0.1.0\"\n",
    );
    write_test_file(
        &src_path.join("tagged.bt"),
        "Protocol define: Tagged\n  name -> String\n\n  tag -> String => self name\n",
    );
    // `Widget` is declared in both files; the later path must win.
    write_test_file(
        &src_path.join("widget_a.bt"),
        "Object subclass: Widget\n  uses: Tagged\n  name -> String => \"a\"\n  onlyInA -> Integer => 1\n",
    );
    write_test_file(
        &src_path.join("widget_b.bt"),
        "Object subclass: Widget\n  uses: Tagged\n  name -> String => \"b\"\n  onlyInB -> Integer => 2\n",
    );

    let build_env = setup_build_environment(project_path.as_str()).unwrap();
    let dep_ctx = DependencyContext {
        resolved_deps: Vec::new(),
        has_native_deps: false,
    };
    let cold = build_class_index(&build_env, &dep_ctx, &default_options(), true).unwrap();
    let a = src_path.join("widget_a.bt");
    let b = src_path.join("widget_b.bt");
    assert!(cold.cached_asts.contains_key(&a) && cold.cached_asts.contains_key(&b));

    let selectors = |cached: &HashMap<Utf8PathBuf, CachedAst>| {
        let mut infos = cold.all_class_infos.clone();
        crate::commands::build::class_index::flatten_trait_user_class_infos(
            &mut infos,
            &cold.file_protocol_uses,
            cached,
            &cold.all_protocol_defs,
            &cold.class_module_index,
            build_env.source_root.as_deref(),
            "test_pkg",
        );
        let widget = infos
            .iter()
            .rev()
            .find(|c| c.name == "Widget" && c.package.as_deref() == Some("test_pkg"))
            .unwrap();
        let mut sels: Vec<String> = widget
            .methods
            .iter()
            .map(|m| m.selector.to_string())
            .collect();
        sels.sort();
        sels
    };
    let all_cached = selectors(&cold.cached_asts);
    assert!(
        all_cached.contains(&"tag".to_string()),
        "flattened: {all_cached:?}"
    );

    let without = |skip: &Utf8PathBuf| -> HashMap<Utf8PathBuf, CachedAst> {
        cold.cached_asts
            .iter()
            .filter(|(f, _)| *f != skip)
            .map(|(f, c)| {
                (
                    f.clone(),
                    CachedAst {
                        source: c.source.clone(),
                        module: c.module.clone(),
                        diagnostics: c.diagnostics.clone(),
                    },
                )
            })
            .collect()
    };
    let only_a = without(&b);
    let only_b = without(&a);
    assert_eq!(selectors(&only_a), all_cached, "incremental (a cached)");
    assert_eq!(selectors(&only_b), all_cached, "incremental (b cached)");
    assert_eq!(selectors(&HashMap::new()), all_cached, "cache-fresh");
}

/// BT-3679: when a package declares `Widget` in two files, only the file that
/// wins the class index gets its flattened `ClassInfo` written to the
/// `Widget` slot — on a cold build, a cache-fresh one and incremental builds
/// where only the earlier, or only the later, file changed. The earlier
/// file's `uses: Tagged` must not leak into the later, trait-less `Widget`;
/// when the later file also `uses:` the trait, the provisions stay.
#[test]
fn flatten_trait_user_class_infos_ignores_a_shadowed_same_named_class() {
    let tag_in_last_widget = |later_uses_trait: bool| -> [bool; 4] {
        let temp = TempDir::new().unwrap();
        let project_path = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
        let src_path = project_path.join("src");
        fs::create_dir_all(&src_path).unwrap();
        write_test_file(
            &project_path.join("beamtalk.toml"),
            "[package]\nname = \"test_pkg\"\nversion = \"0.1.0\"\n",
        );
        write_test_file(
            &src_path.join("tagged.bt"),
            "Protocol define: Tagged\n  name -> String\n\n  tag -> String => self name\n",
        );
        write_test_file(
            &src_path.join("widget_a.bt"),
            "Object subclass: Widget\n  uses: Tagged\n  name -> String => \"a\"\n",
        );
        let later_uses = if later_uses_trait {
            "  uses: Tagged\n"
        } else {
            ""
        };
        write_test_file(
            &src_path.join("widget_b.bt"),
            &format!("Object subclass: Widget\n{later_uses}  name -> String => \"b\"\n"),
        );

        let build_env = setup_build_environment(project_path.as_str()).unwrap();
        let dep_ctx = DependencyContext {
            resolved_deps: Vec::new(),
            has_native_deps: false,
        };
        let has_tag = |index: &crate::commands::build::class_index::ClassIndexResult| {
            index
                .all_class_infos
                .iter()
                .rev()
                .find(|c| c.name == "Widget" && c.package.as_deref() == Some("test_pkg"))
                .expect("Widget is indexed")
                .methods
                .iter()
                .any(|m| m.selector == "tag")
        };
        let cold = build_class_index(&build_env, &dep_ctx, &default_options(), true).unwrap();
        let warm = build_class_index(&build_env, &dep_ctx, &default_options(), false).unwrap();
        assert!(warm.cached_asts.is_empty(), "second build is cache-fresh");

        // Incremental: only the earlier file is stale, then only the later one.
        // Pass 1 must pick the same winning `Widget` as the cold build.
        let touch = |file: &str| {
            let path = src_path.join(file);
            let source = fs::read_to_string(&path).unwrap();
            write_test_file(&path, &format!("{source}\n// touched\n"));
        };
        touch("widget_a.bt");
        let only_a = build_class_index(&build_env, &dep_ctx, &default_options(), false).unwrap();
        touch("widget_b.bt");
        let only_b = build_class_index(&build_env, &dep_ctx, &default_options(), false).unwrap();
        [
            has_tag(&cold),
            has_tag(&warm),
            has_tag(&only_a),
            has_tag(&only_b),
        ]
    };

    assert_eq!(
        tag_in_last_widget(false),
        [false; 4],
        "a later Widget without `uses:` is the real class: no `tag`"
    );
    assert_eq!(
        tag_in_last_widget(true),
        [true; 4],
        "a later Widget that also uses Tagged carries `tag`"
    );
}

// ── Pass 1 with a class duplicated across files (BT-3686) ───────────────

/// A package declaring `Widget` in `widget_a.bt` and `widget_b.bt` (`b` wins in
/// a cold build), each flattening the cross-file trait `Tagged`.
fn duplicate_widget_project() -> (TempDir, Utf8PathBuf) {
    let temp = TempDir::new().unwrap();
    let project_path = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
    let src_path = project_path.join("src");
    fs::create_dir_all(&src_path).unwrap();
    write_test_file(
        &project_path.join("beamtalk.toml"),
        "[package]\nname = \"test_pkg\"\nversion = \"0.1.0\"\n",
    );
    write_test_file(
        &src_path.join("tagged.bt"),
        "Protocol define: Tagged\n  name -> String\n\n  tag -> String => self name\n",
    );
    write_test_file(
        &src_path.join("widget_a.bt"),
        "Object subclass: Widget\n  uses: Tagged\n  name -> String => \"a\"\n  fromA => 1\n",
    );
    write_test_file(
        &src_path.join("widget_b.bt"),
        "Object subclass: Widget\n  uses: Tagged\n  name -> String => \"b\"\n  fromB => 2\n",
    );
    (temp, project_path)
}

/// Everything Pass 1 hands the rest of the build, in a comparable shape.
#[derive(Debug, PartialEq)]
struct Pass1Snapshot {
    class_module_index: std::collections::BTreeMap<String, String>,
    class_superclass_index: std::collections::BTreeMap<String, String>,
    all_class_infos: Vec<beamtalk_core::semantic_analysis::class_hierarchy::ClassInfo>,
    analysis_surface_hash: String,
}

/// Pass 1 over `project_path` as it is on disk now: incrementally (`force`
/// `false`, using whatever cache an earlier build left) or from scratch.
fn pass1_snapshot(project_path: &Utf8Path, force: bool) -> Pass1Snapshot {
    let build_env = setup_build_environment(project_path.as_str()).unwrap();
    let dep_ctx = DependencyContext {
        resolved_deps: Vec::new(),
        has_native_deps: false,
    };
    let index = build_class_index(&build_env, &dep_ctx, &default_options(), force).unwrap();
    Pass1Snapshot {
        class_module_index: index.class_module_index.into_iter().collect(),
        class_superclass_index: index.class_superclass_index.into_iter().collect(),
        all_class_infos: index.all_class_infos,
        analysis_surface_hash: index.analysis_surface_hash,
    }
}

fn widget_selectors(snapshot: &Pass1Snapshot) -> Vec<String> {
    let widget = snapshot
        .all_class_infos
        .iter()
        .rev()
        .find(|c| c.name == "Widget")
        .expect("Widget is indexed");
    let mut selectors: Vec<String> = widget
        .methods
        .iter()
        .map(|m| m.selector.to_string())
        .filter(|s| s.starts_with("from"))
        .collect();
    selectors.sort();
    selectors
}

/// A cache-fresh incremental Pass 1 equals a cold one for a duplicated class:
/// both declarations are indexed, the later file wins.
#[test]
fn incremental_pass1_equals_cold_for_a_duplicated_class() {
    let (_temp, project) = duplicate_widget_project();
    pass1_snapshot(&project, true);

    let warm = pass1_snapshot(&project, false);
    let cold = pass1_snapshot(&project, true);

    assert_eq!(warm, cold);
    assert_eq!(
        warm.class_module_index.get("Widget").map(String::as_str),
        Some("bt@test_pkg@widget_b")
    );
    assert_eq!(widget_selectors(&warm), ["fromB"]);
}

/// BT-3686: the winning file of a duplicated class is edited to drop it. The
/// class must then resolve to the remaining declaration, as in a cold build.
#[test]
fn incremental_pass1_resolves_a_duplicated_class_when_the_winner_drops_it() {
    let (_temp, project) = duplicate_widget_project();
    pass1_snapshot(&project, true);
    write_test_file(
        &project.join("src/widget_b.bt"),
        "Object subclass: Gadget\n  name -> String => \"b\"\n",
    );

    let incremental = pass1_snapshot(&project, false);
    let cold = pass1_snapshot(&project, true);

    assert_eq!(
        incremental
            .class_module_index
            .get("Widget")
            .map(String::as_str),
        Some("bt@test_pkg@widget_a"),
        "Widget must resolve to widget_a once widget_b stops declaring it"
    );
    assert_eq!(widget_selectors(&incremental), ["fromA"]);
    assert_eq!(incremental, cold);
}

/// BT-3686: the winning file of a duplicated class is deleted.
#[test]
fn incremental_pass1_resolves_a_duplicated_class_when_the_winner_is_deleted() {
    let (_temp, project) = duplicate_widget_project();
    pass1_snapshot(&project, true);
    fs::remove_file(project.join("src/widget_b.bt")).unwrap();

    let incremental = pass1_snapshot(&project, false);
    let cold = pass1_snapshot(&project, true);

    assert_eq!(
        incremental
            .class_module_index
            .get("Widget")
            .map(String::as_str),
        Some("bt@test_pkg@widget_a"),
        "Widget must resolve to widget_a once widget_b is deleted"
    );
    assert_eq!(widget_selectors(&incremental), ["fromA"]);
    assert_eq!(incremental, cold);
}

/// The loser of a duplicated class is edited while the winner stays cache-fresh.
#[test]
fn incremental_pass1_equals_cold_when_only_the_losing_duplicate_changes() {
    let (_temp, project) = duplicate_widget_project();
    pass1_snapshot(&project, true);
    write_test_file(
        &project.join("src/widget_a.bt"),
        "Object subclass: Widget\n  uses: Tagged\n  name -> String => \"a\"\n  fromA => 10\n",
    );

    let incremental = pass1_snapshot(&project, false);
    let cold = pass1_snapshot(&project, true);

    assert_eq!(incremental, cold);
}

/// BT-4039: `field: t :: Timeout = 5` where `Timeout` is the *stdlib*
/// alias (`type Timeout = Integer | #infinity` in `timeout_proxy.bt`)
/// draws no "Type mismatch: state" warning — with no project aliases
/// seeded at all, so the only way `Timeout` can resolve is through
/// `analyse_full`'s baked stdlib snapshot tier.
#[test]
fn bt4039_stdlib_alias_union_field_default_draws_no_type_mismatch() {
    let temp = TempDir::new().unwrap();
    let project_path = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
    let src_path = project_path.join("src");
    fs::create_dir_all(&src_path).unwrap();

    write_test_file(
        &src_path.join("spec.bt"),
        "typed Value subclass: Spec\n  \
             field: a :: Timeout = 5\n  \
             field: b :: Timeout = #infinity\n  \
             field: c :: ShutdownTimeout = 5\n  \
             field: d :: ShutdownTimeout = #brutalKill\n",
    );

    let build_dir = project_path.join("_build/dev/ebin");
    fs::create_dir_all(&build_dir).unwrap();

    let source_files = vec![src_path.join("spec.bt")];
    let (class_module_index, class_superclass_index, all_class_infos, _cached) =
        build_class_module_index(&source_files, Some(&src_path), "test_pkg").unwrap();

    let options = default_options();
    let diagnostics = compile_file(
        &src_path.join("spec.bt"),
        "bt@test_pkg@spec",
        &build_dir.join("bt@test_pkg@spec.core"),
        &options,
        &CompileContext {
            hierarchy: ClassHierarchyContext {
                class_module_index,
                class_superclass_index,
                // Deliberately no pre_loaded_aliases: stdlib aliases must
                // resolve via the baked snapshot, not project seeding.,
                package: beamtalk_core::semantic_analysis::PackageContext::new()
                    .with_classes(all_class_infos)
                    .into_shared(),
            },
            ..CompileContext::default()
        },
        None,
    )
    .expect("stdlib alias-typed field defaults should compile");
    assert!(
        diagnostics
            .iter()
            .all(|d| !d.message.contains("Type mismatch: state")),
        "Expected no false state-default mismatch for stdlib alias unions, got: {diagnostics:?}"
    );

    // Negative control: a genuinely incompatible default still warns,
    // rendering the stdlib alias with its baked expansion.
    write_test_file(
        &src_path.join("bad.bt"),
        "typed Value subclass: Bad\n  \
             field: t :: Timeout = \"bad\"\n",
    );
    let diagnostics_bad = compile_file(
        &src_path.join("bad.bt"),
        "bt@test_pkg@bad",
        &build_dir.join("bt@test_pkg@bad.core"),
        &options,
        &CompileContext {
            hierarchy: ClassHierarchyContext {
                class_module_index: build_class_module_index(
                    &[src_path.join("bad.bt")],
                    Some(&src_path),
                    "test_pkg",
                )
                .unwrap()
                .0,
                ..ClassHierarchyContext::default()
            },
            ..CompileContext::default()
        },
        None,
    )
    .expect("Compile should still succeed (warning, not error)");
    assert!(
        diagnostics_bad.iter().any(|d| d
            .message
            .contains("Type mismatch: state `t` declared as Timeout (Integer | #infinity)")),
        "Expected the mismatch to render the baked stdlib expansion, got: {diagnostics_bad:?}"
    );
}

/// BT-4039, package-local tier: `field: t :: LocalTimeout = 5` where
/// `LocalTimeout` is a cross-file (package-local) alias with an Integer
/// member draws no "Type mismatch: state" warning. Sibling to
/// `state_default_with_cross_file_alias_draws_no_type_mismatch`, which
/// covers the Symbol-member shape (`RestartStrategy`).
#[test]
fn bt4039_cross_file_alias_union_integer_default_draws_no_type_mismatch() {
    let temp = TempDir::new().unwrap();
    let project_path = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
    let src_path = project_path.join("src");
    fs::create_dir_all(&src_path).unwrap();

    write_test_file(
        &src_path.join("timeouts.bt"),
        "type LocalTimeout = Integer | #infinity\n",
    );
    write_test_file(
        &src_path.join("spec.bt"),
        "typed Value subclass: Spec\n  \
             field: t :: LocalTimeout = 5\n",
    );

    let build_dir = project_path.join("_build/dev/ebin");
    fs::create_dir_all(&build_dir).unwrap();

    let source_files = vec![src_path.join("timeouts.bt"), src_path.join("spec.bt")];
    let (class_module_index, class_superclass_index, all_class_infos, _cached) =
        build_class_module_index(&source_files, Some(&src_path), "test_pkg").unwrap();
    let all_alias_infos = collect_project_alias_infos(&source_files, "test_pkg");
    assert!(
        all_alias_infos.iter().any(|a| a.name == "LocalTimeout"),
        "Pass 1 should extract the LocalTimeout alias"
    );

    let options = default_options();
    let diagnostics = compile_file(
        &src_path.join("spec.bt"),
        "bt@test_pkg@spec",
        &build_dir.join("bt@test_pkg@spec.core"),
        &options,
        &CompileContext {
            hierarchy: ClassHierarchyContext {
                class_module_index,
                class_superclass_index,
                package: beamtalk_core::semantic_analysis::PackageContext::new()
                    .with_classes(all_class_infos)
                    .with_aliases(all_alias_infos)
                    .into_shared(),
            },
            ..CompileContext::default()
        },
        None,
    )
    .expect("should compile");
    assert!(
        diagnostics
            .iter()
            .all(|d| !d.message.contains("Type mismatch: state")),
        "Expected no false state-default mismatch, got: {diagnostics:?}"
    );
}

/// BT-4151: compiles `app`'s `src/widget.bt` (a sealed Value class whose own
/// method sends to a `Widget`-typed parameter) as `module_name`, against its
/// own Pass 1 index plus, when `rival_package` is set, that package's
/// same-named `Widget` — as a dependency would contribute it — and returns
/// the generated `.core` text.
fn compile_own_widget_against(module_name: &str, rival_package: Option<&str>) -> String {
    let temp = TempDir::new().unwrap();
    let root = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
    let widget_src = "sealed Value subclass: Widget\n  field: x :: Integer = 0\n  \
                      same: other :: Widget -> Integer =>\n    other x\n";
    let src_path = root.join("app/src");
    fs::create_dir_all(&src_path).unwrap();
    write_test_file(&src_path.join("widget.bt"), widget_src);
    let source_files = vec![src_path.join("widget.bt")];
    let (class_module_index, class_superclass_index, mut all_class_infos, _asts) =
        build_class_module_index(&source_files, Some(&src_path), "app").unwrap();
    if let Some(rival) = rival_package {
        let dep_src = root.join(rival).join("src");
        fs::create_dir_all(&dep_src).unwrap();
        write_test_file(&dep_src.join("widget.bt"), widget_src);
        let (_, _, dep_infos, _) =
            build_class_module_index(&[dep_src.join("widget.bt")], Some(&dep_src), rival).unwrap();
        all_class_infos.extend(dep_infos);
    }
    let build_dir = root.join("_build");
    fs::create_dir_all(&build_dir).unwrap();
    let core_file = build_dir.join(format!("{module_name}.core"));
    let options = beamtalk_core::CompilerOptions {
        current_package: Some("app".to_string()),
        ..default_options()
    };
    compile_file(
        &src_path.join("widget.bt"),
        module_name,
        &core_file,
        &options,
        &CompileContext {
            hierarchy: ClassHierarchyContext {
                class_module_index,
                class_superclass_index,
                package: beamtalk_core::semantic_analysis::PackageContext::new()
                    .with_classes(all_class_infos)
                    .into_shared(),
            },
            ..CompileContext::default()
        },
        None,
    )
    .expect("widget should compile");
    fs::read_to_string(&core_file).unwrap()
}

#[test]
fn own_sealed_class_shadowed_by_a_dependency_stays_dynamic_in_its_own_file() {
    // Analysis drops the dependency's same-named `Widget` from this file's
    // cross-file classes; codegen must still see it, because both classes
    // collide into one last-wins runtime class.
    let core = compile_own_widget_against("bt@app@widget", Some("json"));
    assert!(
        !core.contains("'dispatch'('x'") && !core.contains("apply '__method_x'/1("),
        "a sealed class shadowed by a dependency must not direct-dispatch. Got:\n{core}"
    );
}

#[test]
fn own_sealed_class_without_a_rival_sends_direct_in_its_own_file() {
    // Positive control: its own Pass 1 entry is the class itself, not a rival.
    let core = compile_own_widget_against("bt@app@widget", None);
    assert!(
        // BT-4473: the own class's arm, called locally.
        core.contains("apply '__method_x'/1("),
        "an unshadowed sealed class should direct-dispatch. Got:\n{core}"
    );
}

#[test]
fn own_sealed_class_in_unqualified_test_module_is_not_its_own_rival() {
    // BT-4152 shape: `beamtalk test` emits `bt@<stem>` (no package in the
    // module name) while Pass 1 stamps the class with `app`. That entry is
    // still the class itself, so the send stays direct.
    let core = compile_own_widget_against("bt@widget", None);
    assert!(
        core.contains("apply '__method_x'/1("),
        "a test-module class must not be flagged as shadowing itself. Got:\n{core}"
    );
}

/// BT-4615: a dependency method declared `-> Secret`, where `Secret` is an
/// `internal type` of the dependency, must not resolve to an unknown nominal
/// type `Secret` in the consumer. The dependency expands the alias when it
/// exports its signatures, so `x :: Integer := vault thing` is clean and
/// `x :: String := vault thing` is still a type error.
#[test]
fn dependency_internal_alias_in_signature_expands_for_consumer() {
    use beamtalk_core::source_analysis::DiagnosticCategory;

    let temp = TempDir::new().unwrap();
    let root = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
    let dep_dir = root.join("dep_secret");
    fs::create_dir_all(&dep_dir).unwrap();
    fs::write(
        dep_dir.join("beamtalk.toml"),
        "[package]\nname = \"dep_secret\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    fs::create_dir_all(dep_dir.join("src")).unwrap();
    write_test_file(
        &dep_dir.join("src/vault.bt"),
        "internal type Secret = Integer\n\
         Object subclass: Vault\n  thing -> Secret => 42\n",
    );
    let (_, dep_class_infos, _, _, _, _) =
        crate::commands::deps::path::build_dep_class_index(&dep_dir, "dep_secret", &[]).unwrap();

    let src_path = root.join("src");
    fs::create_dir_all(&src_path).unwrap();
    let build_dir = root.join("_build/dev/ebin");
    fs::create_dir_all(&build_dir).unwrap();

    let type_errors = |annotation: &str| {
        let file = src_path.join("consumer.bt");
        write_test_file(
            &file,
            &format!(
                "Object subclass: Consumer\n  \
                 run: vault :: Vault =>\n    x :: {annotation} := vault thing\n    x\n"
            ),
        );
        let (class_module_index, class_superclass_index, mut all_class_infos, _) =
            build_class_module_index(std::slice::from_ref(&file), Some(&src_path), "consumer")
                .unwrap();
        all_class_infos.extend(dep_class_infos.clone());
        let core_file = build_dir.join("bt@consumer@consumer.core");
        compile_file(
            &file,
            "bt@consumer@consumer",
            &core_file,
            &default_options(),
            &CompileContext {
                hierarchy: ClassHierarchyContext {
                    class_module_index,
                    class_superclass_index,
                    package: beamtalk_core::semantic_analysis::PackageContext::new()
                        .with_classes(all_class_infos)
                        .into_shared(),
                },
                ..CompileContext::default()
            },
            None,
        )
        .expect("consumer compiles")
        .into_iter()
        .filter(|d| d.category == Some(DiagnosticCategory::Type))
        .collect::<Vec<_>>()
    };

    assert!(
        type_errors("Integer").is_empty(),
        "the alias's expansion is Integer: {:?}",
        type_errors("Integer")
    );
    assert!(
        !type_errors("String").is_empty(),
        "a String binding of an Integer result is still a type error"
    );
}
