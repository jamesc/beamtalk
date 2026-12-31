// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! `BUnit` test runner: discover `TestCase` subclasses and run tests via `EUnit`.
//!
//! **DDD Context:** CLI / Test System
//!
//! Discovers `.bt` files containing `TestCase subclass:` definitions,
//! compiles them through the normal pipeline, generates `EUnit` wrapper
//! modules, and runs tests with formatted output.
//!
//! Also discovers doc tests (`// =>` assertions in `///` doc comments)
//! and generates synthetic test modules for them.
//!
//! Part of ADR 0014 (Beamtalk Test Framework), Phase 2.

use crate::beam_compiler::{BeamCompiler, ClassHierarchyContext};
use beamtalk_cli::env::Env;
use beamtalk_core::file_walker::FileWalker;
use beamtalk_core::semantic_analysis::type_checker::NativeTypeRegistry;
use beamtalk_process::{errln, outln, styled::Styled};
use camino::{Utf8Path, Utf8PathBuf};
use miette::{Context, IntoDiagnostic, Result};
use std::collections::{HashMap, HashSet};
use std::fs;
use std::time::Instant;
use tracing::{debug, info, instrument, warn};

use super::build::compile_loop::SourceUnit;
use super::build::{
    CachedAst, MergedPackageInputs, NativeScope, PackageCompileInputs, PackageSurface,
    SurfaceInputs,
};
#[cfg(test)]
use super::fixture::test_compile_scope;
use super::fixture::{FixtureCompiler, FixtureScope, fixture_module_name};
use super::repl::color::{self, Painter};
use super::util;
use super::util::collect_beam_module_names;
use beamtalk_core::build_layout::BuildLayout;
use beamtalk_package::lint_pipeline::find_package_root;
use beamtalk_package::manifest;

mod base_classes;
mod execution;
mod failure;
mod fixture_cache;
mod junit;
mod monitor;
mod needed_fixtures;
mod property;
pub(crate) use execution::load_modules_fragment;
use execution::{TestResults, execute_tests, print_failures, unfinished_log};
use failure::Colors;
use fixture_cache::{FixtureSources, spelled_from_cwd};
pub use property::{PropertyFlags, PropertyRun};

/// Per-package class module indexes: package root → (`class_module_index`, `class_superclass_index`).
type PkgClassIndexes = HashMap<Utf8PathBuf, (HashMap<String, String>, HashMap<String, String>)>;

// ──────────────────────────────────────────────────────────────────────────
// Test discovery from AST
// ──────────────────────────────────────────────────────────────────────────

/// Metadata about a `TestCase` subclass discovered in a `.bt` file.
#[derive(Debug)]
pub(crate) struct TestCaseClass {
    /// Class name (e.g., `CounterTest`).
    pub(crate) class_name: String,
    /// Module name for the compiled BEAM module (e.g., `bt@my_pkg@test@counter_test`).
    pub(crate) module_name: String,
    /// Methods whose names start with `test`.
    pub(crate) test_methods: Vec<String>,
    // No has_setup/has_teardown/has_setup_once/has_teardown_once/is_serial
    // fields — test lifecycle and serial detection are handled entirely by
    // beamtalk_test_runner in the Erlang runtime.
}

/// Discover direct `TestCase` subclasses in a `.bt` file by parsing the AST.
///
/// Returns discovered test classes and any `@load` directives. Equivalent to
/// [`discover_test_classes_in_hierarchy`] with no known superclasses, so a
/// class whose superclass is another (abstract) test case is not found.
pub(crate) fn discover_test_classes(
    source_path: &Utf8Path,
) -> Result<(Vec<TestCaseClass>, Vec<String>)> {
    discover_test_classes_in_hierarchy(source_path, &HashMap::new(), &HashSet::new())
}

/// Whether `superclass` is `TestCase` or, following `superclass_index`
/// (class name → superclass name, e.g. the fixture classes), reaches it.
fn inherits_from_test_case(superclass: &str, superclass_index: &HashMap<String, String>) -> bool {
    let mut current = superclass;
    // Bounded by the index size so a cyclic index cannot loop forever.
    for _ in 0..=superclass_index.len() {
        if current == "TestCase" {
            return true;
        }
        match superclass_index.get(current) {
            Some(next) => current = next,
            None => return false,
        }
    }
    false
}

/// Whether `superclass` or one of its ancestors below `TestCase` declares a
/// `test*` method. See [`discover_test_classes_in_hierarchy`] for `testless`.
fn inherits_test_methods(
    superclass: &str,
    superclass_index: &HashMap<String, String>,
    testless: &HashSet<String>,
) -> bool {
    let mut current = superclass;
    for _ in 0..=superclass_index.len() {
        if current == "TestCase" {
            return false;
        }
        if !testless.contains(current) {
            return true;
        }
        match superclass_index.get(current) {
            Some(next) => current = next,
            None => return false,
        }
    }
    false
}

/// What test discovery knows about the classes a test file may inherit from:
/// `superclass_index` completed with every `class_infos` superclass (the
/// package index has no dependency entries), and the classes declaring no
/// `test*` method.
fn discovery_hierarchy(
    mut superclass_index: HashMap<String, String>,
    class_infos: &[beamtalk_core::semantic_analysis::class_hierarchy::ClassInfo],
) -> (HashMap<String, String>, HashSet<String>) {
    let mut testless = HashSet::new();
    let mut with_tests = HashSet::new();
    for info in class_infos {
        if let Some(superclass) = &info.superclass {
            superclass_index
                .entry(info.name.to_string())
                .or_insert_with(|| superclass.to_string());
        }
        if info.methods.iter().any(|m| m.selector.starts_with("test")) {
            with_tests.insert(info.name.to_string());
        } else {
            testless.insert(info.name.to_string());
        }
    }
    testless.retain(|name| !with_tests.contains(name));
    (superclass_index, testless)
}

/// Discover `TestCase` subclasses in a `.bt` file by parsing the AST.
///
/// A class qualifies when its superclass is `TestCase` or reaches it through
/// `superclass_index` (a shared base class in `src/`, a dependency,
/// `fixtures/` or another test file), and it has a `test*` method of its own or
/// an inherited one: the `BUnit` runtime runs the test methods it inherits from
/// every superclass below `TestCase`
/// (`beamtalk_test_case:test_class_selectors/1`) and skips an `abstract` test
/// class. `testless` names the known classes declaring no `test*` method; an
/// ancestor outside it is taken to declare some.
///
/// Returns discovered test classes and any `@load` directives.
pub(crate) fn discover_test_classes_in_hierarchy(
    source_path: &Utf8Path,
    superclass_index: &HashMap<String, String>,
    testless: &HashSet<String>,
) -> Result<(Vec<TestCaseClass>, Vec<String>)> {
    let content = fs::read_to_string(source_path)
        .into_diagnostic()
        .wrap_err_with(|| format!("Failed to read '{source_path}'"))?;

    let tokens = beamtalk_core::source_analysis::lex_with_eof(&content);
    let (mut module, diagnostics) = beamtalk_core::source_analysis::parse(tokens);

    // BT-4304: a file that fails to parse must fail the run with its
    // diagnostics. Parse recovery can drop the class (or its `test*`
    // methods), so ignoring the errors made a broken test file look like one
    // with no tests ("No tests found", exit 0).
    let parse_errors: Vec<_> = diagnostics
        .into_iter()
        .filter(|d| d.severity == beamtalk_core::source_analysis::Severity::Error)
        .collect();
    if !parse_errors.is_empty() {
        crate::diagnostic::print_diagnostics_text(
            &parse_errors,
            source_path.as_str(),
            &content,
            &beamtalk_core::CompilerOptions::default(),
        );
        miette::bail!(
            "Failed to parse test file '{}': {} error(s)",
            source_path,
            parse_errors.len()
        );
    }

    let load_files = load_directives(&content);

    // Also the tests that the file has outside of its class (`ATest >> testX => …`). What is wrong
    // with such a method is told by the compile.
    let _ = beamtalk_core::compilation::fold_same_file_extensions(&mut module);

    // The compiler generates one module per .bt file, from its first
    // TestCase subclass; warn when there are several.
    let candidates = test_case_class_count(&module, superclass_index);
    if candidates > 1 {
        warn!(
            "File '{}' contains {} TestCase subclasses; only the first will be compiled. \
             Split into separate files.",
            source_path, candidates
        );
    }
    let test_classes = test_class_in_module(&module, superclass_index, testless)
        .into_iter()
        .collect();

    Ok((test_classes, load_files))
}

/// The paths of the `// @load` directives in a test file's comments.
fn load_directives(content: &str) -> Vec<String> {
    content
        .lines()
        .filter_map(|line| line.trim().strip_prefix("// @load "))
        .map(|path| path.trim().to_string())
        .filter(|path| !path.is_empty())
        .collect()
}

/// How many classes in `module` inherit from `TestCase`.
fn test_case_class_count(
    module: &beamtalk_core::ast::Module,
    superclass_index: &HashMap<String, String>,
) -> usize {
    module
        .classes
        .iter()
        .filter(|c| inherits_from_test_case(c.superclass_name(), superclass_index))
        .count()
}

/// The test class `module` compiles to, if any — the pure part of
/// [`discover_test_classes_in_hierarchy`] (no I/O, no warnings). The compiler generates one module per
/// `.bt` file from its first `TestCase` subclass, hence at most one.
fn test_class_in_module(
    module: &beamtalk_core::ast::Module,
    superclass_index: &HashMap<String, String>,
    testless: &HashSet<String>,
) -> Option<TestCaseClass> {
    let class = module
        .classes
        .iter()
        .find(|c| inherits_from_test_case(c.superclass_name(), superclass_index))?;
    let class_name = class.name.name.to_string();
    let stem = beamtalk_core::ast::to_module_name(&class_name);
    let module_name = format!("bt@{stem}");

    let test_methods: Vec<String> = class
        .methods
        .iter()
        .map(|method| method.selector.name())
        .filter(|selector| selector.starts_with("test"))
        .map(|selector| selector.to_string())
        .collect();

    // No setUp/tearDown/serial detection here — the BUnit runner
    // (beamtalk_test_runner) handles all lifecycle and serialization in Erlang.

    // A shared base that only holds helpers is not run as an empty case (see
    // `discover_test_classes_in_hierarchy`'s doc comment).
    if test_methods.is_empty()
        && !inherits_test_methods(class.superclass_name(), superclass_index, testless)
    {
        return None;
    }
    Some(TestCaseClass {
        class_name,
        module_name,
        test_methods,
    })
}

// ──────────────────────────────────────────────────────────────────────────
// Fixture compilation
// ──────────────────────────────────────────────────────────────────────────

/// Pre-compile all `.bt` fixture files in a directory into the build directory.
///
/// Returns the set of compiled module names. These modules will be available
/// on the BEAM code path during test execution, making fixture classes
/// available without explicit `// @load` directives — similar to how all
/// classes exist in a Smalltalk image.
///
/// `cache_root` is the project whose `_build/` keeps the compiled fixtures for
/// the next run; `None` compiles all of them ([`fixture_cache`]).
fn compile_fixtures_directory(
    env: &Env,
    fixtures_dir: &Utf8Path,
    cache_root: Option<&Utf8Path>,
    fixtures: &FixtureCompiler<'_>,
    surface: &SurfaceInputs<'_>,
    sources: &mut FixtureSources,
) -> Result<Vec<String>> {
    if !fixtures_dir.is_dir() {
        return Ok(Vec::new());
    }

    let fixture_files = find_test_files(fixtures_dir)?;
    if fixture_files.is_empty() {
        return Ok(Vec::new());
    }

    info!(
        "Compiling {} fixture(s) from '{}'",
        fixture_files.len(),
        fixtures_dir
    );

    let mut units: Vec<SourceUnit> = Vec::new();
    let mut fixtures_by_module: HashMap<String, Utf8PathBuf> = HashMap::new();
    for fixture_path in &fixture_files {
        let module_name = fixture_module_name(fixture_path)?;
        if let Some(existing_path) = fixtures_by_module.get(&module_name)
            && existing_path != fixture_path
        {
            miette::bail!(
                "Fixture module name collision for '{module_name}': '{}' vs '{}'",
                existing_path,
                fixture_path
            );
        }
        fixtures_by_module.insert(module_name.clone(), fixture_path.clone());
        let core_file = fixtures.output_dir.join(format!("{module_name}.core"));
        units.push((fixture_path.clone(), module_name, core_file));
    }

    if fixtures.snapshot_only {
        // The `.beam` only ever serves the code path at test execution, which
        // never happens in snapshot-only mode (BT-3887).
        for (fixture_path, module_name, _) in &units {
            fixtures
                .generate_core_file(fixture_path, module_name)
                .wrap_err_with(|| format!("Failed to compile fixture '{fixture_path}'"))?;
        }
    } else {
        fixture_cache::provide_fixtures(env, cache_root, fixtures, &units, surface, sources)
            .wrap_err_with(|| format!("Failed to compile the fixtures in '{fixtures_dir}'"))?;
    }

    Ok(units.into_iter().map(|(_, module, _)| module).collect())
}

/// Build class → module name and class → superclass indexes from fixture files.
///
/// Parses each fixture file to extract class names, superclass relationships,
/// and protocol definitions. Returns:
///
/// 1. A module index mapping each class name to its module name (e.g. `"Env"`
///    → `"bt@scheme_env"` for `fixtures/scheme/scheme_env.bt`).
/// 2. A superclass index mapping each class name to its superclass (e.g.
///    `"ValueSubCircle"` → `"ValueBaseShape"`).
/// 3. A `Vec<ClassInfo>` of full class metadata for validator/type-checker
///    resolution.
/// 4. A `Vec<ProtocolInfo>` of fixture-defined protocols so the
///    unresolved-class validator recognises their names when analysing test
///    modules that reference them.
/// 5. A `Vec<AliasInfo>` of fixture-defined type aliases (ADR 0108, BT-3563)
///    so a `type Name = ...` declared in one fixture file (e.g.
///    `type LocalJsonValue = Nil | Boolean | ...`) resolves through
///    `AliasRegistry` when referenced as a declared field type from a
///    *different* fixture or test file, instead of looking like an opaque,
///    non-nilable class name to `requires_definite_assignment_for_declared_type_recording`.
///    Mirrors `ClassInfo`/`ProtocolInfo` immediately above.
///
/// 6. The full ASTs (and source files) of fixture-defined carried
///    protocols (ADR 0127 §10a; BT-3625) — a `uses:` in one fixture (or test
///    file) flattens a trait declared in another fixture file, exactly as
///    `beamtalk build`'s Pass 1 carries `pre_loaded_protocol_defs`.
///
/// 7. The parsed files themselves, so that compiling one uses the very text
///    these indexes were built from.
///
/// All outputs are merged into the pipeline before fixture compilation so
/// that cross-file references and class hierarchy resolution work correctly —
/// in particular, Value sub-subclasses are recognized as value types rather
/// than defaulting to actor codegen.
#[allow(clippy::type_complexity)]
fn build_fixture_class_indexes(
    fixture_files: &[Utf8PathBuf],
) -> Result<(
    HashMap<String, String>,
    HashMap<String, String>,
    Vec<beamtalk_core::semantic_analysis::class_hierarchy::ClassInfo>,
    Vec<beamtalk_core::semantic_analysis::protocol_registry::ProtocolInfo>,
    Vec<beamtalk_core::semantic_analysis::alias_registry::AliasInfo>,
    FixtureProtocolDefs,
    FixtureSources,
)> {
    let mut module_index = HashMap::new();
    let mut superclass_index = HashMap::new();
    let mut class_infos = Vec::new();
    let mut protocol_infos = Vec::new();
    let mut alias_infos = Vec::new();
    let mut protocol_defs = FixtureProtocolDefs::default();
    let mut parsed_files = Vec::new();

    for file in fixture_files {
        let module_name = fixture_module_name(file)?;
        let Ok(source) = fs::read_to_string(file) else {
            continue;
        };
        let tokens = beamtalk_core::source_analysis::lex_with_eof(&source);
        let (mut module, mut diagnostics) = beamtalk_core::source_analysis::parse(tokens);
        // One compilation unit per class (BT-4721): the fixture's own
        // extensions are part of its class.
        diagnostics.extend(beamtalk_core::compilation::fold_same_file_extensions(
            &mut module,
        ));
        diagnostics.extend(beamtalk_core::compilation::reject_cross_file_extensions(
            &module,
        ));

        // Extract ProtocolInfo so fixture-defined protocol names are
        // recognised by the unresolved-class validator when compiling test files.
        protocol_infos.extend(
            beamtalk_core::semantic_analysis::protocol_registry::ProtocolRegistry::extract_protocol_infos(
                &module,
            ),
        );

        // Extract AliasInfo (BT-3563) so a type alias declared in this
        // fixture file resolves when referenced from another fixture/test
        // file — mirrors the ClassInfo/ProtocolInfo extraction above.
        alias_infos.extend(
            beamtalk_core::semantic_analysis::alias_registry::AliasRegistry::extract_alias_infos(
                &module,
            ),
        );

        for protocol in &module.protocols {
            protocol_defs.sources.insert(
                protocol.name.name.clone(),
                beamtalk_core::semantic_analysis::ProtocolSource {
                    path: Some(file.as_str().into()),
                    text: source.as_str().into(),
                    package: None,
                },
            );
            protocol_defs.defs.push(protocol.clone());
        }

        for class in &module.classes {
            let class_name = class.name.name.to_string();
            module_index.insert(class_name.clone(), module_name.clone());
            let superclass_name = class.superclass_name();
            if superclass_name != "none" {
                superclass_index.insert(class_name, superclass_name.to_string());
            }
        }
        let ast = CachedAst {
            source,
            module,
            diagnostics,
        };
        parsed_files.push((file, ast));
    }

    // Extract full ClassInfo for validator/type checker resolution. Done
    // after every fixture has been scanned so a `uses:` whose trait is
    // declared in a *different* fixture is flattened into its class's info,
    // exactly as codegen flattens it (BT-3668) — otherwise a typed call to a
    // provided method on that class reports "does not understand".
    let external_protocols =
        beamtalk_core::semantic_analysis::trait_expansion::first_wins_protocol_map(
            protocol_defs.defs.iter().cloned(),
        );
    let mut sources = FixtureSources::default();
    for (file, ast) in parsed_files {
        class_infos.extend(
            beamtalk_core::semantic_analysis::trait_expansion::extract_flattened_class_infos(
                &ast.module,
                &external_protocols,
                // Fixtures and test files have no package identity.
                None,
            ),
        );
        sources.add(file, ast);
    }

    Ok((
        module_index,
        superclass_index,
        class_infos,
        protocol_infos,
        alias_infos,
        protocol_defs,
        sources,
    ))
}

/// Provision-bearing protocol ASTs and their source files from a fixtures
/// directory (see [`build_fixture_class_indexes`]).
#[derive(Default)]
struct FixtureProtocolDefs {
    defs: Vec<beamtalk_core::ast::ProtocolDefinition>,
    sources: beamtalk_core::semantic_analysis::ProtocolSourceMap,
}

// ──────────────────────────────────────────────────────────────────────────
// Test file compilation
// ──────────────────────────────────────────────────────────────────────────

/// Build the effective class index for a test file: base classes + fixtures.
///
/// For single-package runs, uses the merged index. For multi-package runs,
/// uses the per-package index for the test file's package. Fixture classes
/// are merged last to override base classes if needed.
fn class_index_for_file(
    test_file: &Utf8Path,
    pkg_class_indexes: &PkgClassIndexes,
    fixture_class_index: &HashMap<String, String>,
    merged_class_index: &HashMap<String, String>,
    merged_super_index: &HashMap<String, String>,
) -> (HashMap<String, String>, HashMap<String, String>) {
    let (base_class, base_super) = canonical_package_root(test_file)
        .and_then(|r| pkg_class_indexes.get(&r))
        .map_or_else(
            || (merged_class_index.clone(), merged_super_index.clone()),
            |(c, s)| (c.clone(), s.clone()),
        );

    // Merge base classes with fixture classes to build the effective class index
    // for this test file. Fixture classes are merged last so they can override
    // any base class (though in practice fixtures should be in a different namespace).
    let mut file_class_index = base_class;
    file_class_index.extend(fixture_class_index.clone());

    let mut file_super_index = base_super;
    file_super_index.extend(fixture_class_index.keys().filter_map(|class_name| {
        merged_super_index
            .get(class_name)
            .map(|s| (class_name.clone(), s.clone()))
    }));

    (file_class_index, file_super_index)
}

// ──────────────────────────────────────────────────────────────────────────
// File discovery
// ──────────────────────────────────────────────────────────────────────────

/// Find all `.bt` files in a directory, except in a folder below it that holds
/// another project (BT-7268, [`FileWalker::skip_nested_packages`]).
fn find_test_files(dir: &Utf8Path) -> Result<Vec<Utf8PathBuf>> {
    FileWalker::test_files()
        .skip_nested_packages(true)
        .walk(dir)
}

/// Canonicalize `path` to an absolute form; fall back to the original if canonicalization fails.
///
/// Used to normalize package root paths before deduplication so that `"."` (relative CWD)
/// and the same directory expressed as an absolute path compare equal.
fn canonical_path(p: &Utf8Path) -> Utf8PathBuf {
    beamtalk_core::paths::canonicalize(p)
        .ok()
        .and_then(|abs| Utf8PathBuf::from_path_buf(abs).ok())
        .unwrap_or_else(|| p.to_owned())
}

/// Walk from `path` to its package root (via `find_package_root`) and return the
/// canonical (absolute, symlink-resolved) form of that root.
///
/// All map keys in `pkg_class_indexes` and `pkg_root_to_name` are canonicalized at
/// build time, so every lookup into those maps must go through this function to
/// guarantee path-shape consistency (relative vs absolute, symlinked paths).
pub(crate) fn canonical_package_root(path: &Utf8Path) -> Option<Utf8PathBuf> {
    find_package_root(path).map(|r| canonical_path(&r))
}

// ──────────────────────────────────────────────────────────────────────────
// Doc test discovery and compilation
// ──────────────────────────────────────────────────────────────────────────

/// Discover and compile doc tests from a source file.
///
/// Parses the file's AST to find `///` doc comments with `// =>` assertions
/// inside ` ```beamtalk ` code blocks, compiles each expression to Core Erlang,
/// and generates an `EUnit` wrapper module per class.
fn discover_and_compile_doc_tests(
    source_path: &Utf8Path,
    fixtures: &FixtureCompiler<'_>,
) -> Result<usize> {
    let build_dir = fixtures.output_dir;
    let snapshot_only = fixtures.snapshot_only;
    let content = fs::read_to_string(source_path)
        .into_diagnostic()
        .wrap_err_with(|| format!("Failed to read '{source_path}'"))?;

    let tokens = beamtalk_core::source_analysis::lex_with_eof(&content);
    let (module, _diagnostics) = beamtalk_core::source_analysis::parse(tokens);

    let doc_tests = super::doc_tests::extract_doc_tests(&module, &content);
    if doc_tests.is_empty() {
        return Ok(0);
    }

    // Compile the containing source file so its classes are available to doc tests
    fixtures
        .compile_fixture(source_path)
        .wrap_err_with(|| format!("Failed to compile source file for doc tests '{source_path}'"))?;

    let mut compiled_classes = 0;

    for class_doc in doc_tests {
        let all_cases: Vec<&super::doc_tests::DocTestCase> =
            class_doc.groups.iter().flat_map(|g| &g.cases).collect();

        if all_cases.is_empty() {
            continue;
        }

        let class_slug = beamtalk_core::ast::to_module_name(&class_doc.class_name);
        let eunit_module = format!("{class_slug}_doc_tests");

        // Compile each expression to a Core Erlang eval module
        let mut eval_module_names = Vec::new();
        let mut core_files = Vec::new();

        for (i, case) in all_cases.iter().enumerate() {
            let eval_mod = format!("doctest_{class_slug}_{i}");
            match super::test_stdlib::compile_expression_to_core(&case.expression, &eval_mod) {
                Ok(core_erlang) => {
                    let core_file = build_dir.join(format!("{eval_mod}.core"));
                    fs::write(&core_file, core_erlang)
                        .into_diagnostic()
                        .wrap_err_with(|| {
                            format!(
                                "Failed to write Core Erlang for doc test {}:{} ({})",
                                source_path, case.source_line, case.expression
                            )
                        })?;
                    core_files.push(core_file);
                    eval_module_names.push(eval_mod);
                }
                Err(err) => {
                    miette::bail!(
                        "Failed to compile doc test at {}:{}: {}\n  Expression: {}",
                        source_path,
                        case.source_line,
                        err,
                        case.expression
                    );
                }
            }
        }

        // Batch compile Core Erlang files to BEAM — not in snapshot-only
        // mode (BT-3887), which stops at the `.core` files written above.
        if !core_files.is_empty() && !snapshot_only {
            BeamCompiler::new(build_dir.to_owned())
                .compile_batch(&core_files)
                .wrap_err_with(|| {
                    format!(
                        "Failed to compile doc test BEAM for '{}' class '{}'",
                        source_path, class_doc.class_name
                    )
                })?;
        }

        // Generate EUnit wrapper
        let erl_source = generate_doc_test_eunit_wrapper(
            &eunit_module,
            source_path.as_str(),
            &class_doc.class_name,
            &all_cases,
            &eval_module_names,
        );

        let erl_file = build_dir.join(format!("{eunit_module}.erl"));
        fs::write(&erl_file, &erl_source)
            .into_diagnostic()
            .wrap_err("Failed to write doc test EUnit wrapper")?;

        compiled_classes += 1;
    }

    Ok(compiled_classes)
}

/// Generate an `EUnit` wrapper module for doc test assertions.
///
/// Delegates to `beamtalk_stdlib_test:run_and_assert/2` for consistent
/// result formatting and per-assertion error reporting.
fn generate_doc_test_eunit_wrapper(
    module_name: &str,
    source_file: &str,
    class_name: &str,
    cases: &[&super::doc_tests::DocTestCase],
    eval_module_names: &[String],
) -> String {
    use super::test_stdlib::{AssertionCase, generate_eunit_wrapper_for};

    let assertion_cases: Vec<AssertionCase<'_>> = cases
        .iter()
        .map(|c| AssertionCase {
            expression: &c.expression,
            expected: &c.expected,
            line: c.source_line,
        })
        .collect();
    generate_eunit_wrapper_for(
        module_name,
        &format!("'{module_name}_test_'"),
        &format!("%% Doc tests from {source_file} ({class_name})"),
        source_file,
        &assertion_cases,
        eval_module_names,
    )
}

// ──────────────────────────────────────────────────────────────────────────
// Main entry point
// ──────────────────────────────────────────────────────────────────────────

/// Compiled test file metadata, ready for execution.
struct CompiledTest {
    /// Source file path.
    source_file: Utf8PathBuf,
    /// Owning package name, if the file is inside one.
    package: Option<String>,
    /// `TestCase` class info.
    test_class: TestCaseClass,
}

/// How much `beamtalk test` shows of a run.
#[derive(Debug, Clone, Copy, Default, clap::Args)]
pub struct ShownFlags {
    /// Suppress per-class output for passing tests
    #[arg(long, short)]
    quiet: bool,

    /// Show the whole log on stderr as it is written. Without this, what a
    /// test logs is kept, and shown with its failure only if it fails
    #[arg(long)]
    show_logs: bool,

    /// Show every stack frame for each failure, hidden ones included, with
    /// the raw `module:function/arity` beside each display name
    #[arg(long)]
    raw_mfa: bool,
}

/// Shared state threaded through the test pipeline phases.
///
/// Each phase reads from and writes to this struct, avoiding the need to pass
/// many individual variables between the extracted phase functions.
#[allow(clippy::struct_excessive_bools)] // Independent orthogonal flags, not a state machine.
struct TestPipeline {
    /// Original test path from CLI.
    test_path: Utf8PathBuf,
    /// Resolved list of `.bt` test files to process.
    test_files: Vec<Utf8PathBuf>,
    /// Temporary build directory for compiled artifacts.
    build_dir: Utf8PathBuf,
    /// `BEAMTALK_CORE_SNAPSHOT_DIR` is set: `build_dir` outlives the run and
    /// must hold the `.core` of every fixture, so none comes from the cache.
    keeps_cores: bool,
    /// BT-3887: stop once every `.core` is written, before any batch
    /// `.beam` compile or test execution (`BEAMTALK_CORE_SNAPSHOT_ONLY=1`;
    /// see `util::CoreOutputDir::snapshot_only`).
    snapshot_only: bool,
    /// Whether to treat warnings as errors.
    warnings_as_errors: bool,
    /// Whether `--optimize` asked for code without development checks.
    optimize_beam: bool,
    /// Whether to suppress warning diagnostics (`--no-warnings`).
    suppress_warnings: bool,
    /// Discovered packages: `(canonical_root, manifest)`.
    discovered_packages: Vec<(Utf8PathBuf, manifest::PackageManifest)>,
    /// Per-package compile inputs, in `discovered_packages` order. Holds each
    /// package's dependencies, resolved once at the start of the run.
    package_inputs: Vec<PackageCompileInputs>,
    /// Package root to package name mapping.
    pkg_root_to_name: HashMap<Utf8PathBuf, String>,
    /// Per-package class module indexes.
    pkg_class_indexes: PkgClassIndexes,
    /// Merged class-name to module-name index across all packages.
    class_module_index: HashMap<String, String>,
    /// Merged class-name to superclass-name index across all packages.
    class_superclass_index: HashMap<String, String>,
    /// ADR 0075 FFI type registry, merged across every discovered package's
    /// auto-extracted + stub-overridden native types (mirroring `beamtalk
    /// build`), or `extract_stdlib_type_specs()` when no package was
    /// discovered and the test files live under `stdlib/` (mirroring
    /// `beamtalk lint`'s stdlib fallback, BT-3606). Threaded into every
    /// `generate_core_file`/`compile_fixture` call so `(Erlang mod) fn:`
    /// calls type-check the same way under `beamtalk test` as they do under
    /// `build`/`lint`, instead of always inferring `Dynamic`.
    native_type_registry: Option<std::sync::Arc<NativeTypeRegistry>>,
    /// Project-known Erlang modules for the `unresolved_ffi` check (BT-4022),
    /// merged across every discovered package exactly like
    /// `native_type_registry` above. Threaded into every
    /// `generate_core_file`/`compile_fixture` call so an FFI call to a
    /// hex-dep or own-`native/` module does not warn under `beamtalk test`
    /// when it does not warn under `build`/`lint`.
    known_erlang_modules: beamtalk_core::ffi_type_specs::KnownErlangModules,
    /// Cross-file class metadata for type checker hierarchy resolution.
    all_class_infos: Vec<beamtalk_core::semantic_analysis::class_hierarchy::ClassInfo>,
    /// Same-package `src/` (and dependency-exported) type-alias declarations
    /// (ADR 0108 `type Name = ...`), pre-loaded into every fixture/test-file
    /// compilation so a test or fixture can reference a stdlib-declared
    /// alias (e.g. `stdlib/src/json.bt`'s `JsonValue`) the same way it can
    /// already reference a stdlib class — mirrors `all_class_infos` above
    /// and `beamtalk build`'s own `pre_loaded_aliases` wiring
    /// (`beam_compiler.rs`).
    all_alias_infos: Vec<beamtalk_core::semantic_analysis::alias_registry::AliasInfo>,
    /// Protocols the unresolved-class validator and type checker recognise
    /// in fixtures and test files: each package's `src/` and dependency
    /// protocols (as `beamtalk build` pre-loads them; BT-4446), plus those
    /// declared in `fixtures/*.bt`.
    protocol_infos: Vec<beamtalk_core::semantic_analysis::protocol_registry::ProtocolInfo>,
    /// Full ASTs + source files of fixture-defined carried
    /// protocols, so a fixture/test `uses:` flattens a trait declared in a
    /// different fixture file (ADR 0127 §10a; BT-3625).
    fixture_protocol_defs: FixtureProtocolDefs,
    /// The package every fixture and test file compiles against, built once by
    /// `compile_fixtures` once the fixtures' own classes, protocols and aliases
    /// are folded in. Empty until then.
    package: std::sync::Arc<beamtalk_core::semantic_analysis::PackageContext>,
    /// Test files declaring a base class of a test class under test
    /// (`base_classes::find_base_classes`).
    base_class_files: Vec<Utf8PathBuf>,
    /// Fixture class-name to module-name index.
    fixture_class_index: HashMap<String, String>,
    /// Module names of pre-compiled fixtures (from `fixtures/` directory).
    precompiled_modules: HashSet<String>,
    /// All fixture module names (pre-compiled + `@load`-compiled).
    all_fixture_modules: Vec<String>,
    /// The `precompiled_modules` a run of one file loads; `None` loads all
    /// ([`needed_fixtures`]).
    needed_fixtures: Option<HashSet<String>>,
    /// Compiled `BUnit` test metadata.
    compiled_tests: Vec<CompiledTest>,
    /// Number of classes whose doc tests were compiled (the `EUnit` wrappers
    /// are generated but not yet run; this only keeps "No tests found" honest).
    compiled_doc_test_classes: usize,
    /// Package BEAM module names (from built packages).
    package_modules: Vec<String>,
    /// Package ebin directories (for code path).
    package_ebin_dirs: Vec<Utf8PathBuf>,
    /// Max concurrent test classes (0 = auto, 1 = sequential).
    jobs: usize,
    /// How much of the run is shown.
    shown: ShownFlags,
    /// BT-6061: `beamtalk test --profile`: the `BUnit` run is profiled
    /// (`beamtalk_test_runner:profile_run/1`) and the report is printed, or
    /// carried in the JSON document.
    profile: bool,
    /// BT-6080: `beamtalk test --junit PATH`: the `BUnit` run is also written
    /// there as `JUnit` XML, for the CI slowest-test summary.
    junit: Option<Utf8PathBuf>,
    /// ADR 0163 decision 3: `--property-seed`, `--property-cases`,
    /// `--property-replay` and `--property-timeout-cap`, resolved with their
    /// variables.
    property: PropertyRun,
    /// `beamtalk test --format json`: stdout carries one JSON document, so the
    /// human report moves to stderr.
    format: super::OutputFormat,
    /// The colours of the human report.
    colors: Colors,
    /// ADR 0072: Hex dependency names that need OTP app startup before tests.
    hex_dep_names: Vec<String>,
    /// Native `EUnit` test module names (modules ending in `_test` or `_tests`).
    native_test_modules: Vec<String>,
}

impl TestPipeline {
    /// Erlang fragment recording the program's root package for the test node
    /// (BT-3651): exactly one package under test is the root; several make
    /// `Program package` raise `ambiguous_program_package`.
    fn root_package_fragment(&self) -> String {
        match self.discovered_packages.as_slice() {
            [] => String::new(),
            [(_, pkg)] => beamtalk_cli::repl_startup::root_package_fragment(Some(&pkg.name)),
            _ => beamtalk_cli::repl_startup::AMBIGUOUS_ROOT_PACKAGE_FRAGMENT.to_string(),
        }
    }

    /// Resolve the owning package name for a file or directory.
    ///
    /// Walks up to the nearest `beamtalk.toml` and maps its canonical root
    /// through `pkg_root_to_name` — the same manifest-derived name `beamtalk
    /// build` uses for `CompilerOptions::current_package`. Returns `None` for
    /// paths outside any discovered package (no package boundary to enforce).
    ///
    /// The path is canonicalized *before* the walk-up: a relative path like
    /// `test/Foo.bt` would otherwise hit `find_package_root`'s empty-parent
    /// guard before ever reaching the package root on disk.
    fn current_package_for(&self, path: &Utf8Path) -> Option<String> {
        let package = canonical_package_root(&canonical_path(path))
            .and_then(|root| self.pkg_root_to_name.get(&root).cloned());
        if package.is_none() {
            debug!(
                path = %path,
                "No package resolved for file; E0401/E0402 visibility checks \
                 are disabled for it"
            );
        }
        package
    }

    /// The shared fixture compiler (`fixture::FixtureCompiler`) for this run,
    /// analysing files against `hierarchy` as part of `current_package`.
    fn fixture_compiler<'a>(
        &'a self,
        hierarchy: &'a ClassHierarchyContext,
        current_package: Option<&'a str>,
    ) -> FixtureCompiler<'a> {
        FixtureCompiler {
            output_dir: &self.build_dir,
            warnings_as_errors: self.warnings_as_errors,
            snapshot_only: self.snapshot_only,
            native_type_registry: self.native_type_registry.as_ref(),
            scope: FixtureScope::Package {
                hierarchy,
                current_package,
                known_erlang_modules: &self.known_erlang_modules,
                suppress_warnings: self.suppress_warnings,
                optimize_beam: self.optimize_beam,
            },
        }
    }
}

/// Run `BUnit` tests.
///
/// Discovers `TestCase` subclasses in `.bt` files, compiles them, generates
/// `EUnit` wrappers, and runs all tests in a single BEAM process.
///
/// `jobs` controls test class concurrency: `0` = auto (scheduler count),
/// `1` = sequential, `N` = up to N concurrent classes.
#[instrument(skip_all)]
#[expect(
    clippy::too_many_arguments,
    reason = "the resolved Env travels as an explicit argument (BT-6056)"
)]
pub fn run_tests(
    env: &Env,
    path: &str,
    warnings: super::WarningFlags,
    optimize: super::OptimizeFlag,
    jobs: usize,
    shown: ShownFlags,
    profile: bool,
    junit: Option<Utf8PathBuf>,
    format: super::OutputFormat,
    property: &PropertyFlags,
) -> Result<()> {
    info!("Starting BUnit test run");
    let start_time = Instant::now();

    // ADR 0163 decision 3: resolve the property options once, and say first
    // which seed `random` drew, so a failure in the run can be reproduced.
    let property = property.resolve(env)?;
    if property.seed_drawn {
        super::human_line(format, property.seed_line());
    }

    let test_path = Utf8PathBuf::from(path);

    // Determine if path is a single file or directory.
    // Allow empty test_files — native-only packages have no .bt test files
    // but still have native/test/*.erl to discover later.
    let test_files = if test_path.is_file() {
        vec![test_path.clone()]
    } else if test_path.is_dir() {
        find_test_files(&test_path)?
    } else {
        miette::bail!("Test path '{}' not found", test_path);
    };

    // BT-3509: `.core` files here are a throwaway intermediate to `.beam`
    // unless the corpus `.core` diff harness asks to keep them — see
    // `util::core_output_dir`'s doc.
    let (build_dir, core_output_dir_guard) = util::core_output_dir(env)?;

    let mut pipeline = initialize_pipeline(
        env,
        test_path,
        test_files,
        build_dir,
        &core_output_dir_guard,
        &package_build_options(warnings, optimize),
        jobs,
    )?;
    pipeline.optimize_beam = optimize.optimize;
    pipeline.shown = shown;
    pipeline.profile = profile;
    pipeline.junit = junit;
    pipeline.property = property;
    pipeline.format = format;
    pipeline.colors = Colors::of_streams(env, format);

    // BT-4809: build the packages (rebar3 hex deps, `native/*.erl`) *before*
    // compiling fixtures and test sources, as `beamtalk build` orders native
    // compilation before Pass 2. On a fresh checkout the dep ebin dirs only
    // exist once the build has run, and the `unresolved_ffi` check and the
    // FFI type registry both read them while the test sources compile.
    // Snapshot-only runs never build packages, so they keep the on-disk view.
    let has_native_test_dir = pipeline.discovered_packages.iter().any(|(pkg_root, _)| {
        let native_test_dir = pkg_root.join("native").join("test");
        native_test_dir.is_dir()
    });
    // Cheap pre-scan: skip the build entirely when there is nothing to test.
    if !pipeline.snapshot_only && (!pipeline.test_files.is_empty() || has_native_test_dir) {
        build_packages(env, &mut pipeline)?;
        // Without a package nothing was built, so nothing moved.
        if !pipeline.discovered_packages.is_empty() {
            refresh_native_analysis_inputs(&mut pipeline)?;
        }
    }

    compile_fixtures(env, &mut pipeline)?;
    discover_and_compile_tests(&mut pipeline)?;

    // BT-3887: every `.core` (fixtures, test classes, doc tests) is on disk
    // now; the corpus `.core` diff harness's snapshot-only mode stops here
    // rather than building packages and running the suite.
    if pipeline.snapshot_only {
        super::human_line(
            format,
            format!(
                "Snapshotted {} test file(s) to .core only (BEAMTALK_CORE_SNAPSHOT_ONLY=1); \
                 skipped package build and test execution",
                pipeline.test_files.len()
            ),
        );
        return Ok(());
    }

    if pipeline.compiled_tests.is_empty()
        && pipeline.compiled_doc_test_classes == 0
        && pipeline.native_test_modules.is_empty()
    {
        super::human_line(format, "No tests found");
        if format == super::OutputFormat::Json {
            outln!(
                "{}",
                test_report_json(&pipeline, None, start_time.elapsed().as_secs_f64())
            );
        }
        return Ok(());
    }

    let mut results = execute_tests(env, &pipeline)?;
    report_results(&pipeline, &mut results, start_time)
}

/// Discover unique package roots and load their manifests.
///
/// Walks up from each test file's directory, seeds from CWD and `test_path`,
/// and deduplicates by canonical path so relative and absolute references to
/// the same directory compare equal.
fn discover_packages_with_manifests(
    env: &Env,
    test_path: &Utf8Path,
    test_files: &[Utf8PathBuf],
) -> Result<Vec<(Utf8PathBuf, manifest::PackageManifest)>> {
    let mut roots: Vec<Utf8PathBuf> = Vec::new();
    let mut seen: HashSet<Utf8PathBuf> = HashSet::new();

    // Check CWD first
    let cwd = canonical_path(Utf8Path::new("."));
    if seen.insert(cwd.clone()) {
        roots.push(cwd);
    }

    // Also seed from the test_path itself when it's a directory.
    // This ensures `beamtalk test path/to/pkg` from a parent directory
    // discovers the package even when it has no .bt test files
    // (native-only packages).
    if test_path.is_dir() {
        let tp = canonical_path(test_path);
        if seen.insert(tp.clone()) {
            roots.push(tp);
        }
    }

    // Walk up from each test file to find its package root
    for test_file in test_files {
        if let Some(root) = canonical_package_root(test_file)
            && seen.insert(root.clone())
        {
            roots.push(root);
        }
    }

    // Load manifests, skip roots without a beamtalk.toml
    let mut pkgs = Vec::new();
    for root in roots {
        if let Some(pkg) = manifest::find_manifest(&root)
            .map_err(|e| super::deps::toolchain::explain_manifest_error(env, &root, e))?
        {
            pkgs.push((root, pkg));
        }
    }
    Ok(pkgs)
}

/// The FFI type registry for a run with no discovered package whose test files
/// live under a `stdlib/` tree (which has no `beamtalk.toml` to discover):
/// `beamtalk lint`'s stdlib fallback (`extract_stdlib_type_specs`, BT-3606).
/// `None` for a bare directory of `.bt` files with no `beamtalk.toml` and no
/// `stdlib/` ancestry.
pub(super) fn stdlib_target_native_registry(
    test_files: &[Utf8PathBuf],
) -> Result<Option<std::sync::Arc<NativeTypeRegistry>>> {
    if !test_files
        .iter()
        .any(|f| beamtalk_project::package::is_under_stdlib_dir(f.as_std_path()))
    {
        return Ok(None);
    }
    let specs = beamtalk_package::native_type_specs::extract_stdlib_type_specs();
    super::build::warn_missing_types(&specs)?;
    Ok(specs.registry.map(std::sync::Arc::new))
}

/// Recompute the analysis inputs that read compiled native/hex-dep output
/// (known Erlang modules, FFI type registry) after `build_packages` has
/// produced it (BT-4809), reusing the dependencies resolved at the start.
fn refresh_native_analysis_inputs(pipeline: &mut TestPipeline) -> Result<()> {
    for package in &mut pipeline.package_inputs {
        package.refresh_native(NativeScope::Test)?;
    }
    pipeline.known_erlang_modules =
        MergedPackageInputs::known_erlang_modules(&pipeline.package_inputs);
    pipeline.native_type_registry = if pipeline.discovered_packages.is_empty() {
        stdlib_target_native_registry(&pipeline.test_files)?
    } else {
        MergedPackageInputs::native_type_registry(&pipeline.package_inputs)
    };
    Ok(())
}

/// The compiler options a package of this run is built — and its dependencies
/// resolved — with: what `beamtalk build` gets for the same flags.
fn package_build_options(
    warnings: super::WarningFlags,
    optimize: super::OptimizeFlag,
) -> beamtalk_core::CompilerOptions {
    beamtalk_core::CompilerOptions {
        stdlib_mode: false,
        allow_primitives: false,
        warnings_as_errors: warnings.warnings_as_errors,
        suppress_warnings: warnings.no_warnings,
        optimize_beam: optimize.optimize,
        ..Default::default()
    }
}

/// Initialize the test pipeline: discover packages and build class indexes.
fn initialize_pipeline(
    env: &Env,
    test_path: Utf8PathBuf,
    test_files: Vec<Utf8PathBuf>,
    build_dir: Utf8PathBuf,
    core_output: &util::CoreOutputDir,
    build_options: &beamtalk_core::CompilerOptions,
    jobs: usize,
) -> Result<TestPipeline> {
    let discovered_packages = discover_packages_with_manifests(env, &test_path, &test_files)?;

    // Map from package root -> package name for test module naming.
    // `test_file_module_name` puts the owning package in every test module name
    // (`bt@{package}@test@{path}`, BT-4868), so two packages that both define a
    // `SmokeTest` class never collide in the shared temp build dir.
    let pkg_root_to_name: HashMap<Utf8PathBuf, String> = discovered_packages
        .iter()
        .map(|(root, pkg)| (root.clone(), pkg.name.clone()))
        .collect();

    // One input set per package, its dependencies resolved once with the run's
    // own options (`build` then finds them fresh). `src/` and dependency
    // classes, aliases and protocols mirror what `beamtalk build` pre-loads, so
    // a test file resolves a package protocol — and `P class` (ADR 0144) — as
    // `build` does (BT-4446).
    let package_inputs: Vec<PackageCompileInputs> = discovered_packages
        .iter()
        .map(|(pkg_root, pkg)| {
            PackageCompileInputs::for_package(env, pkg_root, pkg, build_options, NativeScope::Test)
        })
        .collect::<Result<_>>()?;
    let MergedPackageInputs {
        per_package_index: pkg_class_indexes,
        class_module_index,
        class_superclass_index,
        class_infos: all_class_infos,
        alias_infos: mut all_alias_infos,
        protocol_infos: package_protocol_infos,
    } = MergedPackageInputs::merge(&package_inputs);

    // See `collect_sibling_src_alias_infos`'s doc: only engages when
    // manifest-based discovery found nothing at all, so a real manifest'd
    // project's own `src/` (already covered by the package inputs above) is
    // never double-scanned.
    if discovered_packages.is_empty() {
        let extra_aliases = super::build::collect_sibling_src_alias_infos(&test_path);
        all_alias_infos =
            super::build::collect_all_alias_infos(&[&all_alias_infos, &extra_aliases]);
    }

    // ADR 0075 FFI type registry (BT-4022 known Erlang modules): the pre-build
    // view (whatever a previous build left on disk plus the `native/`
    // sources); `run_tests` recomputes both via `refresh_native_analysis_inputs`
    // once `build_packages` has compiled the native/hex deps (BT-4809).
    let native_type_registry = if discovered_packages.is_empty() {
        stdlib_target_native_registry(&test_files)?
    } else {
        MergedPackageInputs::native_type_registry(&package_inputs)
    };
    let known_erlang_modules = MergedPackageInputs::known_erlang_modules(&package_inputs);

    Ok(TestPipeline {
        test_path,
        test_files,
        build_dir,
        keeps_cores: matches!(core_output, util::CoreOutputDir::Persistent { .. }),
        snapshot_only: core_output.snapshot_only(),
        native_type_registry,
        known_erlang_modules,
        warnings_as_errors: build_options.warnings_as_errors,
        optimize_beam: build_options.optimize_beam,
        suppress_warnings: build_options.suppress_warnings,
        discovered_packages,
        package_inputs,
        pkg_root_to_name,
        pkg_class_indexes,
        class_module_index,
        class_superclass_index,
        all_class_infos,
        all_alias_infos,
        protocol_infos: package_protocol_infos,
        fixture_protocol_defs: FixtureProtocolDefs::default(),
        package: std::sync::Arc::default(),
        fixture_class_index: HashMap::new(),
        base_class_files: Vec::new(),
        precompiled_modules: HashSet::new(),
        all_fixture_modules: Vec::new(),
        needed_fixtures: None,
        compiled_tests: Vec::new(),
        compiled_doc_test_classes: 0,
        package_modules: Vec::new(),
        package_ebin_dirs: Vec::new(),
        jobs,
        shown: ShownFlags::default(),
        profile: false,
        junit: None,
        property: PropertyRun::default(),
        format: super::OutputFormat::Text,
        colors: Colors::PLAIN,
        hex_dep_names: Vec::new(),
        native_test_modules: Vec::new(),
    })
}

/// Resolve the fixtures directory for a test run (BT-4723).
///
/// A directory run containing `fixtures/` (e.g. `test/`) or a file run next to
/// one uses it directly. Otherwise a scoped run (`test/http1/foo_test.bt`,
/// `test/http1`) falls back to the owning package's `test/fixtures`, so a
/// single-file run sees the same fixtures as a full run.
fn resolve_fixtures_dir(test_path: &Utf8Path) -> Utf8PathBuf {
    let local = if test_path.is_dir() {
        test_path.join("fixtures")
    } else {
        test_path
            .parent()
            .map(|p| p.join("fixtures"))
            .unwrap_or_default()
    };
    if local.is_dir() {
        return local;
    }
    // Only a target under the package's `test/` (and not already inside
    // `test/fixtures`) is a scoped run that should see the package fixtures.
    if let Some(root) = canonical_package_root(test_path) {
        let target = canonical_path(test_path);
        let pkg_fixtures = root.join("test").join("fixtures");
        if target.starts_with(root.join("test"))
            && !target.starts_with(&pkg_fixtures)
            && pkg_fixtures.is_dir()
        {
            return pkg_fixtures;
        }
    }
    local
}

/// Phase 0: Pre-compile all fixtures in the `fixtures/` subdirectory.
///
/// Makes all fixture classes available during test execution -- like
/// a Smalltalk image where all classes exist in the running environment.
///
/// The compiled fixtures are kept in the `_build/` of the package, or, outside
/// one (`stdlib/test`), of the directory that holds `fixtures/` (BT-6869).
fn compile_fixtures(env: &Env, pipeline: &mut TestPipeline) -> Result<()> {
    let fixtures_dir = canonical_path(&resolve_fixtures_dir(&pipeline.test_path));
    let cache_root = canonical_package_root(&fixtures_dir)
        .or_else(|| fixtures_dir.parent().map(Utf8Path::to_path_buf))
        .unwrap_or_default();
    let (fixtures_dir, cache_root) = spelled_from_cwd(&fixtures_dir, &cache_root);
    let fixture_files = if fixtures_dir.is_dir() {
        find_test_files(&fixtures_dir)?
    } else {
        Vec::new()
    };

    // Build the fixture class index separately so it can be merged per-file in
    // Phase 1. Also merge into the combined index for Phase 0 fixture compilation,
    // where cross-package and cross-fixture references are allowed.
    // Also build a fixture superclass index so the class hierarchy
    // resolves correctly for Value sub-subclasses defined across fixture files.
    let mut indexes = build_fixture_class_indexes(&fixture_files)?;

    // Shared test base classes declared in other test files are indexed with
    // the fixtures; the ones not run are compiled after the test files.
    let mut known = pipeline.class_superclass_index.clone();
    known.extend(indexes.1.clone());
    let (known, _) = discovery_hierarchy(known, &pipeline.all_class_infos);
    let bases = base_classes::find_base_classes(
        &pipeline.test_files,
        &pipeline.test_path,
        &fixtures_dir,
        &known,
    )?;
    if !bases.is_empty() {
        let mut files = fixture_files;
        files.extend(bases.iter().map(|base| base.file.clone()));
        indexes = build_fixture_class_indexes(&files)?;
        // A base is compiled as a test file, so it has a test file's module.
        for base in &bases {
            let module_name = test_file_module_name(&base.file, &pipeline.pkg_root_to_name)?;
            indexes.0.insert(base.class_name.clone(), module_name);
        }
    }
    pipeline.base_class_files = bases.into_iter().map(|base| base.file).collect();
    let (
        fixture_class_index,
        fixture_superclass_index,
        fixture_class_infos,
        fixture_protocol_infos,
        fixture_alias_infos,
        fixture_protocol_defs,
        mut fixture_sources,
    ) = indexes;
    pipeline.needed_fixtures = find_needed_fixtures(pipeline, &fixture_sources)?;
    pipeline.fixture_protocol_defs = fixture_protocol_defs;
    pipeline
        .class_module_index
        .extend(fixture_class_index.clone());
    pipeline
        .class_superclass_index
        .extend(fixture_superclass_index);
    // Fixture ClassInfo is included in all_class_infos so the type
    // checker can validate cross-file references in test files. The Shape class
    // name collision between abstract_shape.bt and shape.bt was
    // resolved by renaming abstract_shape's class to AbstractShape.
    pipeline.all_class_infos.extend(fixture_class_infos);
    // Fixture-defined protocols need to flow through to each test
    // file's compilation so their names resolve in the unresolved-class validator.
    pipeline.protocol_infos.extend(fixture_protocol_infos);
    // Fixture-defined type aliases (BT-3563) need to flow through the same
    // way, so a `type Name = ...` declared in one fixture file resolves
    // when referenced as a declared field type from another fixture/test
    // file — mirrors `protocol_infos` immediately above.
    pipeline.all_alias_infos.extend(fixture_alias_infos);
    // Everything every test file and fixture compiles against is now known:
    // build the package once and share it, rather than copying it per file.
    pipeline.package = PackageSurface {
        classes: pipeline.all_class_infos.clone(),
        protocols: pipeline.protocol_infos.clone(),
        protocol_defs: pipeline.fixture_protocol_defs.defs.clone(),
        protocol_sources: pipeline.fixture_protocol_defs.sources.clone(),
        aliases: pipeline.all_alias_infos.clone(),
    }
    .into_package_context(false);

    let fixture_hierarchy = ClassHierarchyContext {
        class_module_index: pipeline.class_module_index.clone(),
        class_superclass_index: pipeline.class_superclass_index.clone(),
        package: std::sync::Arc::clone(&pipeline.package),
    };
    let fixtures_package = pipeline.current_package_for(&fixtures_dir);
    let precompiled = compile_fixtures_directory(
        env,
        &fixtures_dir,
        (!pipeline.keeps_cores).then_some(cache_root.as_path()),
        &pipeline.fixture_compiler(&fixture_hierarchy, fixtures_package.as_deref()),
        &SurfaceInputs {
            class_infos: &pipeline.all_class_infos,
            protocol_infos: &pipeline.protocol_infos,
            alias_infos: &pipeline.all_alias_infos,
            class_superclass_index: &pipeline.class_superclass_index,
            class_module_index: &pipeline.class_module_index,
        },
        &mut fixture_sources,
    )?;
    for module_name in &precompiled {
        pipeline.precompiled_modules.insert(module_name.clone());
    }
    pipeline.all_fixture_modules.extend(precompiled);
    pipeline.fixture_class_index = fixture_class_index;

    Ok(())
}

/// The fixtures a run of one test file loads, or `None` for all of them; the
/// rule is [`needed_fixtures`]'s.
fn find_needed_fixtures(
    pipeline: &TestPipeline,
    fixtures: &FixtureSources,
) -> Result<Option<HashSet<String>>> {
    if !pipeline.test_path.is_file() || !pipeline.discovered_packages.is_empty() {
        return Ok(None);
    }
    let mut tests = Vec::new();
    for file in pipeline.test_files.iter().chain(&pipeline.base_class_files) {
        // A file that cannot be read fails the run where it is compiled.
        let Ok(source) = fs::read_to_string(file) else {
            return Ok(None);
        };
        if !load_directives(&source).is_empty() {
            return Ok(None);
        }
        tests.push(source);
    }
    let modules: Vec<(String, &CachedAst)> = fixtures
        .files()
        .map(|(file, ast)| Ok((fixture_module_name(file)?, ast)))
        .collect::<Result<_>>()?;
    let mut names = needed_fixtures::FixtureNames::default();
    for (module_name, ast) in &modules {
        names.add(module_name, &ast.source, &ast.module);
    }
    let needed = names.needed_by(&tests);
    debug!(?needed, "Fixtures the test file needs (None: all)");
    Ok(needed)
}

/// Phase 1: Discover test classes, compile test files and doc tests.
///
/// For each test file: resolves `@load` fixtures, compiles `TestCase` subclasses
/// to Core Erlang, generates `EUnit` wrappers, and discovers doc tests. Core files
/// are batch-compiled to BEAM at the end for efficiency.
fn discover_and_compile_tests(pipeline: &mut TestPipeline) -> Result<()> {
    let mut fixture_modules_by_name: HashMap<String, Utf8PathBuf> = HashMap::new();
    // Accumulate all test-file core paths; batch-compile after the loop to avoid
    // one BEAM process startup per file.
    let mut pending_test_cores: Vec<Utf8PathBuf> = Vec::new();

    let fixtures_dir = resolve_fixtures_dir(&pipeline.test_path);

    // Clone test_files to avoid borrow conflict with pipeline fields.
    let test_files = pipeline.test_files.clone();

    for test_file in &test_files {
        compile_bunit_test_file(
            pipeline,
            test_file,
            &fixtures_dir,
            &mut fixture_modules_by_name,
            &mut pending_test_cores,
        )?;
    }

    compile_unrun_base_classes(
        pipeline,
        &fixtures_dir,
        &mut fixture_modules_by_name,
        &mut pending_test_cores,
    )?;

    // Batch compile all test file cores in a single BEAM process startup.
    // This replaces the previous per-file compile_batch calls (one BEAM startup per file).
    // Skipped in snapshot-only mode (BT-3887): no `.beam` is ever read from
    // it, and `run_tests` returns right after this function anyway.
    if !pending_test_cores.is_empty() && !pipeline.snapshot_only {
        BeamCompiler::new(pipeline.build_dir.clone())
            .compile_batch(&pending_test_cores)
            .wrap_err("Failed to compile test file BEAM files")?;
    }

    // Deduplicate fixture modules
    pipeline.all_fixture_modules.sort();
    pipeline.all_fixture_modules.dedup();

    Ok(())
}

/// Compile the shared base classes that are not themselves run — the file was
/// not asked for, or its class has no tests — so their subclasses can load.
fn compile_unrun_base_classes(
    pipeline: &mut TestPipeline,
    fixtures_dir: &Utf8Path,
    fixture_modules_by_name: &mut HashMap<String, Utf8PathBuf>,
    pending_cores: &mut Vec<Utf8PathBuf>,
) -> Result<()> {
    let mut files = pipeline.base_class_files.clone();
    files.sort();
    files.dedup();
    for file in &files {
        let module_name = test_file_module_name(file, &pipeline.pkg_root_to_name)?;
        if pipeline
            .compiled_tests
            .iter()
            .any(|t| t.test_class.module_name == module_name)
        {
            continue;
        }
        if pipeline.all_fixture_modules.contains(&module_name) {
            miette::bail!(
                "Test file '{file}' compiles to module '{module_name}', which a fixture \
                 already uses. Rename or move one of the files."
            );
        }
        let (file_class_index, file_super_index) = class_index_for_file(
            file,
            &pipeline.pkg_class_indexes,
            &pipeline.fixture_class_index,
            &pipeline.class_module_index,
            &pipeline.class_superclass_index,
        );
        let hierarchy = ClassHierarchyContext {
            class_module_index: file_class_index,
            class_superclass_index: file_super_index,
            package: std::sync::Arc::clone(&pipeline.package),
        };
        let (_, load_files) = discover_test_classes(file)?;
        resolve_load_directives(
            pipeline,
            file,
            &load_files,
            fixtures_dir,
            fixture_modules_by_name,
            &hierarchy,
        )?;
        let package = pipeline.current_package_for(file);
        let core_file = pipeline
            .fixture_compiler(&hierarchy, package.as_deref())
            .generate_core_file(file, &module_name)
            .wrap_err_with(|| format!("Failed to compile test base class file '{file}'"))?;
        pending_cores.push(core_file);
        // Loaded with the fixtures, ahead of the test classes.
        pipeline.all_fixture_modules.push(module_name);
    }
    Ok(())
}

/// Reject a `TestCase` class that an earlier test class in this run already
/// claims, either by BEAM module name or by class name within one package.
///
/// Module names are path-based (`bt@{package}@test@{path}`, BT-4868), so two
/// files in a package never share one. Files outside any package's `test/` are
/// named by stem alone (`bt@{stem}`), so two of those with the same stem in
/// different directories do collide, and the module check rejects the second.
/// Two files in one package declaring the same
/// `TestCase` subclass still collide on the class itself (the second load
/// would replace the first, and its tests would never run, with counts
/// depending on discovery order — BT-4350), so that is rejected too. The same
/// class name in two *different* packages is fine.
fn check_duplicate_test_module(
    compiled_tests: &[CompiledTest],
    test_class: &TestCaseClass,
    test_file: &Utf8Path,
    package: Option<&str>,
) -> Result<()> {
    if let Some(existing) = compiled_tests
        .iter()
        .find(|c| c.test_class.module_name == test_class.module_name)
    {
        miette::bail!(
            "Duplicate test module '{}': '{}' and '{}' compile to the same module \
             (test class '{}' in '{}', test class '{}' in '{}'). Rename or move one of the files.",
            test_class.module_name,
            existing.source_file,
            test_file,
            existing.test_class.class_name,
            existing.source_file,
            test_class.class_name,
            test_file
        );
    }
    if let Some(existing) = compiled_tests.iter().find(|c| {
        c.test_class.class_name == test_class.class_name && c.package.as_deref() == package
    }) {
        miette::bail!(
            "Duplicate test class '{}': defined in '{}' and '{}'. Rename one of the test classes.",
            test_class.class_name,
            existing.source_file,
            test_file
        );
    }
    Ok(())
}

/// The BEAM module name of a test file: `bt@{package}@test@{path}` for a file
/// under its package's `test/` directory, `bt@{package}@{path}` for one under
/// its `src/` (the name `beamtalk build` and the REPL give it), `bt@{stem}` for
/// any other file (outside a package, or outside both roots). Like the REPL
/// loader, `src/` is tried first.
///
/// Delegates to `beamtalk_core`'s `module_name_for_path`, the rule `beamtalk
/// build` and the REPL loader's compiler-port command use (ADR 0026), so a
/// test file has one name everywhere. `pkg_root_to_name` is keyed by canonical
/// package root. A path segment outside `[A-Za-z0-9_]` fails the run, as it
/// fails `beamtalk build`.
fn test_file_module_name(
    test_file: &Utf8Path,
    pkg_root_to_name: &HashMap<Utf8PathBuf, String>,
) -> Result<String> {
    use beamtalk_core::semantic_analysis::{ModuleRootKind, module_name_for_path};

    let file = canonical_path(test_file);
    let package = canonical_package_root(&file).and_then(|root| {
        pkg_root_to_name
            .get(&root)
            .map(|name| (root, name.as_str()))
    });
    let (relative, package_name, root_kind) = match &package {
        Some((root, name)) => {
            if let Ok(relative) = file.strip_prefix(root.join("src")) {
                (relative, *name, ModuleRootKind::Src)
            } else if let Ok(relative) = file.strip_prefix(root.join("test")) {
                (relative, *name, ModuleRootKind::Test)
            } else {
                (file.as_path(), *name, ModuleRootKind::OutOfTree)
            }
        }
        None => (file.as_path(), "", ModuleRootKind::OutOfTree),
    };
    module_name_for_path(relative, package_name, root_kind)
        .map_err(|e| miette::miette!("Cannot name test file '{test_file}': {e}"))
}

/// Discover, compile, and generate wrappers for a single test file.
///
/// Handles `@load` directive resolution, path-based module naming
/// (`test_file_module_name`), `TestCase` compilation, `EUnit` wrapper
/// generation, and doc test discovery.
fn compile_bunit_test_file(
    pipeline: &mut TestPipeline,
    test_file: &Utf8Path,
    fixtures_dir: &Utf8Path,
    fixture_modules_by_name: &mut HashMap<String, Utf8PathBuf>,
    pending_test_cores: &mut Vec<Utf8PathBuf>,
) -> Result<()> {
    // Build per-file effective class index: own package's classes + fixtures.
    // This prevents class name collisions between packages when running tests
    // from a common parent directory.
    let (file_class_index, file_super_index) = class_index_for_file(
        test_file,
        &pipeline.pkg_class_indexes,
        &pipeline.fixture_class_index,
        &pipeline.class_module_index,
        &pipeline.class_superclass_index,
    );

    let (discovery_super_index, testless) =
        discovery_hierarchy(file_super_index.clone(), &pipeline.all_class_infos);
    let (mut test_classes, load_files) =
        discover_test_classes_in_hierarchy(test_file, &discovery_super_index, &testless)?;

    // BT-4868: a test file's module is named from its path by the one rule the
    // build and the REPL loader share (`bt@{package}@test@{path}`), never from
    // the class it declares, so two files can't collide on a module name and a
    // test file gets the same module under `beamtalk test`, `beamtalk build`
    // and the REPL.
    let test_file_package = pipeline.current_package_for(test_file);
    let module_name = test_file_module_name(test_file, &pipeline.pkg_root_to_name)?;
    for tc in &mut test_classes {
        tc.module_name.clone_from(&module_name);
    }

    // Build hierarchy once for all compilations within this test file.
    let file_hierarchy = ClassHierarchyContext {
        class_module_index: file_class_index.clone(),
        class_superclass_index: file_super_index.clone(),
        package: std::sync::Arc::clone(&pipeline.package),
    };

    // Handle deprecated @load directives as fallback.
    // Fixtures in the fixtures/ directory are already compiled above.
    resolve_load_directives(
        pipeline,
        test_file,
        &load_files,
        fixtures_dir,
        fixture_modules_by_name,
        &file_hierarchy,
    )?;

    // A loose test file (`bt@{stem}`) can share a name with a fixture module,
    // including one this file's own `@load` just compiled; the later
    // `.core`/`.beam` would silently overwrite the earlier one. This runs
    // before any test core is written.
    if pipeline.all_fixture_modules.contains(&module_name) {
        miette::bail!(
            "Test file '{test_file}' compiles to module '{module_name}', which a fixture \
             already uses. Rename or move one of the files."
        );
    }

    // Compile TestCase subclasses
    for test_class in test_classes {
        // Fail fast before writing `<module>.core`: a second file with the
        // same module name would overwrite the first's output (BT-4350).
        check_duplicate_test_module(
            &pipeline.compiled_tests,
            &test_class,
            test_file,
            test_file_package.as_deref(),
        )?;

        // Generate Core Erlang for the test file (BEAM compilation is batched below)
        let core_file = pipeline
            .fixture_compiler(&file_hierarchy, test_file_package.as_deref())
            .generate_core_file(test_file, &test_class.module_name)
            .wrap_err_with(|| format!("Failed to compile test file '{test_file}'"))?;
        pending_test_cores.push(core_file);

        // EUnit wrappers are not generated; beamtalk_test_runner:run_classes/2
        // handles test discovery and execution directly in the Erlang runtime.
        pipeline.compiled_tests.push(CompiledTest {
            source_file: test_file.to_path_buf(),
            package: test_file_package.clone(),
            test_class,
        });
    }

    // Discover doc tests in the same file
    // Doc test EUnit wrappers are still generated but not run here.
    // TODO: Migrate doc tests to use BUnit runner directly.
    pipeline.compiled_doc_test_classes += discover_and_compile_doc_tests(
        test_file,
        &pipeline.fixture_compiler(&file_hierarchy, test_file_package.as_deref()),
    )?;

    Ok(())
}

/// Resolve and compile deprecated `@load` directives for a test file.
///
/// Validates against pre-compiled fixtures, detects module name collisions,
/// and compiles any non-fixture `@load` references that aren't yet available.
fn resolve_load_directives(
    pipeline: &mut TestPipeline,
    test_file: &Utf8Path,
    load_files: &[String],
    fixtures_dir: &Utf8Path,
    fixture_modules_by_name: &mut HashMap<String, Utf8PathBuf>,
    hierarchy: &ClassHierarchyContext,
) -> Result<()> {
    for load_path in load_files {
        let fixture_path = Utf8PathBuf::from(load_path);

        let fixture_module = fixture_module_name(&fixture_path)?;

        // Skip if already pre-compiled from the fixtures directory
        if pipeline.precompiled_modules.contains(&fixture_module) {
            if canonical_path(&fixture_path).starts_with(canonical_path(fixtures_dir)) {
                // This @load points into fixtures_dir itself -- already compiled in Phase 0
                errln!(
                    "Deprecated: '// @load {load_path}' in '{test_file}' \u{2014} fixture is already available \
                     from the fixtures directory. Remove this directive."
                );
                continue;
            }
            // A non-fixture @load shares a module name with a precompiled fixture --
            // running both would silently use the wrong implementation.
            miette::bail!(
                "Fixture module name collision for '{fixture_module}': \
                 precompiled fixture vs '@load {load_path}' in '{test_file}'"
            );
        }

        // Non-fixture @load (e.g., examples/) -- compile and warn
        errln!(
            "Deprecated: '// @load {load_path}' in '{test_file}' \u{2014} move fixture to '{fixtures_dir}' to \
             make it automatically available."
        );

        if let Some(existing_path) = fixture_modules_by_name.get(&fixture_module) {
            if existing_path != &fixture_path {
                miette::bail!(
                    "Fixture module name collision for '{fixture_module}': '{}' vs '{}'",
                    existing_path,
                    fixture_path
                );
            }
            // Already compiled this fixture -- skip
            continue;
        }
        fixture_modules_by_name.insert(fixture_module.clone(), fixture_path.clone());

        // The fixture's `.core` would overwrite an earlier loose test file that
        // is already named `bt@{stem}` with the same stem.
        if let Some(test) = pipeline
            .compiled_tests
            .iter()
            .find(|c| c.test_class.module_name == fixture_module)
        {
            miette::bail!(
                "Fixture module name collision for '{fixture_module}': '@load {load_path}' in \
                 '{test_file}' vs test file '{}'. Rename or move one of the files.",
                test.source_file
            );
        }

        if !fixture_path.exists() {
            miette::bail!(
                "Fixture file '{}' referenced by @load in '{}' not found",
                load_path,
                test_file
            );
        }
        let fixture_package = pipeline.current_package_for(&fixture_path);
        let module_name = pipeline
            .fixture_compiler(hierarchy, fixture_package.as_deref())
            .compile_fixture(&fixture_path)?;
        pipeline.all_fixture_modules.push(module_name);
    }

    Ok(())
}

/// BT-5800: a class compiled only from `test/` (a `TestCase` subclass or a
/// fixture) must not share its name with a class a dependency defines — the
/// runtime class registry is keyed by bare name, so it would replace the
/// dependency's class for the whole run (ADR 0070 §3). `build` has already
/// checked the package's `src/` classes.
fn reject_test_class_clashes(
    pkg_root: &Utf8Path,
    deps: &[super::deps::path::ResolvedDependency],
) -> Result<()> {
    let test_files =
        super::build::collect_source_files_from_dir(&pkg_root.join("test")).unwrap_or_default();
    super::build::reject_test_class_clashes(&test_files, pkg_root, deps)
}

/// Phase 2: Build all discovered packages so their `.beam` files are available.
///
/// Ensures package-defined classes are compiled and their `on_load` hooks
/// will register them in the class registry when loaded during the test run.
fn build_packages(env: &Env, pipeline: &mut TestPipeline) -> Result<()> {
    for ((pkg_root, pkg), inputs) in pipeline
        .discovered_packages
        .iter()
        .zip(&mut pipeline.package_inputs)
    {
        let pkg_layout = BuildLayout::new(pkg_root);
        super::human_line(
            pipeline.format,
            format!("Building package '{}'...", pkg.name),
        );
        let build_options = package_build_options(
            super::WarningFlags {
                warnings_as_errors: pipeline.warnings_as_errors,
                no_warnings: pipeline.suppress_warnings,
            },
            super::OptimizeFlag {
                optimize: pipeline.optimize_beam,
            },
        );
        super::build::build_for_tests(env, pkg_root.as_str(), &build_options).wrap_err_with(
            || {
                format!(
                    "Failed to build package '{}' before running tests",
                    pkg.name
                )
            },
        )?;
        // A dependency resolve that failed at the start of the run is retried
        // here and fails hard, as the clash check always did.
        inputs
            .resolve_again_if_failed(env, &build_options)
            .wrap_err_with(|| {
                format!("Failed to resolve dependencies of package '{}'", pkg.name)
            })?;
        reject_test_class_clashes(pkg_root, &inputs.resolved_deps).wrap_err_with(|| {
            format!(
                "Test classes of package '{}' clash with its dependencies",
                pkg.name
            )
        })?;
        let built = BuiltPackage::read(pkg_root)?;
        pipeline.package_modules.extend(built.modules);
        pipeline.package_ebin_dirs.extend(built.code_paths);
        for name in built.otp_apps {
            if !pipeline.hex_dep_names.contains(&name) {
                pipeline.hex_dep_names.push(name);
            }
        }

        // Compile native/test/*.erl test helpers via erlc.
        // These are Erlang modules only needed during test runs (e.g. test
        // servers, mocks). They go into their own ebin, which `build`'s
        // native-beam pruning never touches, so a concurrent `beamtalk build`
        // cannot delete them while the tests run (BT-5186).
        let native_test_dir = pkg_root.join("native").join("test");
        if native_test_dir.exists() && native_test_dir.is_dir() {
            // `build()` has released the project lock; re-take it while
            // writing `_build/` so two `beamtalk test` runs do not interleave.
            let project_lock = super::dir_lock::lock_project_build(env, pkg_root)?;
            let helper_ebin = compile_native_test_erlang(
                pkg_root,
                &native_test_dir,
                &pipeline.package_ebin_dirs,
            )?;
            drop(project_lock);
            if helper_ebin.is_dir() && !pipeline.package_ebin_dirs.contains(&helper_ebin) {
                pipeline.package_ebin_dirs.push(helper_ebin);
            }

            // Discover native EUnit test modules (_test or _tests suffix)
            // from source files to avoid picking up stale .beam artifacts.
            // Skip duplicates (BEAM code path is global, first module wins).
            for erl_file in beamtalk_cli::path_util::erl_files_in(&native_test_dir)? {
                if let Some(stem) = erl_file.file_stem()
                    && (stem.ends_with("_test") || stem.ends_with("_tests"))
                {
                    let module = stem.to_string();
                    if pipeline.native_test_modules.contains(&module) {
                        errln!(
                            "Warning: duplicate native test module '{}' in package \
                                     '{}' — skipping (already discovered in another package)",
                            module,
                            pkg.name
                        );
                    } else {
                        pipeline.native_test_modules.push(module);
                    }
                }
            }
        } else {
            // `native/test/` is gone: so are its helpers (they are already not
            // known modules, `project_test_helper_ebin_dir`).
            let helper_ebin = pkg_layout.native_test_ebin_dir();
            if helper_ebin.is_dir() {
                let _project_lock = super::dir_lock::lock_project_build(env, pkg_root)?;
                fs::remove_dir_all(&helper_ebin)
                    .into_diagnostic()
                    .wrap_err_with(|| format!("Failed to remove stale '{helper_ebin}'"))?;
            }
        }
    }

    Ok(())
}

/// What a node needs to run code of a package that has been built.
pub(crate) struct BuiltPackage {
    /// The modules of the package, then of its Beamtalk dependencies, to load
    /// so that their classes register.
    pub(crate) modules: Vec<String>,
    /// Every ebin directory of the build.
    pub(crate) code_paths: Vec<Utf8PathBuf>,
    /// OTP applications of the hex dependencies, to start.
    pub(crate) otp_apps: Vec<String>,
}

impl BuiltPackage {
    pub(crate) fn read(pkg_root: &Utf8Path) -> Result<Self> {
        let pkg_layout = BuildLayout::new(pkg_root);
        let mut modules = collect_beam_module_names(&pkg_layout.ebin_dir())?;
        debug!(count = modules.len(), "Discovered package modules");

        // Use BeamEnvironment for unified code path and OTP app collection.
        // The environment includes package ebin, dep ebins, native ebin, rebar3 ebins.
        let beam_env =
            super::beam_environment::BeamEnvironment::from_layout(&pkg_layout, pkg_root)?;

        // ADR 0070: Discover dep modules for on_load class registration.
        // Only BT dependency ebins need explicit module loading — native and
        // rebar3 ebins contain plain Erlang modules that load on demand.
        for dep_ebin in super::deps::collect_dep_ebin_paths(&pkg_layout) {
            if let Ok(dep_modules) = collect_beam_module_names(&dep_ebin) {
                modules.extend(dep_modules);
            }
        }

        Ok(Self {
            modules,
            code_paths: beam_env.code_paths,
            otp_apps: beam_env.otp_apps,
        })
    }
}

/// Compile native Erlang test helpers from `native/test/` via erlc.
///
/// These modules (test servers, mocks, etc.) are only needed during test runs.
/// Output goes to `_build/dev/native_test/ebin/`
/// ([`BuildLayout::native_test_ebin_dir`]), apart from the regular native
/// modules, whose stale-beam pruning in `beamtalk build` would delete them
/// (BT-5186). Beams of helpers whose source is gone are removed. Returns the
/// helper ebin directory.
fn compile_native_test_erlang(
    pkg_root: &Utf8Path,
    native_test_dir: &Utf8Path,
    ebin_dirs: &[Utf8PathBuf],
) -> Result<Utf8PathBuf> {
    // Sorted by the lister, for deterministic compilation order across platforms.
    let erl_files = beamtalk_cli::path_util::erl_files_in(native_test_dir)?;

    let test_layout = BuildLayout::new(pkg_root);
    let ebin_dir = test_layout.native_test_ebin_dir();
    let include_dir = pkg_root.join("native").join("include");
    let invocation = beamtalk_cli::erlc::ErlcInvocation::new(&ebin_dir)
        .debug_info()
        .docs()
        .erl_libs(&test_layout.rebar_lib_dir())
        .code_paths(ebin_dirs)
        .runtime_include()
        .include_dir(&include_dir);
    let compiled = super::native_beams::compile_native_beams(
        &ebin_dir,
        &erl_files,
        &[include_dir],
        invocation,
        "Native test Erlang compilation",
    )?;
    debug!(compiled, "Compiled native test Erlang helpers");

    Ok(ebin_dir)
}

/// Format the final one-line run summary.
///
/// Nothing parses the failure count out of this line (a CI workflow once did,
/// to tell a known `beamtalk-http` network flake from a real regression, but
/// that test is now hermetic by default). `summary_line_format` and
/// the tests of [`failure`] keep pinning both formats anyway, since they're
/// still user-facing display text worth a regression test.
///
/// Green, or with failures only their number in red.
fn summary_line(
    file_count: usize,
    total_tests: usize,
    total_passed: usize,
    total_failed: usize,
    elapsed_secs: f64,
    painter: Painter,
) -> Styled {
    let mut failed = Styled::from(format!("{total_failed} failed"));
    if total_failed > 0 {
        failed = painter.paint(color::RED, failed);
    }
    let line = Styled::from(format!(
        "{file_count} file(s), {total_tests} tests, {total_passed} passed, "
    ))
    .then(failed)
    .then(format!(" ({elapsed_secs:.1}s)"));
    if total_failed > 0 {
        line
    } else {
        painter.paint(color::GREEN, line)
    }
}

/// The `beamtalk test --format json` document (see `docs/cli-json-output.md`).
///
/// `classes` lists every test class that ran, in compile order, then any
/// other class the runner reported (doc tests), then one `kind: "native"`
/// entry per `EUnit` module. `results` is `None` when no tests were found.
fn test_report_json(
    pipeline: &TestPipeline,
    results: Option<&TestResults>,
    duration_secs: f64,
) -> serde_json::Value {
    let mut classes: Vec<serde_json::Value> = Vec::new();
    let (mut total, mut passed, mut failed, mut skipped) = (0usize, 0usize, 0usize, 0usize);

    if let Some(bunit) = results.and_then(|r| r.bunit.as_ref()) {
        let mut order: Vec<String> = pipeline
            .compiled_tests
            .iter()
            .map(|c| c.test_class.class_name.clone())
            .collect();
        for t in &bunit.tests {
            let class = t.class.clone().unwrap_or_else(|| t.name.clone());
            if !order.contains(&class) {
                order.push(class);
            }
        }
        for class in order {
            let tests: Vec<serde_json::Value> = bunit
                .tests
                .iter()
                .filter(|t| t.class.as_ref().unwrap_or(&t.name) == &class)
                .map(|t| {
                    let status = match t.status.as_str() {
                        "pass" => "passed",
                        "fail" => "failed",
                        "skip" => "skipped",
                        other => other,
                    };
                    let mut entry = serde_json::json!({
                        "name": t.name,
                        "status": status,
                        "message": t.error,
                        "frames": t.frames.clone().unwrap_or_else(|| serde_json::json!([])),
                    });
                    // ADR 0163, BT-6453/6454: every failing property has one.
                    if let Some(property) = &t.property {
                        entry["property"] = property.clone();
                    }
                    entry
                })
                .collect();
            let count = |status: &str| tests.iter().filter(|t| t["status"] == status).count();
            classes.push(serde_json::json!({
                "name": class,
                "kind": "bunit",
                "total": tests.len(),
                "passed": count("passed"),
                "failed": count("failed"),
                "skipped": count("skipped"),
                "tests": tests,
            }));
        }
        total += bunit.total;
        passed += bunit.passed;
        failed += bunit.failed;
        skipped += bunit.tests.iter().filter(|t| t.status == "skip").count();
    }

    let mut native_output = serde_json::Value::Null;
    if let Some(native) = results.and_then(|r| r.native.as_ref()) {
        for (module, p, f, sk) in &native.modules {
            classes.push(serde_json::json!({
                "name": module,
                "kind": "native",
                "total": p + f + sk,
                "passed": p,
                "failed": f,
                "skipped": sk,
                "tests": [],
            }));
            skipped += sk;
        }
        if native.failed > 0 && !native.output.is_empty() {
            native_output = native.output.clone().into();
        }
        total += native.total;
        passed += native.passed;
        failed += native.failed;
    }

    let mut report = serde_json::json!({
        "success": failed == 0,
        "classes": classes,
        "native_output": native_output,
        // ADR 0163: the run's base seed (what `random` drew, when it did), the
        // `baseSeed` of each failing property's `property` object.
        "property_seed": pipeline.property.seed,
        "summary": {
            "files": pipeline.test_files.len() + pipeline.native_test_modules.len(),
            "total": total,
            "passed": passed,
            "failed": failed,
            "skipped": skipped,
            "duration_secs": duration_secs,
        },
    });
    // BT-6061: present only for a `--profile` run, as the runtime builds it
    // (`beamtalk_tracing:profile_json/1`): `{wall_ms, methods: [...]}`.
    if let Some(profile) = results
        .and_then(|r| r.bunit.as_ref())
        .and_then(|b| b.profile.as_ref())
    {
        report["profile"] = profile.json.clone();
    }
    report
}

/// Report one class that the run did not report when it finished.
fn report_class(pipeline: &TestPipeline, name: &str, passed: usize, failed: usize, skipped: usize) {
    if failed + skipped > 0 || !pipeline.shown.quiet {
        super::human_line(
            pipeline.format,
            monitor::class_line(name, passed, failed, skipped),
        );
    }
}

/// Phase 4: Aggregate and report test results.
///
/// Displays the failures, each with what the test logged, and the summary of the
/// `BUnit` and native `EUnit` runs. The classes were reported as they finished
/// ([`monitor`]); one that was not (its process was killed) is reported here.
#[allow(clippy::too_many_lines)] // one linear report: BUnit, native, summary
fn report_results(
    pipeline: &TestPipeline,
    results: &mut TestResults,
    start_time: Instant,
) -> Result<()> {
    // BT-6080: written before any failure bails, so a failed run still reports.
    if let (Some(path), Some(bunit)) = (&pipeline.junit, &results.bunit) {
        // A report that cannot be written must not hide the test outcome.
        if let Err(e) = fs::write(path, junit::render(bunit)) {
            errln!("warning: could not write JUnit report '{path}': {e}");
        }
    }
    let mut failed_details = Vec::new();
    let mut total_tests: usize = 0;
    let mut total_passed: usize = 0;
    let mut total_failed: usize = 0;
    let mut logs_of_passed: usize = 0;

    // Report BUnit results
    if let Some(result) = &mut results.bunit {
        // Group test results by class name from the JSON "class" field.
        let mut class_results: HashMap<String, (usize, usize, usize)> = HashMap::new();

        for test in &result.tests {
            let class_name = test.class.clone().unwrap_or_else(|| test.name.clone());

            let (passed, failed, skipped) = class_results.entry(class_name).or_insert((0, 0, 0));

            match test.status.as_str() {
                "pass" => *passed += 1,
                "fail" => *failed += 1,
                "skip" => *skipped += 1,
                _ => {}
            }
        }

        for compiled in &pipeline.compiled_tests {
            let class_name = &compiled.test_class.class_name;
            if result.reported.contains(class_name) {
                continue;
            }
            if let Some(&(passed, failed, skipped)) = class_results.get(class_name) {
                report_class(pipeline, class_name, passed, failed, skipped);
            }
        }

        failed_details.extend(result.take_failures(pipeline.colors.stderr));
        logs_of_passed += result.log.of_passed();
        total_tests += result.total;
        total_passed += result.passed;
        total_failed += result.failed;
    }

    // Report native EUnit results
    if let Some(native) = &mut results.native {
        for (module, passed, failed, skipped) in &native.modules {
            if !native.reported.contains(module) {
                let name = format!("{module} (native)");
                report_class(pipeline, &name, *passed, *failed, *skipped);
            }
        }

        if native.failed > 0 && !native.output.is_empty() {
            failed_details.push(Styled::from(native.output.clone()));
        }
        failed_details.extend(unfinished_log(&mut native.log, pipeline.colors.stderr));
        logs_of_passed += native.log.of_passed();

        total_tests += native.total;
        total_passed += native.passed;
        total_failed += native.failed;
    }

    let file_count = pipeline.test_files.len() + pipeline.native_test_modules.len();
    let elapsed = start_time.elapsed();
    let elapsed_secs = elapsed.as_secs_f64();

    let summary = summary_line(
        file_count,
        total_tests,
        total_passed,
        total_failed,
        elapsed_secs,
        if total_failed == 0 {
            pipeline.colors.report
        } else {
            pipeline.colors.stderr
        },
    );

    if pipeline.format == super::OutputFormat::Json {
        outln!(
            "{}",
            test_report_json(pipeline, Some(results), elapsed_secs)
        );
    }
    // BT-6061: the table the runtime renders (`beamtalk_tracing:profile_text/1`),
    // the same text `Tracing profile:` prints at the REPL.
    if let Some(profile) = results.bunit.as_ref().and_then(|b| b.profile.as_ref()) {
        super::human_line(pipeline.format, "");
        super::human_line(pipeline.format, &profile.text);
    }
    super::human_line(pipeline.format, "");
    if logs_of_passed > 0 && !pipeline.shown.quiet {
        super::human_line(
            pipeline.format,
            pipeline.colors.report.paint(
                color::DIM,
                format!(
                    "{logs_of_passed} log message(s) of passing tests were kept back; --show-logs shows them"
                ),
            ),
        );
    }
    if total_failed == 0 {
        super::human_line(pipeline.format, &summary);
    } else {
        print_failures(&failed_details);
        errln!();
        errln!("{summary}");
        miette::bail!("{total_failed} test(s) failed");
    }

    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    /// BT-5186: `native/test/` helpers are compiled where `beamtalk build`'s
    /// native-beam pruning never looks, so a build running alongside the tests
    /// cannot delete them; a helper whose source is gone is removed.
    #[test]
    #[ignore = "requires erlc"]
    fn native_test_helpers_survive_a_concurrent_build_prune() {
        let env = &beamtalk_cli::env::Env::from_process();
        let temp = tempfile::TempDir::new().unwrap();
        let root = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
        fs::create_dir_all(root.join("src")).unwrap();
        fs::create_dir_all(root.join("native/test")).unwrap();
        fs::write(
            root.join("beamtalk.toml"),
            "[package]\nname = \"helpers\"\nversion = \"0.1.0\"\n",
        )
        .unwrap();
        fs::write(root.join("src/main.bt"), "main := [42].").unwrap();
        fs::write(
            root.join("native/app_native.erl"),
            "-module(app_native).\n-export([f/0]).\nf() -> ok.\n",
        )
        .unwrap();
        fs::write(
            root.join("native/test/my_helper.erl"),
            "-module(my_helper).\n-export([g/0]).\ng() -> ok.\n",
        )
        .unwrap();
        let options = beamtalk_core::CompilerOptions::default();
        super::super::build::build(env, root.as_str(), &options, false).unwrap();

        let helper_ebin =
            compile_native_test_erlang(&root, &root.join("native/test"), &[]).unwrap();
        assert!(helper_ebin.join("my_helper.beam").exists());

        // What a concurrent `beamtalk build` does to the native ebin.
        super::super::build::build(env, root.as_str(), &options, false).unwrap();
        assert!(
            helper_ebin.join("my_helper.beam").exists(),
            "a build pruned the test helper out from under the test run"
        );
        assert!(
            BuildLayout::new(&root)
                .native_ebin_dir()
                .join("app_native.beam")
                .exists()
        );

        fs::remove_file(root.join("native/test/my_helper.erl")).unwrap();
        compile_native_test_erlang(&root, &root.join("native/test"), &[]).unwrap();
        assert!(
            !helper_ebin.join("my_helper.beam").exists(),
            "a removed helper's beam is pruned"
        );
    }

    /// Pins the summary line's display format. See [`summary_line`] for the
    /// format's history and why it's still worth pinning.
    #[test]
    fn summary_line_format() {
        let line = |failed, painter| summary_line(8, 168, 168 - failed, failed, 39.84, painter);
        let some = "8 file(s), 168 tests, 167 passed, 1 failed (39.8s)";
        let none = "8 file(s), 168 tests, 168 passed, 0 failed (39.8s)";
        assert_eq!(line(1, Painter::PLAIN), some);
        assert_eq!(line(0, Painter::PLAIN), none);
        assert_eq!(
            line(1, Painter::COLOR).to_string(),
            some.replace("1 failed", "\x1b[31m1 failed\x1b[0m")
        );
        assert_eq!(
            line(0, Painter::COLOR).to_string(),
            format!("\x1b[32m{none}\x1b[0m")
        );
    }

    fn write_bt_file(name: &str, content: &str) -> (tempfile::TempDir, Utf8PathBuf) {
        let temp = tempfile::TempDir::new().unwrap();
        let file = Utf8PathBuf::from_path_buf(temp.path().join(name)).unwrap();
        fs::write(&file, content).unwrap();
        (temp, file)
    }

    fn temp_utf8_dir() -> (tempfile::TempDir, Utf8PathBuf) {
        let temp = tempfile::TempDir::new().unwrap();
        let canonical = beamtalk_core::paths::canonicalize(temp.path())
            .unwrap_or_else(|_| temp.path().to_path_buf());
        let dir = Utf8PathBuf::from_path_buf(canonical).unwrap();
        (temp, dir)
    }

    #[test]
    fn test_discover_no_test_classes() {
        let (_temp, file) = write_bt_file("plain.bt", "Object subclass: Plain\n  foo => 42\n");

        let (classes, loads) = discover_test_classes(&file).unwrap();
        assert!(classes.is_empty());
        assert!(loads.is_empty());
    }

    #[test]
    fn test_discover_rejects_file_with_parse_error() {
        // BT-4304: a syntax error must surface, not read as "no tests".
        let (_temp, file) = write_bt_file(
            "broken_test.bt",
            "TestCase subclass: BrokenTest\n  testIt => self assert: (1 + ) equals: 3\n",
        );

        let err = discover_test_classes(&file).unwrap_err();
        let msg = format!("{err}");
        assert!(msg.contains("Failed to parse test file"), "{msg}");
        assert!(msg.contains("broken_test.bt"), "{msg}");
    }

    #[test]
    fn test_discover_test_case_subclass() {
        let (_temp, file) = write_bt_file(
            "my_test.bt",
            "TestCase subclass: MyTest\n  testAdd => self assert: (1 + 2) equals: 3\n  helper => nil\n",
        );

        let (classes, _) = discover_test_classes(&file).unwrap();
        assert_eq!(classes.len(), 1);
        assert_eq!(classes[0].class_name, "MyTest");
        assert_eq!(classes[0].test_methods, vec!["testAdd"]);
    }

    #[test]
    fn test_discover_methods_outside_of_the_class() {
        let (_temp, file) = write_bt_file(
            "outside_test.bt",
            "TestCase subclass: OutsideTest\n  helper => 1\n\n\
             OutsideTest >> testOut => self assert: true\n\n\
             OutsideTest class >> testNot => 1\n",
        );

        let (classes, _) = discover_test_classes(&file).unwrap();
        assert_eq!(classes.len(), 1);
        assert_eq!(classes[0].test_methods, vec!["testOut"]);
    }

    #[test]
    fn test_discover_indirect_subclass_through_superclass_index() {
        // BT-3768: the abstract test case lives in a fixture; the concrete
        // subclass has no test method of its own and inherits them.
        let (_temp, file) = write_bt_file(
            "concrete_test.bt",
            "AbstractMatrixTest subclass: ConcreteTest\n  subject => 42\n",
        );
        let index: HashMap<String, String> =
            [("AbstractMatrixTest".to_string(), "TestCase".to_string())]
                .into_iter()
                .collect();

        let (classes, _) =
            discover_test_classes_in_hierarchy(&file, &index, &HashSet::new()).unwrap();
        assert_eq!(classes.len(), 1);
        assert_eq!(classes[0].class_name, "ConcreteTest");
        assert!(classes[0].test_methods.is_empty());

        // Without the index the superclass is unknown, so nothing is found.
        let (classes, _) = discover_test_classes(&file).unwrap();
        assert!(classes.is_empty());
    }

    #[test]
    fn test_indirect_subclass_without_any_test_method_is_not_run() {
        let temp = tempfile::tempdir().unwrap();
        let file = Utf8PathBuf::from_path_buf(temp.path().join("mid_test.bt")).unwrap();
        fs::write(&file, "BareBase subclass: MidTest\n  helper => 1\n").unwrap();
        let index: HashMap<String, String> =
            [("BareBase".to_string(), "TestCase".to_string())].into();
        let testless: HashSet<String> = ["BareBase".to_string()].into();
        let (classes, _) = discover_test_classes_in_hierarchy(&file, &index, &testless).unwrap();
        assert!(classes.is_empty());
    }

    #[test]
    fn test_inherits_from_test_case_stops_on_a_cycle() {
        let index: HashMap<String, String> = [
            ("A".to_string(), "B".to_string()),
            ("B".to_string(), "A".to_string()),
        ]
        .into_iter()
        .collect();
        assert!(!inherits_from_test_case("A", &index));
        assert!(inherits_from_test_case("TestCase", &index));
    }

    #[test]
    fn test_discover_setup_teardown() {
        let (_temp, file) = write_bt_file(
            "lifecycle.bt",
            "TestCase subclass: LifecycleTest\n  setUp => nil\n  tearDown => nil\n  testIt => self assert: true\n",
        );

        let (classes, _) = discover_test_classes(&file).unwrap();
        assert_eq!(classes.len(), 1);
        // No setUp/tearDown detection — handled by the BUnit runtime.
        // Only test method discovery matters for the CLI now.
        assert_eq!(classes[0].test_methods, vec!["testIt"]);
    }

    #[test]
    fn test_discover_load_directives() {
        let (_temp, file) = write_bt_file(
            "with_load.bt",
            "// @load stdlib/test/fixtures/counter.bt\nTestCase subclass: T\n  testX => nil\n",
        );

        let (_, loads) = discover_test_classes(&file).unwrap();
        assert_eq!(loads, vec!["stdlib/test/fixtures/counter.bt"]);
    }

    // test_generate_eunit_wrapper_simple no longer applies — EUnit wrappers are no longer generated.
    // Test discovery and execution now use beamtalk_test_runner:run_classes/2 directly.

    #[test]
    fn test_collect_beam_module_names() {
        let (_temp, dir) = temp_utf8_dir();

        // Create some .beam files and non-.beam files
        fs::write(dir.join("bt@my_app@counter.beam"), b"fake beam").unwrap();
        fs::write(dir.join("bt@my_app@math.beam"), b"fake beam").unwrap();
        fs::write(dir.join("bt@my_app@counter.core"), b"fake core").unwrap();
        fs::write(dir.join("my_app.app"), b"fake app").unwrap();

        let modules = collect_beam_module_names(&dir).unwrap();
        assert_eq!(modules.len(), 2);
        assert!(modules.contains(&"bt@my_app@counter".to_string()));
        assert!(modules.contains(&"bt@my_app@math".to_string()));
    }

    #[test]
    fn test_collect_beam_module_names_empty_dir() {
        let (_temp, dir) = temp_utf8_dir();

        let modules = collect_beam_module_names(&dir).unwrap();
        assert!(modules.is_empty());
    }

    #[test]
    fn test_build_fixture_class_module_index_flat() {
        let (_temp, dir) = temp_utf8_dir();

        // Fixture also declares a protocol so we can assert the
        // returned `protocol_infos` carries it through.
        fs::write(
            dir.join("counter.bt"),
            "Protocol define: Tickable\n  tick -> Integer\n\n\
             Object subclass: Counter\n  count => 0\n",
        )
        .unwrap();

        let files = vec![dir.join("counter.bt")];
        let (module_index, superclass_index, _class_infos, protocol_infos, _alias_infos, ..) =
            build_fixture_class_indexes(&files).unwrap();
        assert_eq!(
            module_index.get("Counter").map(String::as_str),
            Some("bt@counter")
        );
        assert_eq!(
            superclass_index.get("Counter").map(String::as_str),
            Some("Object")
        );
        assert!(
            protocol_infos.iter().any(|p| p.name == "Tickable"),
            "expected fixture-defined protocol `Tickable` to be extracted"
        );
    }

    #[test]
    fn test_build_fixture_class_module_index_subdirectory() {
        let temp = tempfile::TempDir::new().unwrap();
        let subdir = Utf8PathBuf::from_path_buf(temp.path().join("scheme")).unwrap();
        fs::create_dir_all(&subdir).unwrap();

        fs::write(
            subdir.join("scheme_env.bt"),
            "Object subclass: SchemeEnv\n  lookup => nil\n",
        )
        .unwrap();

        // fixture_module_name uses the file stem only, so scheme_env.bt → bt@scheme_env
        let files = vec![subdir.join("scheme_env.bt")];
        let (module_index, superclass_index, _class_infos, protocol_infos, _alias_infos, ..) =
            build_fixture_class_indexes(&files).unwrap();
        assert_eq!(
            module_index.get("SchemeEnv").map(String::as_str),
            Some("bt@scheme_env")
        );
        assert_eq!(
            superclass_index.get("SchemeEnv").map(String::as_str),
            Some("Object")
        );
        assert!(
            protocol_infos.is_empty(),
            "fixture has no protocols — extracted list should be empty"
        );
    }

    #[test]
    fn test_collect_beam_module_names_nonexistent_dir() {
        let dir = Utf8PathBuf::from("/nonexistent/path");
        let modules = collect_beam_module_names(&dir).unwrap();
        assert!(modules.is_empty());
    }

    #[test]
    fn test_find_package_root_found() {
        let (_temp, dir) = temp_utf8_dir();

        // Create nested structure: pkg/test/my_test.bt with beamtalk.toml at pkg/
        let pkg_dir = dir.join("pkg");
        let test_dir = pkg_dir.join("test");
        fs::create_dir_all(&test_dir).unwrap();
        fs::write(
            pkg_dir.join("beamtalk.toml"),
            "[package]\nname = \"my_pkg\"\nversion = \"0.1.0\"\n",
        )
        .unwrap();
        fs::write(test_dir.join("my_test.bt"), "").unwrap();

        let result = find_package_root(&test_dir.join("my_test.bt"));
        assert_eq!(result, Some(pkg_dir));
    }

    #[test]
    fn test_find_package_root_not_found() {
        let (_temp, dir) = temp_utf8_dir();

        // No beamtalk.toml anywhere
        fs::create_dir_all(dir.join("sub")).unwrap();
        fs::write(dir.join("sub/test.bt"), "").unwrap();

        let result = find_package_root(&dir.join("sub/test.bt"));
        assert!(result.is_none());
    }

    /// Walking up from a relative single-component path (e.g. "test")
    /// yields "" as the parent directory. The guard in `find_package_root` must
    /// return `None` before treating "" as a valid package root, since
    /// `"".join("beamtalk.toml")` resolves to `"beamtalk.toml"` relative to
    /// CWD and would return `Some("")`, causing `build("", ...)` to fail.
    ///
    /// This test is hermetic: it sets up a temp dir with a `beamtalk.toml` at
    /// its root, changes the process CWD to that dir, and asserts that passing
    /// a single-component relative path like `"test"` returns `None` (not
    /// `Some("") `) even though `beamtalk.toml` is now discoverable from the
    /// empty parent path. Uses `#[serial(cwd)]` to avoid CWD races.
    #[test]
    #[serial_test::serial(cwd)]
    fn test_find_package_root_relative_path_does_not_return_empty() {
        let temp = tempfile::TempDir::new().unwrap();

        // Write a beamtalk.toml at the temp dir root so that "".join("beamtalk.toml")
        // would find it if the guard were absent.
        fs::write(
            temp.path().join("beamtalk.toml"),
            "[package]\nname = \"my_pkg\"\nversion = \"0.1.0\"\n",
        )
        .unwrap();

        let _cwd_guard = beamtalk_workspace::test_cwd::CwdGuard::enter(temp.path());

        // Single-component relative paths: parent is "" which would resolve
        // "beamtalk.toml" in the CWD without the guard. With the guard they
        // must return None — the CWD root is handled by the canonical_path(".")
        // check in run_tests, not by walking relative path ancestors.
        for rel in &["test", "src", "lib"] {
            let result = find_package_root(Utf8Path::new(rel));
            assert!(
                result.is_none(),
                "find_package_root(\"{rel}\") should return None for single-component \
                 relative paths, got {result:?}"
            );
        }
    }

    #[test]
    fn test_find_package_root_directory_input() {
        let (_temp, dir) = temp_utf8_dir();

        fs::write(
            dir.join("beamtalk.toml"),
            "[package]\nname = \"my_pkg\"\nversion = \"0.1.0\"\n",
        )
        .unwrap();

        let result = find_package_root(&dir);
        assert_eq!(result, Some(dir));
    }

    #[test]
    fn test_class_index_for_file_uses_own_package() {
        let (_temp, dir) = temp_utf8_dir();

        // Two packages, each defining a class named "Counter"
        let pkg_a = dir.join("pkg_a");
        let pkg_b = dir.join("pkg_b");
        fs::create_dir_all(pkg_a.join("test")).unwrap();
        fs::create_dir_all(pkg_b.join("test")).unwrap();
        fs::write(
            pkg_a.join("beamtalk.toml"),
            "[package]\nname = \"pkg_a\"\nversion = \"0.1.0\"\n",
        )
        .unwrap();
        fs::write(
            pkg_b.join("beamtalk.toml"),
            "[package]\nname = \"pkg_b\"\nversion = \"0.1.0\"\n",
        )
        .unwrap();

        let mut index_a: HashMap<String, String> = HashMap::new();
        index_a.insert("Counter".to_string(), "bt@pkg_a@counter".to_string());
        let mut index_b: HashMap<String, String> = HashMap::new();
        index_b.insert("Counter".to_string(), "bt@pkg_b@counter".to_string());

        let mut pkg_class_indexes: PkgClassIndexes = HashMap::new();
        pkg_class_indexes.insert(canonical_path(&pkg_a), (index_a.clone(), HashMap::new()));
        pkg_class_indexes.insert(canonical_path(&pkg_b), (index_b.clone(), HashMap::new()));

        // Merged index has pkg_b's entry (inserted last, overwrites pkg_a's)
        let mut merged: HashMap<String, String> = HashMap::new();
        merged.extend(index_a);
        merged.extend(index_b); // overwrites Counter

        let fixture_index: HashMap<String, String> = HashMap::new();
        let merged_super: HashMap<String, String> = HashMap::new();

        // Test file in pkg_a should get pkg_a's Counter, not pkg_b's
        let test_file_a = pkg_a.join("test/counter_test.bt");
        fs::write(&test_file_a, "").unwrap();
        let (class_idx, _) = class_index_for_file(
            &test_file_a,
            &pkg_class_indexes,
            &fixture_index,
            &merged,
            &merged_super,
        );
        assert_eq!(
            class_idx.get("Counter").map(String::as_str),
            Some("bt@pkg_a@counter")
        );

        // Test file in pkg_b should get pkg_b's Counter
        let test_file_b = pkg_b.join("test/counter_test.bt");
        fs::write(&test_file_b, "").unwrap();
        let (class_idx, _) = class_index_for_file(
            &test_file_b,
            &pkg_class_indexes,
            &fixture_index,
            &merged,
            &merged_super,
        );
        assert_eq!(
            class_idx.get("Counter").map(String::as_str),
            Some("bt@pkg_b@counter")
        );
    }

    #[test]
    fn test_class_index_for_file_fixture_classes_available() {
        let (_temp, dir) = temp_utf8_dir();

        let pkg_a = dir.join("pkg_a");
        fs::create_dir_all(pkg_a.join("test")).unwrap();
        fs::write(
            pkg_a.join("beamtalk.toml"),
            "[package]\nname = \"pkg_a\"\nversion = \"0.1.0\"\n",
        )
        .unwrap();

        let mut pkg_a_class_index: HashMap<String, String> = HashMap::new();
        pkg_a_class_index.insert("Counter".to_string(), "bt@pkg_a@counter".to_string());

        let mut pkg_class_indexes: PkgClassIndexes = HashMap::new();
        pkg_class_indexes.insert(canonical_path(&pkg_a), (pkg_a_class_index, HashMap::new()));

        let mut fixture_index: HashMap<String, String> = HashMap::new();
        fixture_index.insert("MockHelper".to_string(), "bt@mock_helper".to_string());

        let merged: HashMap<String, String> = HashMap::new();
        let merged_super: HashMap<String, String> = HashMap::new();

        let test_file = pkg_a.join("test/my_test.bt");
        fs::write(&test_file, "").unwrap();
        let (class_idx, _) = class_index_for_file(
            &test_file,
            &pkg_class_indexes,
            &fixture_index,
            &merged,
            &merged_super,
        );
        // Own class is accessible
        assert_eq!(
            class_idx.get("Counter").map(String::as_str),
            Some("bt@pkg_a@counter")
        );
        // Fixture class is also accessible
        assert_eq!(
            class_idx.get("MockHelper").map(String::as_str),
            Some("bt@mock_helper")
        );
    }

    // test_generate_eunit_wrapper_with_lifecycle no longer applies — EUnit wrappers are no longer generated.

    /// Inserting `"."` and the absolute CWD into `seen` without canonicalization would
    /// treat them as different entries, making a single-package run appear to have two
    /// packages and incorrectly triggering multi-package module-name prefixing.
    ///
    /// This test verifies that the canonicalization in `discovered_packages` deduplicates
    /// the relative `"."` and the same path expressed as an absolute path.
    /// This test enters a temp dir with `CwdGuard::enter` instead of
    /// relying on the cargo-provided CWD because another test in this file also
    /// mutates the process CWD. The `#[serial(cwd)]` annotation prevents the two
    /// from racing. On macOS, `/var` is a symlink to `/private/var`, so the temp
    /// dir's `current_dir()` path and `canonicalize(".")` can diverge unless both
    /// go through `canonical_path`.
    #[test]
    #[serial_test::serial(cwd)]
    fn test_canonical_dedup_relative_and_absolute_same_path() {
        let temp = tempfile::TempDir::new().unwrap();
        let _cwd_guard = beamtalk_workspace::test_cwd::CwdGuard::enter(temp.path());

        // Get the absolute CWD — on macOS this may be `/var/folders/…` (not
        // symlink-resolved) while `canonicalize(".")` returns `/private/var/…`.
        // Both must canonicalize to the same path so they deduplicate in `seen`
        // and don't incorrectly flip multi-package mode.
        let cwd_abs = Utf8PathBuf::from_path_buf(std::env::current_dir().unwrap()).unwrap();

        let a = canonical_path(Utf8Path::new("."));
        let b = canonical_path(&cwd_abs);

        assert_eq!(
            a, b,
            "'.' and the absolute CWD should canonicalize to the same path"
        );

        // Inserting both into a seen-set must yield exactly 1 entry.
        let mut seen: HashSet<Utf8PathBuf> = HashSet::new();
        seen.insert(a);
        seen.insert(b);
        assert_eq!(
            seen.len(),
            1,
            "relative '.' and absolute CWD must deduplicate in the seen-set"
        );
    }

    /// BT-4868: a test file is named from its path, `bt@{package}@test@{path}`,
    /// in single- and multi-package runs alike. Two packages each defining
    /// `SmokeTest` get distinct modules (no `.beam` collision), and nested
    /// directories are part of the name.
    #[test]
    fn test_file_module_name_is_path_based_in_package() {
        let (_temp, dir) = temp_utf8_dir();
        let pkg_a = dir.join("pkg_a");
        let pkg_b = dir.join("pkg_b");
        for (pkg, name) in [(&pkg_a, "pkg_a"), (&pkg_b, "pkg_b")] {
            fs::create_dir_all(pkg.join("test/http")).unwrap();
            fs::write(
                pkg.join("beamtalk.toml"),
                format!("[package]\nname = \"{name}\"\nversion = \"0.1.0\"\n"),
            )
            .unwrap();
        }
        let pkg_root_to_name: HashMap<Utf8PathBuf, String> = [
            (canonical_path(&pkg_a), "pkg_a".to_string()),
            (canonical_path(&pkg_b), "pkg_b".to_string()),
        ]
        .into_iter()
        .collect();

        for (file, expected) in [
            (pkg_a.join("test/smoke_test.bt"), "bt@pkg_a@test@smoke_test"),
            (pkg_b.join("test/smoke_test.bt"), "bt@pkg_b@test@smoke_test"),
            (
                pkg_a.join("test/http/ProtocolTest.bt"),
                "bt@pkg_a@test@http@protocol_test",
            ),
        ] {
            fs::write(&file, "").unwrap();
            assert_eq!(
                test_file_module_name(&file, &pkg_root_to_name).unwrap(),
                expected
            );
        }
        // A file under src/ is named as `beamtalk build` and the REPL name it.
        fs::create_dir_all(pkg_a.join("src")).unwrap();
        let in_src = pkg_a.join("src/foo_test.bt");
        fs::write(&in_src, "").unwrap();
        assert_eq!(
            test_file_module_name(&in_src, &pkg_root_to_name).unwrap(),
            "bt@pkg_a@foo_test"
        );
        // Same answer with one package in scope: no run-shape-dependent prefix.
        let single: HashMap<Utf8PathBuf, String> =
            [(canonical_path(&pkg_a), "pkg_a".to_string())].into();
        assert_eq!(
            test_file_module_name(&pkg_a.join("test/smoke_test.bt"), &single).unwrap(),
            "bt@pkg_a@test@smoke_test"
        );
    }

    /// A file outside any package, or outside its package's `test/`, is named
    /// from its stem; an invalid segment fails the run like `beamtalk build`.
    #[test]
    fn test_file_module_name_outside_test_dir_and_invalid_segments() {
        let (_temp, dir) = temp_utf8_dir();
        fs::create_dir_all(dir.join("test")).unwrap();
        fs::write(
            dir.join("beamtalk.toml"),
            "[package]\nname = \"my_pkg\"\nversion = \"0.1.0\"\n",
        )
        .unwrap();
        let pkgs: HashMap<Utf8PathBuf, String> =
            [(canonical_path(&dir), "my_pkg".to_string())].into();

        let loose = dir.join("scratch_test.bt");
        fs::write(&loose, "").unwrap();
        assert_eq!(
            test_file_module_name(&loose, &pkgs).unwrap(),
            "bt@scratch_test"
        );
        assert_eq!(
            test_file_module_name(&loose, &HashMap::new()).unwrap(),
            "bt@scratch_test"
        );

        let bad = dir.join("test/my-test.bt");
        fs::write(&bad, "").unwrap();
        let err = test_file_module_name(&bad, &pkgs).expect_err("hyphen is invalid");
        assert!(err.to_string().contains("my-test"), "{err}");
    }

    /// BT-4868: fixtures use the same naming rule as every other file, so a
    /// name `beamtalk build` rejects is rejected here too.
    #[test]
    fn test_fixture_module_name_uses_shared_rule() {
        assert_eq!(
            fixture_module_name(Utf8Path::new("fixtures/MyHelper.bt")).unwrap(),
            "bt@my_helper"
        );
        assert_eq!(
            fixture_module_name(Utf8Path::new("test/http1/fixtures/Helper.bt")).unwrap(),
            "bt@helper"
        );
        let err = fixture_module_name(Utf8Path::new("fixtures/my-helper.bt"))
            .expect_err("hyphen is not a valid module-name character");
        assert!(err.to_string().contains("my-helper"), "{err}");
    }

    /// BT-4868: what `beamtalk test` names a fixture (`fixture_module_name`) and
    /// what the shared rule names a file under `test/` (the REPL loader's path)
    /// agree, including for directory names the walker treats differently
    /// (`fixtures` is skipped, `Fixtures` is not) and an invalid directory
    /// below a fixtures directory.
    #[test]
    fn test_fixture_naming_agrees_with_shared_rule() {
        use beamtalk_core::semantic_analysis::{ModuleRootKind, module_name_for_path};

        for relative in [
            "fixtures/Helper.bt",
            "http1/fixtures/Helper.bt",
            "fixtures/sub-dir/Helper.bt",
        ] {
            assert_eq!(
                module_name_for_path(Utf8Path::new(relative), "web", ModuleRootKind::Test).unwrap(),
                fixture_module_name(Utf8Path::new(&format!("test/{relative}"))).unwrap(),
                "{relative}"
            );
        }
        // `Fixtures` is a test directory to the walker, so it gets a path name.
        assert_eq!(
            module_name_for_path(
                Utf8Path::new("Fixtures/Foo.bt"),
                "web",
                ModuleRootKind::Test
            )
            .unwrap(),
            "bt@web@test@fixtures@foo"
        );
        let (_temp, dir) = temp_utf8_dir();
        fs::create_dir_all(dir.join("fixtures")).unwrap();
        // On a case-insensitive filesystem (Windows, default macOS) `Fixtures`
        // is the directory just created, so the two spellings cannot coexist
        // and only the skipped-`fixtures` half of the check applies.
        let case_sensitive = !dir.join("Fixtures").exists();
        fs::write(dir.join("fixtures/a.bt"), "").unwrap();
        if case_sensitive {
            fs::create_dir_all(dir.join("Fixtures")).unwrap();
            fs::write(dir.join("Fixtures/b.bt"), "").unwrap();
        }
        let found = find_test_files(&dir).unwrap();
        if case_sensitive {
            assert!(
                found.iter().any(|f| f.ends_with("Fixtures/b.bt")),
                "{found:?}"
            );
        }
        assert!(
            !found.iter().any(|f| f.ends_with("fixtures/a.bt")),
            "{found:?}"
        );
    }

    /// BT-4350: two files in the *same* package declaring the same `TestCase`
    /// subclass must be rejected (the second would silently replace the
    /// first's class and its tests would never run), naming both files. Module
    /// names are path-based now (BT-4868), so the files get distinct modules and
    /// it is the class name that collides; the same class in another package,
    /// or a different class in the same package, is fine.
    #[test]
    fn test_duplicate_test_class_in_scope_is_rejected() {
        let (_temp, dir) = temp_utf8_dir();
        let file_a = dir.join("test/http1/protocol_test.bt");
        let file_b = dir.join("test/websocket/protocol_test.bt");
        for f in [&file_a, &file_b] {
            fs::create_dir_all(f.parent().unwrap()).unwrap();
            fs::write(
                f,
                "TestCase subclass: ProtocolTest\n  testOk => self assert: true\n",
            )
            .unwrap();
        }

        let (mut classes_a, _) = discover_test_classes(&file_a).unwrap();
        let (mut classes_b, _) = discover_test_classes(&file_b).unwrap();
        classes_a[0].module_name = "bt@web@test@http1@protocol_test".to_string();
        classes_b[0].module_name = "bt@web@test@websocket@protocol_test".to_string();

        // First file in scope: no collision.
        let mut compiled = Vec::new();
        check_duplicate_test_module(&compiled, &classes_a[0], &file_a, Some("web")).unwrap();
        compiled.push(CompiledTest {
            source_file: file_a.clone(),
            package: Some("web".to_string()),
            test_class: classes_a.into_iter().next().unwrap(),
        });

        // Second file, same class and package: error naming both files.
        let err = check_duplicate_test_module(&compiled, &classes_b[0], &file_b, Some("web"))
            .expect_err("duplicate test class must be rejected");
        let msg = err.to_string();
        assert!(msg.contains("Duplicate test class 'ProtocolTest'"), "{msg}");
        assert!(msg.contains(file_a.as_str()), "{msg}");
        assert!(msg.contains(file_b.as_str()), "{msg}");

        // The same class name in a different package is fine.
        check_duplicate_test_module(&compiled, &classes_b[0], &file_b, Some("other")).unwrap();

        // The same module name is rejected whatever the class (same file twice).
        let mut same_module = classes_b.remove(0);
        same_module.class_name = "OtherTest".to_string();
        same_module.module_name = compiled[0].test_class.module_name.clone();
        let err = check_duplicate_test_module(&compiled, &same_module, &file_b, Some("other"))
            .expect_err("duplicate module name must be rejected");
        let msg = err.to_string();
        assert!(msg.contains("Duplicate test module"), "{msg}");
        assert!(msg.contains("bt@web@test@http1@protocol_test"), "{msg}");
        assert!(msg.contains("Rename or move one of the files"), "{msg}");

        // A distinct class name in the same package is fine.
        let file_c = dir.join("test/http1/http1_protocol_test.bt");
        fs::write(
            &file_c,
            "TestCase subclass: HTTP1ProtocolTest\n  testOk => self assert: true\n",
        )
        .unwrap();
        let (mut classes_c, _) = discover_test_classes(&file_c).unwrap();
        classes_c[0].module_name = "bt@web@test@http1@http1_protocol_test".to_string();
        check_duplicate_test_module(&compiled, &classes_c[0], &file_c, Some("web")).unwrap();
    }

    /// BT-4334: test-file compilation must declare the same checker scope as
    /// `build`, or `test --warnings-as-errors` passes code the REPL live
    /// recheck rejects (DNU/Type suppressed under `ModuleOnly`).
    #[test]
    fn test_compile_scope_matches_build() {
        use beamtalk_core::semantic_analysis::KnowledgeScope;

        // A package file: project-complete knowledge, as `build` declares.
        let (_temp, dir) = temp_utf8_dir();
        fs::write(
            dir.join("beamtalk.toml"),
            "[package]\nname = \"my_pkg\"\nversion = \"0.1.0\"\n",
        )
        .unwrap();
        let src_dir = dir.join("test");
        fs::create_dir_all(&src_dir).unwrap();
        let file = src_dir.join("my_test.bt");
        fs::write(&file, "").unwrap();
        assert_eq!(
            test_compile_scope(&file).knowledge_scope,
            KnowledgeScope::ProjectComplete
        );

        // A manifest-less file keeps the conservative default.
        let (_temp, dir) = temp_utf8_dir();
        let file = dir.join("loose.bt");
        fs::write(&file, "").unwrap();
        assert_eq!(
            test_compile_scope(&file).knowledge_scope,
            KnowledgeScope::ModuleOnly
        );
    }
}
