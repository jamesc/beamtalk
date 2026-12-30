// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! `beamtalk check` — run the semantic checker over a package without emitting
//! bytecode.
//!
//! This command runs the same Pass 1 class/protocol/alias index construction and
//! the same per-file analysis as `beamtalk build`, so annotation/type errors
//! surface with identical diagnostics. It then lowers each file that passed, in
//! memory, for what only code generation refuses (BT-7410,
//! [`check_source`](crate::beam_compiler::check_source)). The files are checked on
//! every core and reported in their order. `stdlib/src` is checked as
//! `build-stdlib` compiles it. The command never writes `.core`/`.beam` files for
//! Beamtalk sources, never shows the findings of the post-codegen verifier, and
//! never produces OTP packaging artifacts (`.app` file, corpus files).
//!
//! Dependency resolution is shared with `build` (stale dependencies are
//! built for their metadata, exactly as a build would do), and the reused
//! environment setup creates the package's git-ignored `_build/` directory
//! (but, with no `beamtalk.toml`, no `build/` inside the checked directory). The
//! package's own `native/*.erl` is `erlc`-compiled first (BT-5342; no rebar3,
//! no network, no lockfile rewrite, failures are warnings), so its `-spec`s type FFI calls identically on a clean tree and after a
//! build; a passing check still does not guarantee `beamtalk build` succeeds.
//!
//! **DDD Context:** Compilation (CLI surface for the semantic checker).

use beamtalk_cli::env::Env;
use beamtalk_core::file_walker::collect_project_source_files;
use beamtalk_process::{errln, outln};
use beamtalk_project::package::{find_package_root, is_under_stdlib_src_dir, try_canonicalize};
use camino::{Utf8Path, Utf8PathBuf};
use miette::Result;
use std::collections::{HashMap, HashSet};
use std::path::PathBuf;
use tracing::{error, info, instrument};

use crate::beam_compiler::{CompileContext, ProvisionSink, diagnostics_are_errors};
use crate::commands::build::compile_loop::{
    CompileSession, SourceUnit, UnitCompiled, UnitSink, check_package_sources,
};
use crate::commands::build::{
    CachedAst, Pass2Inputs, build_class_index, collect_source_files_from_dir,
    compile_own_native_for_check, compute_file_module_pairs, find_source_files, lock_check_build,
    new_compile_context, pass2_inputs, prepare_options, resolve_and_validate_dependencies,
    setup_check_environment, setup_maybe_empty_build_environment, warn_if_otp_out_of_window,
};
use crate::commands::build_stdlib::stdlib_for_check;
use crate::commands::deps::toolchain::explain_manifest_error;

/// [`run_check`] with `--format json`: the human rendering still goes to
/// stderr and the exit code is unchanged, and stdout gets exactly one JSON
/// document (see `docs/cli-json-output.md`), also when the check fails.
pub fn run_check_json(
    env: &Env,
    path: &str,
    options: &beamtalk_core::CompilerOptions,
) -> Result<()> {
    crate::diagnostic::collect_begin();
    let result = run_check(env, path, options);
    let (diagnostics, facts) = crate::diagnostic::collect_finish();
    let report = check_report_json(
        &diagnostics,
        &facts,
        result.as_ref().err().map(ToString::to_string).as_deref(),
    );
    outln!("{report}");
    result
}

/// The `beamtalk check --format json` document: `success`, an `error` string
/// (`null` unless the check failed), the `diagnostics` array (the record
/// shape `build --format json` uses) and a `summary` of counts.
/// `files_checked` is `0` when the check stopped before analysing any file.
pub(crate) fn check_report_json(
    diagnostics: &[serde_json::Value],
    facts: &serde_json::Map<String, serde_json::Value>,
    error: Option<&str>,
) -> serde_json::Value {
    let count = |severity: &str| crate::commands::build::count_severity(diagnostics, severity);
    serde_json::json!({
        "success": error.is_none(),
        "error": error,
        "diagnostics": diagnostics,
        "summary": {
            "files_checked": facts
                .get("files_checked")
                .and_then(serde_json::Value::as_u64)
                .unwrap_or(0),
            "errors": count("error"),
            "warnings": count("warning"),
            "hints": count("hint"),
        },
    })
}

/// What `beamtalk check <path>` reads, and what it reports on.
struct CheckScope {
    /// The project whose sources, dependencies and settings the check uses.
    root: Utf8PathBuf,
    /// The part of `root` to report on; `None` for all its sources.
    part: Option<PackagePart>,
}

/// The files of a package that a check reports on.
struct PackagePart {
    /// The files, as [`try_canonicalize`] spells them.
    targets: HashSet<PathBuf>,
    /// The package's `test/` files, which are read too if a target is one of them.
    /// `build` compiles none, so they are not among the package's sources.
    test_files: Vec<Utf8PathBuf>,
}

/// The scope of a check of `path`.
///
/// For some of a package's files in `src/` and `test/`, the whole package is read
/// and only those files are reported on. Alone they do not know the package's
/// other classes, which hid mistakes in messages to these and gave wrong hints
/// (BT-7340). Everything else, such as a package root or a directory in no
/// package, is a project of its own.
///
/// # Errors
///
/// When the package's sources cannot be read.
fn check_scope(path: &str) -> Result<CheckScope> {
    let path = Utf8Path::new(path);
    Ok(package_part(path)?.unwrap_or_else(|| CheckScope {
        root: path.to_path_buf(),
        part: None,
    }))
}

/// [`check_scope`] if `path` holds only files in `src/` and `test/` of the package
/// around it. `None` too for a path that cannot be read, which the check reports.
fn package_part(path: &Utf8Path) -> Result<Option<CheckScope>> {
    let Some(package_root) = find_package_root(path.as_std_path()) else {
        return Ok(None);
    };
    if package_root == try_canonicalize(path.as_std_path()) {
        return Ok(None);
    }
    // Not a file of another project there, such as a fixture package in `test/`.
    let is_own = |file: &Utf8PathBuf| {
        find_package_root(file.as_std_path()).is_some_and(|holder| holder == package_root)
    };
    let Ok(mut files) = find_source_files(path) else {
        return Ok(None);
    };
    files.retain(is_own);
    if files.is_empty() {
        return Ok(None);
    }
    let targets = canonical(&files);
    // Spelled as the user did where that is possible, since diagnostics name the files so.
    let spelled = path
        .ancestors()
        .map(|dir| {
            if dir.as_str().is_empty() {
                Utf8Path::new(".")
            } else {
                dir
            }
        })
        .find(|dir| try_canonicalize(dir.as_std_path()) == package_root)
        .map(Utf8Path::to_path_buf);
    let Some(root) = spelled.or_else(|| Utf8PathBuf::from_path_buf(package_root.clone()).ok())
    else {
        return Ok(None);
    };
    let mut known = canonical(&collect_project_source_files(&root)?);
    let mut test_files = Vec::new();
    let test_dir = root.join("test");
    if !targets.is_subset(&known) && test_dir.is_dir() {
        test_files = collect_source_files_from_dir(&test_dir)?;
        test_files.retain(is_own);
        known.extend(canonical(&test_files));
    }
    Ok(targets.is_subset(&known).then_some(CheckScope {
        root,
        part: Some(PackagePart {
            targets,
            test_files,
        }),
    }))
}

fn canonical(files: &[Utf8PathBuf]) -> HashSet<PathBuf> {
    files
        .iter()
        .map(|f| try_canonicalize(f.as_std_path()))
        .collect()
}

/// The files of `files` that are no targets of the check and that the parser could not
/// read whole: a class may be missing from what the targets are checked against.
fn incomplete_files<'a>(
    files: &'a [Utf8PathBuf],
    targets: &HashSet<PathBuf>,
    asts: &HashMap<Utf8PathBuf, CachedAst>,
) -> Vec<&'a Utf8PathBuf> {
    files
        .iter()
        .filter(|file| {
            asts.get(*file).is_none_or(|ast| {
                ast.diagnostics
                    .iter()
                    .any(|d| d.severity == beamtalk_core::source_analysis::Severity::Error)
            }) && !targets.contains(&try_canonicalize(file.as_std_path()))
        })
        .collect()
}

/// Check Beamtalk source files for errors without emitting bytecode.
///
/// Runs Pass 1 indexing plus the full semantic-analysis diagnostic pipeline
/// over every discovered source file (always a fresh full check — no
/// incremental cache), prints each file's diagnostics exactly as `build`
/// would, and fails when any file contains error-severity diagnostics. A `path`
/// inside a package limits the files reported on, not those read (`check_scope`).
#[allow(clippy::too_many_lines)] // orchestration function mirroring `build`'s phases — split adds indirection, not clarity
#[instrument(skip_all, fields(path = %path))]
pub fn run_check(env: &Env, path: &str, options: &beamtalk_core::CompilerOptions) -> Result<()> {
    info!("Starting check");

    crate::commands::build_stamp::require_usable_toolchain()?;
    warn_if_otp_out_of_window();

    if let Some(lib_dir) = stdlib_source_dir(Utf8Path::new(path)) {
        return check_stdlib(&lib_dir, Utf8Path::new(path), options);
    }
    let CheckScope { root, part } = check_scope(path)?;
    let path = root.as_str();

    // `check` writes `_build/` (dependency builds, the class header and the
    // package's own native `.beam`s), so it serialises with `build`, `test`
    // and the rest under the project build lock for its whole run, as
    // `build` does (BT-5813: a `check` beside a `test`'s build raced it on
    // erlc's `.bea#` → `.beam` rename in `_build/dev/native/ebin`). Outside
    // a package the native step runs only under the lock, which is taken
    // when the project has `native/` or `_build/dev/native/ebin` (BT-5815).
    let project_lock = lock_check_build(env, path)?;

    // A package may have tests only; `check_scope` has found the files to check.
    let mut build_env = if part.is_some() {
        setup_maybe_empty_build_environment(path)
    } else {
        setup_check_environment(path)
    }
    .map_err(|e| explain_manifest_error(env, &crate::commands::build::project_root_of(path), e))?;
    if let Some(part) = &part {
        build_env.source_files.extend_from_slice(&part.test_files);
    }

    // Same `CompilerOptions` shaping as `build`, by the same function.
    let options = prepare_options(&build_env, path, options);
    let options = &options;

    let dep_ctx = resolve_and_validate_dependencies(env, &build_env, options)?;
    // Fresh Pass 1 (`force = true`) and no diagnostics-cache replay: check
    // is specified as an always-cold full gate, so it deliberately bypasses
    // the incremental machinery (`provenance_requires_rebuild`,
    // diagnostics-cache replay) - every file is analysed from scratch.
    let mut index = build_class_index(&build_env, &dep_ctx, options, true)?;

    // BT-5342: compile the package's own `native/*.erl` first, exactly as
    // `build` does after Pass 1, so its `-spec`s are visible to Pass 2 on a
    // clean tree. Without this the FFI type registry reads only already-built
    // artifacts and every call into the package's own native module is
    // inferred as Dynamic, making the result depend on whether `_build`
    // exists. Only `erlc` over `native/*.erl`, writing under `_build`: no
    // rebar3, no network, no `beamtalk.lock` rewrite, and failures are
    // warnings so every `.bt` file is still checked.
    if project_lock.run_native_step() {
        compile_own_native_for_check(&build_env, &dep_ctx, &index.class_module_index);
    }

    // Same Pass 2 inputs as `build`: project-known Erlang modules for the
    // `unresolved_ffi` check, plus the ADR 0075 FFI type registry (read from
    // the `.beam` files/caches, now including the package's own natives).
    let Pass2Inputs {
        options: mut pass2_options,
        stub_diagnostics,
        native_type_registry,
        ..
    } = pass2_inputs(&build_env, &dep_ctx, options)?;
    let mut cached_asts = std::mem::take(&mut index.cached_asts);
    if let Some(PackagePart { targets, .. }) = &part {
        let incomplete = incomplete_files(&build_env.source_files, targets, &cached_asts);
        if !incomplete.is_empty() {
            pass2_options.knowledge_scope =
                beamtalk_core::semantic_analysis::KnowledgeScope::Incomplete;
            for file in incomplete {
                errln!("note: '{file}' has errors, so some of its classes may be unknown here");
            }
        }
        build_env
            .source_files
            .retain(|file| targets.contains(&try_canonicalize(file.as_std_path())));
    }
    let options = &pass2_options;

    let file_module_pairs = compute_file_module_pairs(&build_env)?;
    let check_ctx = new_compile_context(&build_env, &index, native_type_registry);

    // A broken `stubs/` file yields error-severity diagnostics (stub files
    // are parsed too) — fail on those instead of merely counting them in
    // the summary as `build` does. A wrong stub silently skews FFI typing
    // for every file, so a checker gate must not exit 0 here.
    let stub_failed =
        diagnostics_are_errors(&stub_diagnostics, options, &check_ctx.diagnostics_overrides);
    if stub_failed {
        error!("Check failed for stub declarations");
    }
    // Seed with stubs/ diagnostics (skipped signatures, version drift),
    // as `build` does.
    let mut all_check_diags: Vec<beamtalk_core::source_analysis::Diagnostic> = stub_diagnostics;
    // BT-6135: the package's alias collisions, once, in the declaring file.
    // Unlike `build`, check carries on, so one run still reports every file.
    let alias_collisions = crate::beam_compiler::report_alias_collisions(&check_ctx, options);
    let alias_collisions_failed =
        diagnostics_are_errors(&alias_collisions, options, &check_ctx.diagnostics_overrides);
    if alias_collisions_failed {
        error!("Check failed for type alias errors");
    }
    all_check_diags.extend(alias_collisions);
    let failed_files = check_units(
        &CompileSession::new(options, &check_ctx),
        &file_module_pairs,
        &mut cached_asts,
        all_check_diags,
    )?;

    if stub_failed {
        miette::bail!("check failed: stub declarations contain errors");
    }
    if alias_collisions_failed && failed_files == 0 {
        miette::bail!("check failed: type alias errors");
    }
    check_verdict(failed_files, file_module_pairs.len())
}

/// Checks `units` and prints what it finds, with a summary that also counts the
/// diagnostics that were `reported` before. Answers how many files failed.
///
/// Unlike `build` (which stops at the first failing file), check analyses every
/// file so one run reports the whole error surface.
fn check_units(
    session: &CompileSession<'_, '_>,
    units: &[SourceUnit],
    cached_asts: &mut HashMap<Utf8PathBuf, CachedAst>,
    reported: Vec<beamtalk_core::source_analysis::Diagnostic>,
) -> Result<usize> {
    let CompileSession { options, ctx, .. } = *session;
    let mut sink = CheckSink {
        options,
        ctx,
        files_checked: 0,
        failed_files: 0,
        diagnostics: reported,
    };
    check_package_sources(session, units, cached_asts, &mut sink)?;
    let CheckSink {
        failed_files,
        mut diagnostics,
        ..
    } = sink;

    let repeated = ctx
        .provision_sink
        .flush(ctx.hierarchy.package.protocol_sources(), options);
    crate::diagnostic::remove_repeated_provisions(&mut diagnostics, &repeated);
    let diagnostics = crate::diagnostic::dedupe_provision_diagnostics(diagnostics);
    let summary = beamtalk_core::source_analysis::DiagnosticSummary::from_diagnostics(
        &diagnostics,
        units.len(),
    );

    // Print diagnostic summary at end of the check, matching `build`.
    if !options.suppress_warnings && !summary.is_empty() {
        errln!();
        errln!("{summary}");
    }
    Ok(failed_files)
}

/// The last line of a check of `files` files, of which `failed_files` failed.
fn check_verdict(failed_files: usize, files: usize) -> Result<()> {
    if failed_files > 0 {
        miette::bail!("check failed: {failed_files} of {files} file(s) contain errors");
    }
    errln!("Checked {files} file(s) — no errors");
    Ok(())
}

/// The `stdlib/src` directory that `path` is or lies in, spelled as the user did
/// where that is possible; `None` for a file of a package, wherever that is.
fn stdlib_source_dir(path: &Utf8Path) -> Option<Utf8PathBuf> {
    if !is_under_stdlib_src_dir(path.as_std_path())
        || find_package_root(path.as_std_path()).is_some()
    {
        return None;
    }
    let is_source_dir = |dir: &Utf8Path| {
        try_canonicalize(dir.as_std_path()).ends_with(std::path::Path::new("stdlib/src"))
    };
    let canonical = Utf8PathBuf::from_path_buf(try_canonicalize(path.as_std_path())).ok()?;
    path.ancestors()
        .map(|dir| if dir == "" { Utf8Path::new(".") } else { dir })
        .chain(canonical.ancestors())
        .find(|dir| is_source_dir(dir))
        .map(Utf8Path::to_path_buf)
}

/// [`run_check`] for the standard library or the part of it at `path`. Its
/// sources are in no package and declare the classes that others may not, so
/// they are checked with what `build-stdlib` compiles them with.
fn check_stdlib(
    lib_dir: &Utf8Path,
    path: &Utf8Path,
    options: &beamtalk_core::CompilerOptions,
) -> Result<()> {
    let (mut units, compile) = stdlib_for_check(lib_dir, options.warnings_as_errors)?;
    let part = try_canonicalize(path.as_std_path());
    units.retain(|(file, ..)| try_canonicalize(file.as_std_path()).starts_with(&part));
    if units.is_empty() {
        miette::bail!("No .bt source files found in '{path}'");
    }
    let options = beamtalk_core::CompilerOptions {
        suppress_warnings: options.suppress_warnings,
        ..compile.options
    };
    let ctx = CompileContext {
        provision_sink: ProvisionSink::collecting(),
        ..compile.ctx
    };
    let session = CompileSession {
        bindings: Some(&compile.bindings),
        ..CompileSession::new(&options, &ctx)
    };
    let failed_files = check_units(&session, &units, &mut HashMap::new(), Vec::new())?;
    check_verdict(failed_files, units.len())
}

/// `check`'s policy for the shared compile loop: analyse every file, never
/// stopping at one that fails, and count what failed.
struct CheckSink<'a, 'c> {
    options: &'a beamtalk_core::CompilerOptions,
    ctx: &'a CompileContext<'c>,
    files_checked: usize,
    failed_files: usize,
    /// The stub and alias diagnostics the run was seeded with, then every
    /// file's.
    diagnostics: Vec<beamtalk_core::source_analysis::Diagnostic>,
}

impl<'u> UnitSink<'u> for CheckSink<'_, '_> {
    fn finished(&mut self, unit: &'u SourceUnit, outcome: Result<UnitCompiled>) -> Result<()> {
        let file = &unit.0;
        let file_diags = match outcome {
            Ok(compiled) => compiled.diagnostics,
            Err(e) => {
                // I/O failure (parse problems are diagnostics, not
                // errors): record the file as failed and keep checking
                // the rest, so one unreadable file doesn't hide the
                // whole package's error surface. The provision sink
                // flushes at the end of the loop regardless.
                error!("Failed to check '{file}': {e:#}");
                self.failed_files += 1;
                return Ok(());
            }
        };
        self.files_checked += 1;
        crate::diagnostic::collect_fact("files_checked", self.files_checked.into());
        if diagnostics_are_errors(&file_diags, self.options, &self.ctx.diagnostics_overrides) {
            error!("Check failed for '{file}'");
            self.failed_files += 1;
        }
        self.diagnostics.extend(file_diags);
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::commands::test_support::flat_report;
    use tempfile::TempDir;

    fn test_project_with(filename: &str, content: &str) -> (TempDir, Utf8PathBuf) {
        let temp = TempDir::new().unwrap();
        let project = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
        let src = project.join("src");
        std::fs::create_dir_all(&src).unwrap();
        std::fs::write(src.join(filename), content).unwrap();
        (temp, project)
    }

    /// Files with the given extensions anywhere under `dir`, via the shared
    /// [`beamtalk_core::file_walker::FileWalker`] (recursive, ignores no
    /// paths — build outputs under ignored `_build/` must be visible too).
    fn files_with_extensions(dir: &Utf8Path, extensions: &[&str]) -> Vec<Utf8PathBuf> {
        beamtalk_core::file_walker::FileWalker::new()
            .extensions(extensions)
            .walk(dir)
            .unwrap()
    }

    /// BT-6555: checking a manifest-less source directory (e.g. `stdlib/src`)
    /// must not create a `build/` directory inside it.
    #[test]
    fn check_without_manifest_leaves_source_dir_untouched() {
        let env = &beamtalk_cli::env::Env::from_process();
        let temp = TempDir::new().unwrap();
        let dir = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
        std::fs::write(dir.join("main.bt"), "main := [42].").unwrap();

        run_check(
            env,
            dir.as_str(),
            &beamtalk_core::CompilerOptions::default(),
        )
        .expect("check should succeed on valid sources");

        let mut entries: Vec<String> = std::fs::read_dir(&dir)
            .unwrap()
            .map(|e| e.unwrap().file_name().to_string_lossy().into_owned())
            .collect();
        entries.sort();
        assert_eq!(
            entries,
            vec!["main.bt"],
            "check must not write into the source dir"
        );
    }

    #[test]
    fn check_valid_project_succeeds_without_emitting_bytecode() {
        let env = &beamtalk_cli::env::Env::from_process();
        let (_temp, project) = test_project_with("main.bt", "main := [42].");

        run_check(
            env,
            project.as_str(),
            &beamtalk_core::CompilerOptions::default(),
        )
        .expect("check should succeed on valid sources");

        // No bytecode artifacts (`.core`/`.beam`) anywhere under the project.
        let emitted = files_with_extensions(&project, &["core", "beam"]);
        assert!(
            emitted.is_empty(),
            "check must not emit bytecode, found: {emitted:?}"
        );
    }

    #[test]
    fn check_syntax_error_fails_like_build() {
        let env = &beamtalk_cli::env::Env::from_process();
        let (_temp, project) = test_project_with("main.bt", "test := [1 + ].");

        let err = run_check(
            env,
            project.as_str(),
            &beamtalk_core::CompilerOptions::default(),
        )
        .expect_err("check should fail on syntax error");
        assert!(
            flat_report(&err).contains("check failed"),
            "unexpected error: {err:?}"
        );

        // Build's analysis fails on the same fixture (before any BEAM stage,
        // so no escript is needed).
        let options = beamtalk_core::CompilerOptions::default();
        let result = crate::beam_compiler::compile_source(
            &project.join("src").join("main.bt"),
            "main",
            &project.join("main.core"),
            &options,
        );
        assert!(
            result.is_err(),
            "build analysis should fail on the same fixture"
        );
    }

    #[test]
    fn check_type_error_fails_like_build() {
        let env = &beamtalk_cli::env::Env::from_process();
        // Undefined variable: an error-severity checker diagnostic, not a
        // parse error.
        let (_temp, project) = test_project_with("main.bt", "main := [nosuchvar].");

        let err = run_check(
            env,
            project.as_str(),
            &beamtalk_core::CompilerOptions::default(),
        )
        .expect_err("check should fail on type error");
        assert!(
            flat_report(&err).contains("check failed"),
            "unexpected error: {err:?}"
        );

        let options = beamtalk_core::CompilerOptions::default();
        let result = crate::beam_compiler::compile_source(
            &project.join("src").join("main.bt"),
            "main",
            &project.join("main.core"),
            &options,
        );
        assert!(
            result.is_err(),
            "build analysis should fail on the same fixture"
        );
    }

    /// BT-7410: a field write in a block of a `TestCase` is refused by code
    /// generation only, so a check that stops after the analysis passes a file
    /// that `beamtalk test` doesn't compile.
    #[test]
    #[serial_test::serial(diagnostic_collector)]
    fn check_reports_what_only_code_generation_refuses() {
        let env = &beamtalk_cli::env::Env::from_process();
        let (_temp, project) = test_project_with("main.bt", "Object subclass: Main\n");
        let test_dir = project.join("test");
        std::fs::create_dir_all(&test_dir).unwrap();
        let file = test_dir.join("sum_test.bt");
        let source = |body: &str| {
            format!("TestCase subclass: SumTest\n  field: n = 0\n\n  testSum =>\n{body}")
        };
        std::fs::write(
            &file,
            source("    #(1, 2) select: [:x | self.n := self.n + x. true]\n"),
        )
        .unwrap();

        crate::diagnostic::collect_begin();
        let result = run_check(
            env,
            file.as_str(),
            &beamtalk_core::CompilerOptions::default(),
        );
        let (diagnostics, _) = crate::diagnostic::collect_finish();
        let report = flat_report(&result.expect_err("the check must fail"));
        assert!(report.contains("check failed"), "{report}");
        let shown = format!("{diagnostics:?}");
        assert!(
            shown.contains("Cannot assign to field `n` inside this block"),
            "{shown}"
        );
        assert!(!project.join("build").exists());

        std::fs::write(
            &file,
            source(
                "    n := self.n\n    #(1, 2) do: [:x | n := n + x]\n    self.n := n\n    \
                 self assert: self.n equals: 3\n",
            ),
        )
        .unwrap();
        run_check(
            env,
            file.as_str(),
            &beamtalk_core::CompilerOptions::default(),
        )
        .expect("the fix that the message shows must pass");
    }

    #[test]
    fn check_manifest_package_exercises_pass1_cached_asts() {
        let env = &beamtalk_cli::env::Env::from_process();
        // A manifest-backed two-file package: Pass 1 runs (unlike
        // manifest-less checks) and feeds cached ASTs plus cross-file
        // `ClassInfo` into every file's analysis, so the inherited
        // `getValue` send resolves instead of reporting DNU.
        let temp = TempDir::new().unwrap();
        let project = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
        let src = project.join("src");
        std::fs::create_dir_all(&src).unwrap();
        std::fs::write(
            project.join("beamtalk.toml"),
            "[package]\nname = \"my_app\"\nversion = \"0.1.0\"\n",
        )
        .unwrap();
        std::fs::write(
            src.join("counter.bt"),
            "Actor subclass: Counter\n  state: count = 0\n  getValue => self.count\n  increment => self.count := self.count + 1\n",
        )
        .unwrap();
        std::fs::write(
            src.join("inheriting_counter.bt"),
            "Counter subclass: InheritingCounter\n  getDoubled => self getValue * 2\n",
        )
        .unwrap();

        run_check(
            env,
            project.as_str(),
            &beamtalk_core::CompilerOptions::default(),
        )
        .expect("check should succeed with cross-file knowledge");

        let emitted = files_with_extensions(&project, &["core", "beam"]);
        assert!(
            emitted.is_empty(),
            "check must not emit bytecode, found: {emitted:?}"
        );
    }

    /// BT-7410: the files are checked at once, and reported in their order.
    #[test]
    #[serial_test::serial(diagnostic_collector)]
    fn check_reports_files_in_their_order() {
        let temp = TempDir::new().unwrap();
        let project = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
        let src = project.join("src");
        std::fs::create_dir_all(&src).unwrap();
        let name = |i: usize| format!("in_order{i:02}.bt");
        for i in 0..40 {
            // The first files are the longest.
            let filler = "  // Another line.\n".repeat(20 * (40 - i));
            let source = format!(
                "Object subclass: InOrder{i:02}\n{filler}  bad: x => x foo ifNotNil: [:a :b | a]\n"
            );
            std::fs::write(src.join(name(i)), source).unwrap();
        }
        let (result, diagnostics) = check_diagnostics(&project);
        let report = flat_report(&result.expect_err("every file is refused"));
        assert!(report.contains("40 of 40 file(s)"), "{report}");
        let files: Vec<String> = diagnostics
            .iter()
            .filter(|d| d["severity"] == "error")
            .filter_map(|d| Utf8Path::new(d["file"].as_str()?).file_name())
            .filter(|file| file.starts_with("in_order"))
            .map(str::to_string)
            .collect();
        assert_eq!(files, (0..40).map(name).collect::<Vec<_>>());
    }

    /// The error about `ifNotNil:`, which only code generation refuses, in the
    /// one file that has it: `(file, line)`.
    fn if_not_nil_errors(diagnostics: &[serde_json::Value], file: &str) -> Vec<(String, u64)> {
        diagnostics
            .iter()
            .filter(|d| {
                d["message"]
                    .as_str()
                    .is_some_and(|m| m.contains("ifNotNil: block must take"))
            })
            .filter_map(|d| Some((d["file"].as_str()?.to_string(), d["line"].as_u64()?)))
            .filter(|(path, _)| path.ends_with(file) || path.contains("near_walk"))
            .collect()
    }

    /// The first lines keep the protocol's offsets from being those of a class file.
    const NEAR_WALKER: &str = "// A protocol, with a comment in front of it so that\n\
         // the offsets in this file are other ones.\n\
         Protocol define: NearWalker\n  \
         things -> Object\n\n  \
         size -> Object =>\n    \
         self things ifNotNil: [:a :b | a]\n";
    const NEAR_WALK: &str =
        "Object subclass: NearWalk\n  uses: NearWalker\n\n  things -> Object => 3\n";

    /// BT-7410: a mistake in a method that a protocol provides is in the protocol's
    /// file, once, however many classes use it.
    #[test]
    #[serial_test::serial(diagnostic_collector)]
    fn check_shows_a_refusal_in_the_file_of_the_protocol() {
        let (_temp, project) = test_project_with("near_walker.bt", NEAR_WALKER);
        std::fs::write(
            project.join("beamtalk.toml"),
            "[package]\nname = \"near\"\nversion = \"0.1.0\"\n",
        )
        .unwrap();
        let src = project.join("src");
        std::fs::write(src.join("near_walk.bt"), NEAR_WALK).unwrap();
        std::fs::write(
            src.join("near_walk_actor.bt"),
            NEAR_WALK.replace("Object subclass: NearWalk", "Actor subclass: NearWalkActor"),
        )
        .unwrap();
        let (result, diagnostics) = check_diagnostics(&project);
        result.expect_err("the check must fail");
        let errors = if_not_nil_errors(&diagnostics, "near_walker.bt");
        assert_eq!(errors.len(), 1, "{errors:?}");
        assert!(errors[0].0.ends_with("near_walker.bt"), "{errors:?}");
        assert_eq!(errors[0].1, 7, "{errors:?}");
    }

    /// The same for a protocol of a dependency.
    #[test]
    #[serial_test::serial(diagnostic_collector)]
    fn check_shows_a_refusal_in_the_file_of_a_dependency_protocol() {
        let temp = TempDir::new().unwrap();
        let consumer = consumer_with_dependency(
            &temp,
            &[("near_walker.bt", NEAR_WALKER)],
            &[("near_walk.bt", NEAR_WALK)],
        );
        let (result, diagnostics) = check_diagnostics(&consumer);
        result.expect_err("the check must fail");
        let errors = if_not_nil_errors(&diagnostics, "near_walker.bt");
        assert_eq!(errors.len(), 1, "{errors:?}");
        assert!(errors[0].0.ends_with("near_walker.bt"), "{errors:?}");
        assert_eq!(errors[0].1, 7, "{errors:?}");
    }

    /// BT-7410: two aliases with one Erlang type are refused at the later use, in the
    /// file of the method that has it. The protocol and the class name a type at
    /// the same offset of their files, so the offset alone doesn't tell which.
    #[test]
    #[serial_test::serial(diagnostic_collector)]
    fn check_shows_an_alias_refusal_in_the_file_of_the_signature() {
        // The place of the second alias: the class's own method, or the protocol's.
        for (own, provided, wanted) in [
            ("Sig_thing", "Integer | Symbol", "sig_walk.bt"),
            ("Integer | Symbol", "Sig_thing", "sig_walker.bt"),
        ] {
            let class_head = "Value subclass: SigWalk\n  uses: SigWalker\n\n  \
                 first -> SigThing => 1\n  own -> ";
            let protocol_head = "Protocol define: SigWalker\n  provided -> ";
            let padding = class_head.len() - protocol_head.len() - "// \n".len();
            let (_temp, project) =
                test_project_with("sig_walk.bt", &format!("{class_head}{own} => 2\n"));
            let src = project.join("src");
            for (name, text) in [
                ("one.bt", "type SigThing = Integer\n".to_string()),
                ("two.bt", "type Sig_thing = Integer\n".to_string()),
                (
                    "sig_walker.bt",
                    format!(
                        "// {}\n{protocol_head}{provided} => 3\n",
                        "-".repeat(padding)
                    ),
                ),
            ] {
                std::fs::write(src.join(name), text).unwrap();
            }
            std::fs::write(
                project.join("beamtalk.toml"),
                "[package]\nname = \"sig\"\nversion = \"0.1.0\"\n",
            )
            .unwrap();
            let (result, diagnostics) = check_diagnostics(&project);
            result.expect_err("the check must fail");
            let files: Vec<&str> = diagnostics
                .iter()
                .filter(|d| {
                    d["message"]
                        .as_str()
                        .is_some_and(|m| m.contains("map to the same Erlang type name"))
                })
                .filter_map(|d| Utf8Path::new(d["file"].as_str()?).file_name())
                .collect();
            assert_eq!(files, [wanted], "{diagnostics:?}");
        }
    }

    /// BT-7410: the standard library passes its own check, whole and one file of it.
    #[test]
    fn check_passes_on_the_standard_library() {
        let env = &beamtalk_cli::env::Env::from_process();
        let lib = Utf8PathBuf::from_path_buf(beamtalk_workspace::cargo_workspace_root!())
            .unwrap()
            .join("stdlib/src");
        for path in [lib.join("object.bt"), lib] {
            run_check(
                env,
                path.as_str(),
                &beamtalk_core::CompilerOptions {
                    warnings_as_errors: true,
                    ..Default::default()
                },
            )
            .unwrap_or_else(|error| panic!("{path}: {}", flat_report(&error)));
        }
    }

    #[test]
    fn check_hint_does_not_fail() {
        let env = &beamtalk_cli::env::Env::from_process();
        // A DNU hint is not error-severity: check reports it but succeeds,
        // exactly like `build` without `--warnings-as-errors`.
        let (_temp, project) = test_project_with("main.bt", "\"hello\" frobnicate");

        run_check(
            env,
            project.as_str(),
            &beamtalk_core::CompilerOptions::default(),
        )
        .expect("check should succeed on hint-only diagnostics");
    }

    #[test]
    fn check_reports_every_failing_file() {
        let env = &beamtalk_cli::env::Env::from_process();
        // Unlike `build` (which stops at the first failing file), one check
        // run reports the whole error surface: both bad files are counted.
        let temp = TempDir::new().unwrap();
        let project = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
        let src = project.join("src");
        std::fs::create_dir_all(&src).unwrap();
        std::fs::write(src.join("bad1.bt"), "test := [1 + ].").unwrap();
        std::fs::write(src.join("bad2.bt"), "main := [nosuchvar].").unwrap();

        let err = run_check(
            env,
            project.as_str(),
            &beamtalk_core::CompilerOptions::default(),
        )
        .expect_err("check should fail");
        assert!(
            flat_report(&err).contains("2 of 2 file(s) contain errors"),
            "unexpected error: {err:?}"
        );

        // `build` fails on the same package too (at the first bad file, so
        // no escript is needed).
        let result = crate::commands::build::build(
            env,
            project.as_str(),
            &beamtalk_core::CompilerOptions::default(),
            true,
        );
        assert!(result.is_err(), "build should fail on the same package");
    }

    #[test]
    fn check_single_file_path() {
        let env = &beamtalk_cli::env::Env::from_process();
        // `beamtalk check path/to/file.bt` checks just that file.
        let temp = TempDir::new().unwrap();
        let project = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
        let src = project.join("src");
        std::fs::create_dir_all(&src).unwrap();
        let file = src.join("main.bt");
        std::fs::write(&file, "main := [42].").unwrap();

        run_check(
            env,
            file.as_str(),
            &beamtalk_core::CompilerOptions::default(),
        )
        .expect("check should succeed on a valid single file");

        let emitted = files_with_extensions(&project, &["core", "beam"]);
        assert!(
            emitted.is_empty(),
            "check must not emit bytecode, found: {emitted:?}"
        );
    }

    #[test]
    fn check_broken_stub_file_fails() {
        let env = &beamtalk_cli::env::Env::from_process();
        // A syntax-broken `stubs/` file yields error-severity diagnostics:
        // check must fail rather than exit 0 with errors in its summary.
        let temp = TempDir::new().unwrap();
        let project = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
        let src = project.join("src");
        std::fs::create_dir_all(&src).unwrap();
        std::fs::create_dir_all(project.join("stubs")).unwrap();
        std::fs::write(
            project.join("beamtalk.toml"),
            "[package]\nname = \"my_app\"\nversion = \"0.1.0\"\n",
        )
        .unwrap();
        std::fs::write(src.join("main.bt"), "main := [42].").unwrap();
        std::fs::write(
            project.join("stubs").join("lists.bt"),
            "class Foo { @@@@invalid syntax }",
        )
        .unwrap();

        let err = run_check(
            env,
            project.as_str(),
            &beamtalk_core::CompilerOptions::default(),
        )
        .expect_err("check should fail on broken stub");
        assert!(
            flat_report(&err).contains("stub declarations contain errors"),
            "unexpected error: {err:?}"
        );
    }

    // ── Dependency guard (ADR 0070 WS3, BT-4608) ──────────────────────────
    //
    // A consumer package with a path dependency. `[diagnostics]` escalates
    // `dnu` and `type` to errors so whether `check` passes shows whether the
    // dependency guard lifted. ADR 0152 removed cross-file extension methods,
    // so a dependency contributes classes only.

    /// A sealed producer class with a class method, and no
    /// `validateHeader:value:` (the BT-4526 repro shape).
    const PRODUCER_CODEC: &str =
        "sealed Object subclass: Codec\n  class encode: x :: Integer -> Integer => x\n";

    /// `deps::test_support::consumer_with_fresh_path_dependency` with `dnu` and `type`
    /// escalated to errors, so `check` fails exactly when one is reported.
    fn consumer_with_dependency(
        temp: &TempDir,
        producer_files: &[(&str, &str)],
        consumer_files: &[(&str, &str)],
    ) -> Utf8PathBuf {
        let root = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
        crate::commands::deps::test_support::consumer_with_fresh_path_dependency(
            &root,
            producer_files,
            "[diagnostics]\ndnu = \"error\"\ntype = \"error\"\n",
            consumer_files,
        )
    }

    /// `check`, with its diagnostics gathered as JSON records. Other tests in
    /// this binary may record into the collector too, so callers filter on a
    /// name only they use.
    fn check_diagnostics(project: &Utf8Path) -> (Result<()>, Vec<serde_json::Value>) {
        let env = &beamtalk_cli::env::Env::from_process();
        crate::diagnostic::collect_begin();
        let result = run_check(
            env,
            project.as_str(),
            &beamtalk_core::CompilerOptions::default(),
        );
        let (diagnostics, _) = crate::diagnostic::collect_finish();
        (result, diagnostics)
    }

    /// BT-6135: a project alias clashing with a dependency's is reported once,
    /// on the project's declaration, naming the dependency's file — never on
    /// the dependency's file.
    #[test]
    #[serial_test::serial(diagnostic_collector)]
    fn alias_clash_with_a_dependency_is_reported_once_on_the_project_file() {
        let temp = TempDir::new().unwrap();
        let consumer = consumer_with_dependency(
            &temp,
            &[("types.bt", "type ClashWithDep = String\n")],
            &[
                (
                    "app.bt",
                    "// the project's alias\n\ntype ClashWithDep = Integer\n",
                ),
                ("plain.bt", "Object subclass: Plain\n  foo => 1\n"),
            ],
        );
        let (result, diagnostics) = check_diagnostics(&consumer);
        let err = result.expect_err("a collision fails the check");
        assert!(flat_report(&err).contains("type alias errors"), "{err:?}");
        let clashes: Vec<_> = diagnostics
            .iter()
            .filter(|d| {
                d["message"]
                    .as_str()
                    .is_some_and(|m| m.contains("ClashWithDep"))
            })
            .collect();
        assert_eq!(clashes.len(), 1, "{diagnostics:?}");
        assert!(clashes[0]["file"].as_str().unwrap().ends_with("app.bt"));
        assert_eq!(clashes[0]["line"], 3, "on the project's own declaration");
        assert!(
            clashes[0]["message"].as_str().unwrap().contains("types.bt"),
            "names the dependency's file: {:?}",
            clashes[0]
        );
    }

    /// A project alias named like a stdlib alias is not a collision in `check`
    /// or `build`: the baked stdlib aliases are an implicit fallback that a
    /// package's own alias silently wins over (ADR 0108 / BT-4039).
    #[test]
    #[serial_test::serial(diagnostic_collector)]
    fn alias_named_like_a_stdlib_alias_is_not_a_collision_in_check() {
        let (_temp, project) = test_project_with("app.bt", "type Timeout = Integer\n");
        let (result, diagnostics) = check_diagnostics(&project);
        result.expect("shadowing a stdlib alias is allowed");
        assert!(
            !diagnostics.iter().any(|d| d["message"]
                .as_str()
                .is_some_and(|m| m.contains("Timeout") && m.contains("collides"))),
            "{diagnostics:?}"
        );
    }

    /// BT-7340: a path inside a package knows the package's other classes, and is
    /// the only part of it that is reported on.
    #[test]
    #[serial_test::serial(diagnostic_collector)]
    fn part_of_a_package_is_checked_with_all_its_classes() {
        let temp = TempDir::new().unwrap();
        let project = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
        let write = |file: &str, text: &str| {
            let file = project.join(file);
            std::fs::create_dir_all(file.parent().unwrap()).unwrap();
            std::fs::write(file, text).unwrap();
        };
        write(
            "beamtalk.toml",
            "[package]\nname = \"parts\"\nversion = \"0.1.0\"\n",
        );
        write(
            "src/part_base.bt",
            "Object subclass: PartBase\n  class make => 1\n  one => 1\n",
        );
        write(
            "src/sub/part_user.bt",
            "Object subclass: PartUser\n  a => PartBase make\n  b => PartBase partTypo\n",
        );
        write(
            "src/part_other.bt",
            "PartBase subclass: PartOther\n  c => self one\n  d => self partWrong\n",
        );
        write(
            "test/fixtures/part_fixture.bt",
            "PartBase subclass: PartFixture\n  class build => 1\n",
        );
        write(
            "test/part_test.bt",
            "TestCase subclass: PartTest\n  testA => PartBase make\n  testB => PartFixture build\n  testC => PartFixture partTestTypo\n  each: k :: Class => k make\n",
        );
        // The selectors reported as not understood, whose names only this test uses.
        let reported = |path: &str| {
            let (result, diagnostics) = check_diagnostics(&project.join(path));
            result.unwrap_or_else(|e| panic!("{path}: {e:?}"));
            let texts: Vec<_> = diagnostics
                .iter()
                .filter_map(|d| d["message"].as_str())
                .collect();
            [
                "'make'",
                "'one'",
                "'build'",
                "partTypo",
                "partWrong",
                "partTestTypo",
            ]
            .into_iter()
            .filter(|name| texts.iter().any(|t| t.contains(name)))
            .collect::<Vec<_>>()
        };
        assert_eq!(reported("src"), ["partTypo", "partWrong"]);
        assert_eq!(reported("src/sub"), ["partTypo"]);
        assert_eq!(reported("src/sub/part_user.bt"), ["partTypo"]);
        assert_eq!(reported("src/part_other.bt"), ["partWrong"]);
        assert_eq!(reported("test"), ["partTestTypo"]);
        assert_eq!(reported("test/part_test.bt"), ["partTestTypo"]);
        assert!(
            !project.join("src/build").exists() && !project.join("src/_build").exists(),
            "nothing is written into the source directory"
        );
    }

    /// What is in neither `src/` nor `test/` of a package is checked as before.
    #[test]
    fn only_a_part_of_a_package_is_checked_with_the_package() {
        let (_temp, project) = test_project_with("main.bt", "Object subclass: Main\n");
        for file in ["test/main_test.bt", "bench/a.bt", "test/other/src/b.bt"] {
            let file = project.join(file);
            std::fs::create_dir_all(file.parent().unwrap()).unwrap();
            std::fs::write(file, "").unwrap();
        }
        let is_part = |path: &str| {
            let scope = check_scope(project.join(path).as_str()).unwrap();
            scope.root == project && scope.part.is_some()
        };
        assert!(!is_part("src"), "in no package");
        let manifest = "[package]\nname = \"main\"\nversion = \"0.1.0\"\n";
        std::fs::write(project.join("beamtalk.toml"), manifest).unwrap();
        std::fs::write(project.join("test/other/beamtalk.toml"), manifest).unwrap();
        for path in ["src", "src/main.bt", "test", "test/main_test.bt"] {
            assert!(is_part(path), "{path}");
        }
        for path in ["", "bench", "test/other", "test/other/src/b.bt", "gone"] {
            assert!(!is_part(path), "{path}");
        }
    }

    /// The parser may drop a class of a file with errors, so a name nobody declares may
    /// be declared there: it is reported only if every other file could be read whole.
    #[test]
    #[serial_test::serial(diagnostic_collector)]
    fn a_broken_file_that_was_not_named_does_not_make_classes_unknown() {
        let (_temp, project) = test_project_with(
            "asks.bt",
            "Object subclass: Asks\n  go => PartUnknown new\n",
        );
        std::fs::write(
            project.join("beamtalk.toml"),
            "[package]\nname = \"asks\"\nversion = \"0.1.0\"\n",
        )
        .unwrap();
        let is_reported = |other: &str| {
            std::fs::write(project.join("src/other.bt"), other).unwrap();
            let (result, diagnostics) = check_diagnostics(&project.join("src/asks.bt"));
            result.unwrap_or_else(|e| panic!("{e:?}"));
            diagnostics.iter().any(|d| {
                d["message"]
                    .as_str()
                    .is_some_and(|m| m.contains("PartUnknown"))
            })
        };
        assert!(is_reported("Object subclass: Other\n"));
        assert!(!is_reported("Collection(E subclass: PartUnknown\n"));
    }

    #[test]
    fn missing_selector_is_reported_in_a_package_with_dependencies() {
        let env = &beamtalk_cli::env::Env::from_process();
        // Before WS3 the guard kept every receiver `Open` in a package with
        // dependencies, so this passed.
        let temp = TempDir::new().unwrap();
        let consumer = consumer_with_dependency(
            &temp,
            &[("codec.bt", PRODUCER_CODEC)],
            &[("main.bt", "Object subclass: Main\n  run => 42 whisper\n")],
        );
        let err = run_check(
            env,
            consumer.as_str(),
            &beamtalk_core::CompilerOptions::default(),
        )
        .expect_err("an undefined selector must be reported as does-not-understand");
        assert!(flat_report(&err).contains("check failed"), "{err:?}");
    }

    #[test]
    fn removed_class_side_selector_on_dependency_class_is_reported() {
        let env = &beamtalk_cli::env::Env::from_process();
        // The BT-4526 repro: `HPACK validateHeader:value:` after the
        // dependency removed it.
        let temp = TempDir::new().unwrap();
        let consumer = consumer_with_dependency(
            &temp,
            &[("codec.bt", PRODUCER_CODEC)],
            &[(
                "main.bt",
                "Object subclass: Main\n  run => Codec validateHeader: 1 value: 2\n",
            )],
        );
        run_check(
            env,
            consumer.as_str(),
            &beamtalk_core::CompilerOptions::default(),
        )
        .expect_err("the removed class method must be reported");
    }
}
