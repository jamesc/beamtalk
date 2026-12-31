// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! `BUnit` / `EUnit` execution and output parsing for `beamtalk test`.
//!
//! **DDD Context:** CLI / Test System
//!
//! Phase 3 of the test pipeline: launches the BEAM test runner for the
//! compiled `BUnit` modules and the native `EUnit` modules, then parses the
//! runner's JSON / `EUnit` output into result structs that the reporting phase
//! in the parent module renders. Moved out of `commands/test.rs` (BT-4700);
//! behaviour is unchanged.

use super::failure::{Failure, paint_log};
use super::monitor::{self, NativeModule, Reporting, RunLog, RunnerResult};
use super::{TestPipeline, util};
use crate::commands::repl::color::Painter;
use beamtalk_cli::env::Env;
use beamtalk_codegen::core_erlang::escape_atom_chars;
use beamtalk_process::{errln, styled::Styled};
use camino::Utf8Path;
use miette::{Context, IntoDiagnostic, Result};
use std::collections::HashSet;
use std::fs;
use tracing::{debug, info};

// ──────────────────────────────────────────────────────────────────────────
// BUnit runner
// ──────────────────────────────────────────────────────────────────────────

/// Result from running `BUnit` tests via `beamtalk_test_runner:runAll/1`.
///
/// Holds the parsed JSON result containing aggregated test metrics and per-test details.
#[derive(Debug, Default)]
pub(super) struct BunitResult {
    /// Total number of tests across all classes.
    pub(super) total: usize,
    /// Number of passing tests.
    pub(super) passed: usize,
    /// Number of failing tests.
    pub(super) failed: usize,
    /// Per-test result details (name, status, optional error).
    pub(super) tests: Vec<TestResultDetail>,
    /// What the run cost, for `beamtalk test --profile` (BT-6061).
    pub(super) profile: Option<RunProfile>,
    /// What the tests logged, to show with those that failed (BT-7169).
    pub(super) log: RunLog,
    /// The classes reported while the tests ran.
    pub(super) reported: HashSet<String>,
}

impl BunitResult {
    /// The failures, each with what its test logged, and then the log that no
    /// failure took: of a test whose class was killed.
    pub(super) fn take_failures(&mut self, painter: Painter) -> Vec<Styled> {
        let mut shown = Vec::new();
        for test in self.tests.iter().filter(|test| test.status == "fail") {
            let Some(error) = &test.error else { continue };
            let class = test.class.as_ref().unwrap_or(&test.name);
            let log = self.log.take_for_failure(class, &test.name);
            let failure = Failure {
                class: test.class.as_deref(),
                test: &test.name,
                error,
                frames: test
                    .frames
                    .as_ref()
                    .and_then(|frames| Some(frames.as_array()?.len())),
                log: &log,
            };
            shown.push(failure.render(painter));
        }
        shown.extend(unfinished_log(&mut self.log, painter));
        shown
    }
}

/// The log that no failure took: of a native module that failed, or of a test
/// whose class was killed.
pub(super) fn unfinished_log(log: &mut RunLog, painter: Painter) -> Option<Styled> {
    let rest = log.take_rest();
    (!rest.is_empty()).then(|| paint_log(painter, rest.trim_end()))
}

/// The report of a profiled run (BT-6061), as the runtime renders it: the
/// JSON document (`beamtalk_tracing:profile_json/1`) and its text table
/// (`beamtalk_tracing:profile_text/1`). Neither is built here, so the CLI
/// cannot differ from the REPL and MCP.
#[derive(Debug)]
pub(super) struct RunProfile {
    pub(super) json: serde_json::Value,
    pub(super) text: String,
}

#[derive(Debug)]
pub(super) struct TestResultDetail {
    pub(super) name: String,
    pub(super) class: Option<String>,
    pub(super) status: String, // "pass", "fail", "skip"
    pub(super) error: Option<String>,
    /// The runner's structured stack frames for a failure, passed through
    /// verbatim to `--format json` (`None` when none were captured).
    pub(super) frames: Option<serde_json::Value>,
    /// Where a property killed at its deadline had got to (`name`, `case`,
    /// `shrunk`, `token`, `shrinkSteps`, `baseSeed`), passed through verbatim
    /// to `--format json` (`None` for every other test; BT-6453).
    pub(super) property: Option<serde_json::Value>,
    /// Seconds the test took, as the runner measured it (BT-6080).
    pub(super) duration: Option<f64>,
}

/// Result from running native `EUnit` tests.
#[derive(Debug, Default)]
pub(super) struct NativeEunitResult {
    /// Total number of native `EUnit` tests (passed + failed + skipped).
    pub(super) total: usize,
    /// Number of passing tests.
    pub(super) passed: usize,
    /// Number of failing tests.
    pub(super) failed: usize,
    /// Per-module results: `(module_name, passed, failed, skipped)`.
    pub(super) modules: Vec<(String, usize, usize, usize)>,
    /// Captured `EUnit` output (failures, errors).
    pub(super) output: String,
    /// What the modules logged, to show with those that failed (BT-7169).
    pub(super) log: RunLog,
    /// The modules reported while the tests ran.
    pub(super) reported: HashSet<String>,
}

/// Combined test results from `BUnit` and native `EUnit` runs.
#[derive(Debug)]
pub(super) struct TestResults {
    pub(super) bunit: Option<BunitResult>,
    pub(super) native: Option<NativeEunitResult>,
}

/// Phase 3: Run all tests (`BUnit` + native `EUnit`).
///
/// Runs `BUnit` tests via `beamtalk_test_runner:runAll(Jobs)` if any `BUnit`
/// tests were compiled, then runs native `EUnit` test modules if any were
/// discovered in `native/test/`.
pub(super) fn execute_tests(env: &Env, pipeline: &TestPipeline) -> Result<TestResults> {
    crate::commands::human_line(pipeline.format, "Running tests...\n");

    let mut bunit = if pipeline.compiled_tests.is_empty() && pipeline.compiled_doc_test_classes == 0
    {
        None
    } else {
        Some(run_bunit_tests(env, pipeline)?)
    };

    let native = if pipeline.native_test_modules.is_empty() {
        None
    } else {
        let native = run_native_eunit_tests(env, pipeline, || {
            show_failures(pipeline, bunit.as_mut());
        });
        if native.is_err() {
            show_failures(pipeline, bunit.as_mut());
        }
        Some(native?)
    };

    Ok(TestResults { bunit, native })
}

/// Show the failures of a finished `BUnit` run whose report will not come.
fn show_failures(pipeline: &TestPipeline, bunit: Option<&mut BunitResult>) {
    if let Some(bunit) = bunit {
        print_failures(&bunit.take_failures(pipeline.colors.stderr));
    }
}

/// Print `failures` to stderr, an empty line between two. The output of native
/// modules brings its own.
pub(super) fn print_failures(failures: &[Styled]) {
    let mut separate = false;
    for failure in failures {
        if separate {
            errln!();
        }
        errln!("{failure}");
        separate = !failure.to_string().ends_with('\n');
    }
}

/// Run tests via `beamtalk_test_runner:runAll(Jobs)` in a single BEAM process.
///
/// Writes the ordered list of package/fixture/test module names to a file in
/// the pipeline's build directory and returns a short `-eval` fragment that
/// loads them via `file:consult/1` + `ensure_loaded_or_warn/1`.
///
/// Windows' `CreateProcess` caps the full command line at 32,767 characters.
/// Enumerating every module as an individual `ensure_loaded_or_warn('mod')`
/// call directly in the `-eval` string (as this used to do) blew past that
/// limit once the `stdlib` package's `package_modules` list grew into the
/// hundreds, failing with `os error 206` on Windows CI only — Unix's much
/// larger `ARG_MAX` never showed the problem. Reading the list from a file
/// keeps the `-eval` argument a constant, small size regardless of module
/// count.
fn build_load_command(pipeline: &TestPipeline) -> Result<String> {
    // Use ensure_loaded_or_warn for consistent on_load failure reporting.
    // Order matters: packages must load (and register their classes) before
    // fixtures and test classes that depend on them.
    // The other fixtures of a run of one file stay on the code path.
    let fixtures = pipeline.all_fixture_modules.iter().filter(|module| {
        !pipeline.precompiled_modules.contains(*module)
            || pipeline
                .needed_fixtures
                .as_ref()
                .is_none_or(|needed| needed.contains(*module))
    });
    let modules = pipeline
        .package_modules
        .iter()
        .chain(fixtures)
        .map(String::as_str)
        .chain(
            pipeline
                .compiled_tests
                .iter()
                .map(|t| t.test_class.module_name.as_str()),
        );

    load_modules_fragment(
        &pipeline.build_dir.join("bunit_load_modules.terms"),
        modules,
    )
}

/// Write `modules`, in load order, to `list_path` and return the `-eval`
/// fragment that loads them; empty for no modules.
pub(crate) fn load_modules_fragment<'a>(
    list_path: &Utf8Path,
    modules: impl IntoIterator<Item = &'a str>,
) -> Result<String> {
    // escape_atom_chars mirrors the Core Erlang codegen path (leaf::atom):
    // module names can contain characters (e.g. `'`, `\`) that would
    // otherwise break the quoted-atom terms below and fail `file:consult/1`.
    let mut contents = String::new();
    for m in modules {
        contents.push('\'');
        contents.push_str(&escape_atom_chars(m));
        contents.push_str("'.\n");
    }

    if contents.is_empty() {
        return Ok(String::new());
    }

    fs::write(list_path, contents)
        .into_diagnostic()
        .wrap_err("Failed to write the module load list")?;
    let list_path_str = util::to_forward_slash(list_path.as_str());

    Ok(format!(
        "{{ok, LoadModules}} = file:consult(\"{list_path_str}\"), \
         lists:foreach(fun beamtalk_test_runner:ensure_loaded_or_warn/1, LoadModules), "
    ))
}

/// Write the classes under test to a terms file and return the `Classes`
/// binding for the eval command (BT-4832).
///
/// `beamtalk test` runs only the test classes it compiled from the requested
/// files, not every loaded `TestCase` subclass: the sample classes in
/// `stdlib/test/fixtures` are loaded for tests that drive them directly and
/// must not be counted in totals that list no per-class line for them. A file
/// is used (like [`build_load_command`]) to keep the `-eval` argument short.
fn build_class_list_command(pipeline: &TestPipeline) -> Result<String> {
    let mut contents = String::new();
    for compiled in &pipeline.compiled_tests {
        contents.push('\'');
        contents.push_str(&escape_atom_chars(&compiled.test_class.class_name));
        contents.push_str("'.\n");
    }
    let list_path = pipeline.build_dir.join("bunit_test_classes.terms");
    fs::write(&list_path, contents)
        .into_diagnostic()
        .wrap_err("Failed to write BUnit test class list")?;
    let list_path_str = util::to_forward_slash(list_path.as_str());
    Ok(format!(
        "{{ok, TestClasses}} = file:consult(\"{list_path_str}\"), "
    ))
}

/// Build a BEAM command (`erl -noshell`) with `-pa` paths for the build dir,
/// package ebin dirs, and runtime paths, then appends the `-eval` command.
///
/// Shared by both `BUnit` and native `EUnit` test runners.
fn build_beam_test_command(
    env: &Env,
    pipeline: &TestPipeline,
    pa_args: &[std::ffi::OsString],
    eval_cmd: &str,
) -> std::process::Command {
    let mut cmd = beamtalk_process::erl::ErlCommand::program(env);
    // Run the node from the canonical project directory, as `beamtalk run`
    // does (BT-4839). Stack frames show a source file relative to the node's
    // cwd, and the compiler records canonical paths. The inherited cwd can be
    // spelled differently (on Windows CI, `TMP` is the 8.3 short form
    // `C:\Users\RUNNER~1\...`), which made every frame fall back to its
    // basename.
    if let Ok(cwd) = beamtalk_core::paths::canonicalize(".") {
        cmd.current_dir(cwd);
    }
    beamtalk_cli::compiler_port::pin_node_binaries(&mut cmd, env);
    cmd.arg("-noshell");
    // Stderr is `Console errorLine:` and the log of what belongs to no test
    // (all of the log with `--show-logs`; BT-6934, BT-7169). It is for the person
    // running the tests, so it is passed on as it is written.
    cmd.stderr(std::process::Stdio::inherit());

    // The build dir, then every package ebin directory, on the code path
    cmd.args(beamtalk_cli::repl_startup::pa_args(
        std::iter::once(&pipeline.build_dir).chain(&pipeline.package_ebin_dirs),
    ));

    for arg in pa_args {
        cmd.arg(arg);
    }

    // A test that reads stdin gets end of input, and on Windows the results
    // printed after that are not lost (BT-7004).
    cmd.arg("-eval").arg(format!(
        "{}{eval_cmd}",
        beamtalk_process::erl::END_NULL_STDIN_FRAGMENT
    ));
    let mut cmd = cmd.into_command();
    beamtalk_process::erl::null_stdin(&mut cmd);
    cmd
}

/// The `-eval` fragment that starts the node's report to [`monitor`]; it goes
/// after the one that sends the log to stderr.
fn start_report_fragment(pipeline: &TestPipeline, mark: &str) -> String {
    let log = if pipeline.shown.show_logs {
        "live"
    } else {
        "keep"
    };
    format!("ok = beamtalk_test_report:start(<<\"{mark}\">>, {log}), ")
}

/// Parse the `BUnit` runner's result into a `BunitResult`.
///
/// Deserializes the summary fields (`total`, `passed`, `failed`, `skipped`,
/// `duration`) and the `tests` array into structured results. With `profiled` the
/// run's `profile` is also read (BT-6061).
fn parse_bunit_result(result: RunnerResult, profiled: bool) -> Result<BunitResult> {
    let RunnerResult { json, profile_text } = result;
    let result_json: serde_json::Value = serde_json::from_str(&json)
        .into_diagnostic()
        .wrap_err_with(|| format!("Failed to parse BUnit JSON result: {json}"))?;

    // Deserialize into BunitResult
    let parse_usize = |key: &str| -> Result<usize> {
        result_json[key]
            .as_u64()
            .map(|v| usize::try_from(v).unwrap_or(usize::MAX))
            .ok_or_else(|| miette::miette!("Missing '{key}' in BUnit result"))
    };
    let total = parse_usize("total")?;
    let passed = parse_usize("passed")?;
    let failed = parse_usize("failed")?;
    // The runner's summary always carries these; they are validated but not
    // reported (only `total`/`passed`/`failed` and the per-test details are).
    parse_usize("skipped")?;
    result_json["duration"]
        .as_f64()
        .ok_or_else(|| miette::miette!("Missing 'duration' in BUnit result"))?;

    let tests_array = result_json["tests"]
        .as_array()
        .ok_or_else(|| miette::miette!("Missing 'tests' array in BUnit result"))?;

    let tests = tests_array
        .iter()
        .map(|t| {
            let name = t["name"].as_str().unwrap_or("unknown").to_string();
            let class = t["class"].as_str().map(String::from);
            let status = t["status"].as_str().unwrap_or("unknown").to_string();
            let error = t["error"].as_str().map(String::from);
            let frames = t.get("frames").filter(|f| f.is_array()).cloned();
            let property = t.get("property").filter(|p| p.is_object()).cloned();
            let duration = t["duration"].as_f64();
            TestResultDetail {
                name,
                class,
                status,
                error,
                frames,
                property,
                duration,
            }
        })
        .collect();

    // The profile is optional: when the full document could not be encoded the
    // runner falls back to counts only, and the run's counts still matter more.
    let profile = if profiled {
        let json = result_json.get("profile").cloned();
        if let (Some(json), Some(text)) = (json, profile_text) {
            Some(RunProfile { json, text })
        } else {
            errln!("warning: the runner returned no profile; showing the results only");
            None
        }
    } else {
        None
    };

    Ok(BunitResult {
        total,
        passed,
        failed,
        tests,
        profile,
        ..BunitResult::default()
    })
}

/// Build cover instrumentation preamble/epilogue for the `BUnit` eval command.
///
/// Gated on the `BUNIT_COVER` env var (mirrors `STDLIB_COVER` in
/// `test_stdlib.rs`; both use `repl_startup::cover_ebin_dirs`). Instruments all
/// four Beamtalk app ebins that carry
/// Erlang abstract code; the compiled `bt@*` stdlib modules have no abstract
/// code and are silently skipped by `cover:compile_beam_directory/1`. The
/// result is exported to `_build/test/cover/bunit.coverdata` so the
/// `coverage-all` wildcard merge folds it into the badge.
fn bunit_cover_fragments(
    env: &Env,
    beam_paths: &beamtalk_cli::repl_startup::BeamPaths,
    runtime_dir: &std::path::Path,
) -> (String, String) {
    if !env.is_set("BUNIT_COVER") {
        return (String::new(), String::new());
    }

    let cover_dir = runtime_dir.join("_build/test/cover");
    let _ = std::fs::create_dir_all(&cover_dir);
    let cover_export_path = cover_dir.join("bunit.coverdata");
    info!(
        "BUnit cover mode enabled, will export to {}",
        cover_export_path.display()
    );

    let preamble = format!(
        "cover:start(), {compile_calls}",
        compile_calls = beamtalk_cli::repl_startup::cover_compile_calls(beam_paths),
    );
    let epilogue = format!(
        "cover:export(\"{export}\"), cover:stop(), ",
        export = cover_export_path.display(),
    );
    (preamble, epilogue)
}

/// Calls the `BUnit` runner directly, bypassing `EUnit` wrappers. The runner
/// discovers test classes, executes them with the specified concurrency level,
/// and returns aggregated results as JSON.
fn run_bunit_tests(env: &Env, pipeline: &TestPipeline) -> Result<BunitResult> {
    debug!("Running BUnit tests with jobs={}", pipeline.jobs);

    let beamtalk_cli::repl_startup::DiscoveredRuntime {
        runtime_dir,
        paths: beam_paths,
        ..
    } = beamtalk_cli::repl_startup::discover_beam_paths()
        .wrap_err("Cannot find Erlang runtime directory")?;
    let pa_args = beamtalk_cli::repl_startup::beam_pa_args(&beam_paths);

    let load_cmd = build_load_command(pipeline)?;
    let class_list_cmd = build_class_list_command(pipeline)?;

    // ADR 0072: Start hex dep OTP applications before tests
    let hex_deps_start_cmd =
        beamtalk_cli::repl_startup::hex_deps_start_fragment(&pipeline.hex_dep_names);

    let root_package_start = pipeline.root_package_fragment();

    // BUNIT_COVER: instrument the runtime under Erlang `cover` so the BUnit
    // suite (which drives beamtalk_test_case, beamtalk_test_runner, and the
    // full dispatch/object/class machinery via real .bt TestCase classes)
    // contributes to the Erlang coverage badge — mirroring the existing
    // STDLIB_COVER / E2E_COVER passes. The exported bunit.coverdata is picked
    // up by `just coverage-all`'s wildcard merge.
    let (cover_preamble, cover_epilogue) = bunit_cover_fragments(env, &beam_paths, &runtime_dir);

    // BT-6061: `--profile` runs the same call under a profile window.
    let run_classes_expr = pipeline.property.run_expression(pipeline.jobs);
    let run_expr = if pipeline.profile {
        format!("beamtalk_test_runner:profile_run(fun() -> {run_classes_expr} end)")
    } else {
        run_classes_expr
    };
    let mark = monitor::new_mark();
    // `beamtalk test` runs no workspace supervisor, so nothing registers the
    // workspace callback. Register `beamtalk_workspace_callback_impl` when its code is loadable so
    // the runtime's pure classification/compile calls answer as they did before they
    // went through `beamtalk_workspace_callback`. This leaves a registered callback
    // with no recorded capabilities, a combination only `beamtalk test` produces; a
    // workspace supervisor started and stopped by a test restores it when it stops.
    let eval_cmd = format!(
        "{log_to_stderr}\
         {start_report}\
         {cover_preamble}\
         {{ok, _}} = application:ensure_all_started(beamtalk_stdlib), \
         application:set_env(beamtalk_stdlib, raw_mfa, {raw_mfa}), \
         {property_options}\
         ok = beamtalk_workspace_callback:register_if_loaded(beamtalk_workspace_callback_impl), \
         {root_package_start}\
         {hex_deps_start_cmd}\
         {load_cmd}\
         {class_list_cmd}\
         Result = {run_expr}, \
         ok = beamtalk_test_report:result(Result), \
         {cover_epilogue}\
         beamtalk_script_harness:stop_node(case beamtalk_test_runner:hasPassed(Result) of true -> 0; _ -> 1 end).",
        log_to_stderr = beamtalk_cli::repl_startup::LOG_TO_STDERR_FRAGMENT,
        start_report = start_report_fragment(pipeline, &mark),
        raw_mfa = pipeline.shown.raw_mfa,
        property_options = pipeline.property.erlang_fragment(),
    );

    let mut cmd = build_beam_test_command(env, pipeline, &pa_args, &eval_cmd);

    let run = monitor::run_node(&mut cmd, &mark, reporting(pipeline, false), || ())
        .wrap_err("Failed to run BUnit tests")?;
    let result = run
        .result
        .ok_or_else(|| miette::miette!("No result from the BUnit runner"))?;
    let mut parsed = parse_bunit_result(result, pipeline.profile)?;
    parsed.log = run.log;
    parsed.reported = run.reported;
    Ok(parsed)
}

fn reporting(pipeline: &TestPipeline, native: bool) -> Reporting {
    Reporting {
        format: pipeline.format,
        colors: pipeline.colors,
        quiet: pipeline.shown.quiet,
        native,
    }
}

/// Parse `EUnit`'s summary line from verbose output to extract test counts.
///
/// `EUnit` outputs one of two summary formats:
/// - `"  N tests passed."` — all passed
/// - `"  Failed: F.  Skipped: S.  Passed: P."` — mixed results
///
/// Returns `(passed, failed, skipped)`. Falls back to `(0, 0, 0)` if no summary found.
fn parse_eunit_summary(output: &str) -> (usize, usize, usize) {
    for line in output.lines().rev() {
        let trimmed = line.trim();

        // "All N tests passed.", "N tests passed.", or "Test passed." (single test)
        if trimmed.ends_with("tests passed.") || trimmed == "Test passed." {
            if trimmed == "Test passed." {
                return (1, 0, 0);
            }
            if let Some(n_str) = trimmed
                .strip_suffix(" tests passed.")
                .and_then(|s| s.strip_prefix("All ").or(Some(s)))
                && let Ok(n) = n_str.parse::<usize>()
            {
                return (n, 0, 0);
            }
        }

        // "Failed: F.  Skipped: S.  Passed: P."
        if trimmed.starts_with("Failed:") && trimmed.contains("Passed:") {
            let mut passed = 0;
            let mut failed = 0;
            let mut skipped = 0;
            for segment in trimmed.split('.') {
                let seg = segment.trim();
                if let Some(val) = seg.strip_prefix("Failed:") {
                    failed = val.trim().parse().unwrap_or(0);
                } else if let Some(val) = seg.strip_prefix("Passed:") {
                    passed = val.trim().parse().unwrap_or(0);
                } else if let Some(val) = seg.strip_prefix("Skipped:") {
                    skipped = val.trim().parse().unwrap_or(0);
                }
            }
            return (passed, failed, skipped);
        }
    }
    (0, 0, 0)
}

/// `(passed, failed, skipped)` of a native module, from the output it left and
/// whether `EUnit` answered `ok`. A module that stopped before its summary has
/// failed.
pub(super) fn eunit_counts(output: &str, ok: bool) -> (usize, usize, usize) {
    match parse_eunit_summary(output) {
        (passed, 0, skipped) if !ok => (passed, 1, skipped),
        counts => counts,
    }
}

/// The outcome of a native run: the modules that ended, and those among
/// `native_test_modules` that did not because the node ended first. These failed;
/// what was printed last belongs to the first of them.
fn native_result(run: monitor::Run, native_test_modules: &[String]) -> NativeEunitResult {
    let mut ended = run.native;
    let mut last_output = run.unfinished_output;
    for name in &native_test_modules[ended.len().min(native_test_modules.len())..] {
        let output = std::mem::take(&mut last_output);
        ended.push(NativeModule {
            name: name.clone(),
            counts: eunit_counts(&output, false),
            output: format!("{output}{name}: the test node ended before this module did\n"),
        });
    }
    let mut result = NativeEunitResult {
        log: run.log,
        reported: run.reported,
        ..NativeEunitResult::default()
    };
    for module in ended {
        let (passed, failed, skipped) = module.counts;
        result.total += passed + failed + skipped;
        result.passed += passed;
        result.failed += failed;
        if failed > 0 {
            result.output.push_str(&module.output);
        }
        result.modules.push((module.name, passed, failed, skipped));
    }
    result
}

/// Run native `EUnit` test modules in a BEAM process.
///
/// Executes `eunit:test/2` for each discovered native test module and
/// collects per-module pass/fail counts by parsing `EUnit`'s verbose
/// summary output.
///
/// `show_earlier`: see [`monitor::run_node`].
fn run_native_eunit_tests(
    env: &Env,
    pipeline: &TestPipeline,
    show_earlier: impl FnOnce(),
) -> Result<NativeEunitResult> {
    debug!(
        count = pipeline.native_test_modules.len(),
        "Running native EUnit tests"
    );

    let beamtalk_cli::repl_startup::DiscoveredRuntime {
        paths: beam_paths, ..
    } = beamtalk_cli::repl_startup::discover_beam_paths()
        .wrap_err("Cannot find Erlang runtime directory")?;
    let pa_args = beamtalk_cli::repl_startup::beam_pa_args(&beam_paths);

    // ADR 0072: Start hex dep OTP applications before tests
    let hex_deps_start_cmd =
        beamtalk_cli::repl_startup::hex_deps_start_fragment(&pipeline.hex_dep_names);

    let root_package_start = pipeline.root_package_fragment();

    // Build a list of module atoms for EUnit
    let module_list = pipeline
        .native_test_modules
        .iter()
        .map(|m| format!("'{m}'"))
        .collect::<Vec<_>>()
        .join(", ");

    // Inline Erlang: run EUnit per module with `verbose` so per-test
    // pass/fail output is printed to stdout, and report the end of each. The
    // Rust side parses EUnit's own summary lines to get exact pass/fail counts
    // (e.g. "  2 tests passed." or "  Failed: 1.  Skipped: 0.  Passed: 2.")
    // rather than relying on the coarse ok/error return value.
    // The workspace callback is registered here for the same reason as in
    // `run_bunit_tests`.
    let mark = monitor::new_mark();
    let eval_cmd = format!(
        "{log_to_stderr}\
         {start_report}\
         {{ok, _}} = application:ensure_all_started(beamtalk_stdlib), \
         ok = beamtalk_workspace_callback:register_if_loaded(beamtalk_workspace_callback_impl), \
         {root_package_start}\
         {hex_deps_start_cmd}\
         Mods = [{module_list}], \
         HasFailed = lists:foldl(fun(M, Acc) -> \
             Passed = beamtalk_test_report:in_native_module( \
                 M, fun() -> eunit:test(M, [verbose]) end), \
             Acc orelse not Passed \
         end, false, Mods), \
         beamtalk_script_harness:stop_node(case HasFailed of true -> 1; false -> 0 end).",
        log_to_stderr = beamtalk_cli::repl_startup::LOG_TO_STDERR_FRAGMENT,
        start_report = start_report_fragment(pipeline, &mark),
    );

    let mut cmd = build_beam_test_command(env, pipeline, &pa_args, &eval_cmd);

    let run = monitor::run_node(&mut cmd, &mark, reporting(pipeline, true), show_earlier)
        .wrap_err("Failed to run native EUnit tests")?;
    Ok(native_result(run, &pipeline.native_test_modules))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_parse_eunit_summary_all_passed() {
        let output = "======================== EUnit ========================\n\
                      module 'foo_tests'\n\
                        foo_tests: bar_test...ok\n\
                        foo_tests: baz_test...ok\n\
                        [done in 0.006 s]\n\
                      =======================================================\n\
                        All 2 tests passed.\n";
        assert_eq!(parse_eunit_summary(output), (2, 0, 0));
    }

    #[test]
    fn test_parse_eunit_summary_single_test_passed() {
        let output = "  Test passed.\n";
        assert_eq!(parse_eunit_summary(output), (1, 0, 0));
    }

    #[test]
    fn test_parse_eunit_summary_mixed_results() {
        let output = "=======================================================\n\
                        Failed: 1.  Skipped: 0.  Passed: 2.\n";
        assert_eq!(parse_eunit_summary(output), (2, 1, 0));
    }

    #[test]
    fn test_parse_eunit_summary_with_skipped() {
        let output = "=======================================================\n\
                        Failed: 1.  Skipped: 3.  Passed: 5.\n";
        assert_eq!(parse_eunit_summary(output), (5, 1, 3));
    }

    #[test]
    fn test_parse_eunit_summary_no_summary() {
        assert_eq!(parse_eunit_summary("some random output\n"), (0, 0, 0));
    }

    #[test]
    fn test_parse_eunit_summary_61_passed() {
        let output = "  All 61 tests passed.\n";
        assert_eq!(parse_eunit_summary(output), (61, 0, 0));
    }

    fn run_of(native: Vec<NativeModule>, unfinished_output: &str) -> monitor::Run {
        monitor::Run {
            result: None,
            native,
            unfinished_output: unfinished_output.to_string(),
            log: RunLog::default(),
            reported: HashSet::new(),
        }
    }

    fn ended(name: &str, counts: (usize, usize, usize), output: &str) -> NativeModule {
        NativeModule {
            name: name.to_string(),
            counts,
            output: output.to_string(),
        }
    }

    #[test]
    fn eunit_counts_of_a_module_that_stopped_before_its_summary_is_a_failure() {
        assert_eq!(eunit_counts("  Test passed.\n", true), (1, 0, 0));
        assert_eq!(eunit_counts("no tests here\n", true), (0, 0, 0));
        assert_eq!(
            eunit_counts("foo_tests: a_test...*failed*\n", false),
            (0, 1, 0)
        );
        let failed = "  Failed: 2.  Skipped: 0.  Passed: 3.\n";
        assert_eq!(eunit_counts(failed, false), (3, 2, 0));
    }

    #[test]
    fn native_result_adds_up_the_modules_and_keeps_the_output_of_failed_ones() {
        let modules = ["foo_tests".to_string(), "bar_tests".to_string()];
        let run = run_of(
            vec![
                ended("foo_tests", (2, 0, 0), "fine\n"),
                ended("bar_tests", (3, 1, 1), "broken\n"),
            ],
            "",
        );
        let result = native_result(run, &modules);
        assert_eq!((result.total, result.passed, result.failed), (7, 5, 1));
        assert_eq!(result.output, "broken\n");
    }

    #[test]
    fn native_result_fails_the_modules_a_dead_node_did_not_finish() {
        let modules = ["foo", "bar", "baz"].map(String::from);
        let run = run_of(
            vec![ended("foo", (2, 0, 0), "")],
            "  Failed: 1.  Skipped: 0.  Passed: 3.\nbar: crash_test...",
        );
        let result = native_result(run, &modules);
        assert_eq!(
            result.modules,
            [
                ("foo".to_string(), 2, 0, 0),
                ("bar".to_string(), 3, 1, 0),
                ("baz".to_string(), 0, 1, 0),
            ]
        );
        assert!(result.output.contains("bar: crash_test..."));
        assert!(result.output.contains("baz: the test node ended before"));
    }

    fn result_of(json: &str, profile_text: Option<&str>) -> RunnerResult {
        RunnerResult {
            json: json.to_string(),
            profile_text: profile_text.map(String::from),
        }
    }

    #[test]
    fn test_parse_bunit_result_with_class_field() {
        let json = r#"{"total":3,"passed":2,"failed":1,"skipped":0,"duration":0.5,"tests":[{"name":"testAdd","class":"MathTest","status":"pass"},{"name":"testSub","class":"MathTest","status":"fail","error":"expected 1 got 2"},{"name":"testConcat","class":"StringTest","status":"pass"}]}"#;
        let result = parse_bunit_result(result_of(json, None), false).unwrap();
        assert_eq!(result.total, 3);
        assert_eq!(result.passed, 2);
        assert_eq!(result.failed, 1);
        assert_eq!(result.tests.len(), 3);
        // Class field is parsed
        assert_eq!(result.tests[0].class.as_deref(), Some("MathTest"));
        assert_eq!(result.tests[0].name, "testAdd");
        assert_eq!(result.tests[2].class.as_deref(), Some("StringTest"));
        // Error field is parsed on failures
        assert_eq!(result.tests[1].error.as_deref(), Some("expected 1 got 2"));
    }

    #[test]
    fn test_parse_bunit_result_keeps_a_timed_out_propertys_progress() {
        // BT-6453: `property` is passed through for the one test that has it.
        let json = r#"{"total":2,"passed":0,"failed":2,"skipped":0,"duration":30.0,"tests":[{"name":"testProp","class":"PTest","status":"fail","error":"timed out","property":{"name":"PTest>>testProp#1","case":37,"shrunk":false,"token":null,"shrinkSteps":0,"baseSeed":0}},{"name":"testPlain","class":"PTest","status":"fail","error":"slow"}]}"#;
        let result = parse_bunit_result(result_of(json, None), false).unwrap();
        let property = result.tests[0].property.as_ref().expect("property");
        assert_eq!(property["case"], 37);
        assert_eq!(property["name"], "PTest>>testProp#1");
        assert_eq!(property["baseSeed"], 0);
        assert!(result.tests[1].property.is_none());
    }

    #[test]
    fn test_parse_bunit_result_without_class_field() {
        // Older runners may omit the class field — name-only fallback
        let json = r#"{"total":1,"passed":1,"failed":0,"skipped":0,"duration":0.1,"tests":[{"name":"testFoo","status":"pass"}]}"#;
        let result = parse_bunit_result(result_of(json, None), false).unwrap();
        assert_eq!(result.tests[0].class, None);
        assert_eq!(result.tests[0].name, "testFoo");
    }

    #[test]
    fn test_parse_profiled_result_has_the_table() {
        let json = r#"{"total":1,"passed":1,"failed":0,"skipped":0,"duration":0.1,"tests":[],"profile":{"wall_ms":1.0,"methods":[]}}"#;
        let result = result_of(json, Some("Profile: 1.000 ms wall"));
        let profile = parse_bunit_result(result, true).unwrap().profile;
        let profile = profile.expect("profile");
        assert_eq!(profile.text, "Profile: 1.000 ms wall");
        assert_eq!(profile.json["wall_ms"], 1.0);
    }

    #[test]
    fn test_parse_profiled_result_without_a_profile_keeps_the_counts() {
        // The runner's degraded counts-only document has no `profile`.
        let json = r#"{"total":2,"passed":2,"failed":0,"skipped":0,"duration":0.1,"tests":[]}"#;
        let result = parse_bunit_result(result_of(json, None), true).unwrap();
        assert_eq!(result.total, 2);
        assert!(result.profile.is_none());
    }
}
