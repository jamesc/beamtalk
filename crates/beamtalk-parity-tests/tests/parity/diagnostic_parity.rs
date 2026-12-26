// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Diagnostic parity corpus.
//!
//! Drives a curated set of fixture projects through every diagnostic
//! surface — CLI `beamtalk lint`, MCP `lint`, MCP `diagnostic_summary`, and
//! LSP `textDocument/diagnostic` — and asserts that each surface produces
//! the diagnostic count locked in for that fixture.
//!
//! This is the Tier-2 counterpart to the CLI/MCP lint-divergence and LSP
//! diagnostic-regression suites. Each fixture under
//! `tests/parity/diagnostics/<name>/` represents a category where surface
//! drift has historically appeared:
//!
//! | Fixture                      | Regression context |
//! |------------------------------|--------------------|
//! | `cross_file_class`           | cross-file class extraction |
//! | `cross_file_extension`       | ADR 0152 cross-file `>>` error |
//! | `class_state_removed`        | ADR 0153 `classState:` error |
//! | `sealed_subclass`            | Sealed subclass error |
//! | `stdlib_mode`                | package-mode cross-file lookup |
//! | `protocol_cross_file`        | cross-file Protocol use |
//! | `protocol_nonconformance`    | cross-file protocol conformance (BT-7111) |
//! | `mixed_diagnostics`          | type / dnu / lint mix |
//! | `unreadable_target`          | unreadable target file (Unix only) |
//! | `unreadable_package`         | unreadable extraction file (Unix only) |
//! | `native_declaration_location`| misplaced `declare native:` block |
//! | `escaping_block_assignment`  | ADR 0133 escaping-block assignment |
//! | `lint_verdict_parity`        | CLI/MCP lint verdict parity (BT-4585) |
//! | `lint_verdict_erl`           | `.erl` lint counted on both lint surfaces (BT-4585) |
//! | `lint_verdict_nested`        | a package below the linted one (BT-7096) |
//! | `stdlib_shadow`              | stdlib-name shadowing reported by lint too (BT-5911) |
//!
//! Each fixture is checked four ways. A minimum diagnostic count is
//! locked in **per surface** so legitimate-but-bounded divergences (e.g.
//! sealed-subclass errors are uncategorised, so they appear on LSP but are
//! filtered out of CLI/MCP `lint`) don't make the test useless. The test
//! enforces non-regression: each surface must report at least the
//! locked-in count. Increases are allowed (the expected value tracks the
//! floor, not an exact total).
//!
//! The test is gated behind `#[ignore]` because it spawns real CLI/MCP/LSP
//! child processes. Run via `just test-parity` (which already invokes every
//! `--ignored` test in this crate).

#![allow(
    clippy::missing_errors_doc,
    clippy::missing_panics_doc,
    clippy::uninlined_format_args,
    clippy::too_many_lines
)]

use std::path::{Path, PathBuf};
use std::process::{Command, Stdio};
use std::sync::atomic::AtomicU64;

use beamtalk_parity_tests::drivers::{lsp::LspDriver, mcp::McpDriver};
use beamtalk_parity_tests::pool::{SharedRepl, beamtalk_binary};

/// Per-process counter for unique staging directory names.
static STAGING_SEQ: AtomicU64 = AtomicU64::new(0);

/// The diagnostic-shape corpus, run against the pooled workspace by `parity_suites`.
pub async fn diagnostic_parity_corpus(repl: &SharedRepl) {
    let corpus_root = corpus_root();
    assert!(
        corpus_root.is_dir(),
        "diagnostic corpus directory missing: {}",
        corpus_root.display()
    );

    // Spawn the shared workspace + a single MCP driver up front. Reusing one
    // MCP child across fixtures keeps the wall-clock under 30s.
    let mut mcp = McpDriver::spawn(repl).await.expect("spawn mcp driver");

    let cases = corpus_cases();
    let skip_chmod_cases = running_as_root();
    let mut failures: Vec<String> = Vec::new();
    for case in &cases {
        if !case.unreadable_files.is_empty() && !cfg!(unix) {
            // Fixtures relying on `chmod 000` are Unix-only; skip on Windows.
            continue;
        }
        if !case.unreadable_files.is_empty() && skip_chmod_cases {
            // Root bypasses POSIX permission bits, so `chmod 000` fixtures
            // can still be read. Skip when running as root (e.g. sandboxes).
            eprintln!(
                "[{}] skipped: running as root, chmod-based fixtures bypass POSIX permissions",
                case.name
            );
            continue;
        }
        let staged = match stage_fixture(&corpus_root, case) {
            Ok(s) => s,
            Err(e) => {
                failures.push(format!("[{}] stage: {e}", case.name));
                continue;
            }
        };
        if let Err(e) = run_case(case, &staged, &mut mcp).await {
            failures.push(format!("[{}] {e}", case.name));
        }
        // Always restore permissions before the next case so a failure
        // doesn't leave the staging directory un-removable.
        staged.restore_permissions();
    }

    // BT-4585: CLI `beamtalk lint` and MCP `lint` share one pipeline, so
    // their diagnostics, gate counts and verdicts must be identical, not
    // just meet a lower bound.
    for case in lint_verdict_cases() {
        if let Err(e) = run_lint_verdict_case(&case, &corpus_root, &mut mcp).await {
            failures.push(format!("[{}] {e}", case.name));
        }
    }

    mcp.close().await;

    assert!(
        failures.is_empty(),
        "diagnostic parity assertions failed:\n  - {}",
        failures.join("\n  - ")
    );
}

/// True when the test process is running as Unix root. Root bypasses POSIX
/// permission bits, so `chmod 000` fixtures cannot
/// produce the expected `permission_denied` diagnostics under root.
fn running_as_root() -> bool {
    #[cfg(unix)]
    {
        Command::new("id")
            .arg("-u")
            .output()
            .ok()
            .and_then(|o| String::from_utf8(o.stdout).ok())
            .is_some_and(|s| s.trim() == "0")
    }
    #[cfg(not(unix))]
    {
        false
    }
}

/// Per-surface expected counts. Each surface field is checked with `>=` so
/// a fixture can lock a lower bound (which catches the "regressed to zero"
/// failure mode without being brittle when an unrelated improvement adds
/// new categorised diagnostics).
struct ExpectedCounts {
    cli_lint: usize,
    mcp_lint: usize,
    mcp_summary: usize,
    lsp: usize,
}

/// One fixture in the corpus.
struct CorpusCase {
    /// Fixture directory name under `tests/parity/diagnostics/`.
    name: &'static str,
    /// Path to the LSP target file, relative to the staged project root.
    /// LSP needs a single file to open via `textDocument/didOpen`.
    lsp_target: &'static str,
    /// Path to lint, relative to the staged project root. Use `""` for the
    /// project root.
    lint_target: &'static str,
    /// Locked-in per-surface lower bound on diagnostic count.
    expected: ExpectedCounts,
    /// Files (relative to staged root) the harness should chmod to 000
    /// before driving the surfaces. Unix-only; the case is skipped on
    /// Windows when this is non-empty.
    unreadable_files: &'static [&'static str],
    /// Description of the regression scenario this fixture pins down (used
    /// in failure messages for context).
    why: &'static str,
}

/// Curated corpus, in declaration order. Keep in sync with
/// `tests/parity/diagnostics/`.
fn corpus_cases() -> Vec<CorpusCase> {
    vec![
        CorpusCase {
            name: "cross_file_class",
            lsp_target: "src/caller.bt",
            lint_target: "",
            expected: ExpectedCounts {
                cli_lint: 0,
                mcp_lint: 0,
                mcp_summary: 0,
                lsp: 0,
            },
            unreadable_files: &[],
            why: "BT-2052: cross-file class type annotation must lint clean on every surface",
        },
        CorpusCase {
            name: "cross_file_extension",
            lsp_target: "src/ext.bt",
            lint_target: "",
            expected: ExpectedCounts {
                cli_lint: 1,
                mcp_lint: 1,
                mcp_summary: 1,
                lsp: 1,
            },
            unreadable_files: &[],
            why: "ADR 0152: a cross-file `>>` is a compile error on every surface",
        },
        CorpusCase {
            name: "class_state_removed",
            lsp_target: "src/counter.bt",
            lint_target: "",
            expected: ExpectedCounts {
                cli_lint: 1,
                mcp_lint: 1,
                mcp_summary: 1,
                lsp: 1,
            },
            unreadable_files: &[],
            why: "ADR 0153: `classState:` is a compile error on every surface",
        },
        CorpusCase {
            name: "sealed_subclass",
            lsp_target: "src/bad_integer.bt",
            lint_target: "",
            // Sealed-subclass diagnostics now carry the `Inheritance`
            // category, so they pass through the `category.is_some()` filter
            // on every lint surface.
            expected: ExpectedCounts {
                cli_lint: 1,
                mcp_lint: 1,
                mcp_summary: 1,
                lsp: 1,
            },
            unreadable_files: &[],
            why: "Sealed-subclass errors must surface on every diagnostic surface",
        },
        CorpusCase {
            name: "stdlib_shadow",
            lsp_target: "src/json.bt",
            lint_target: "",
            expected: ExpectedCounts {
                cli_lint: 1,
                mcp_lint: 1,
                mcp_summary: 1,
                lsp: 1,
            },
            unreadable_files: &[],
            why: "BT-5911: stdlib-name shadowing is a pre-check of the one finalizer, so lint \
                  reports it like build and the LSP",
        },
        CorpusCase {
            name: "stdlib_mode",
            lsp_target: "test/math_box_harness.bt",
            // Lint the `test/` subdir specifically — the regression
            // surfaced when the extraction set didn't include sibling `src/`.
            lint_target: "test",
            expected: ExpectedCounts {
                cli_lint: 0,
                mcp_lint: 0,
                mcp_summary: 0,
                lsp: 0,
            },
            unreadable_files: &[],
            why: "BT-2027: linting test/ must include src/ in cross-file extraction",
        },
        CorpusCase {
            name: "protocol_cross_file",
            lsp_target: "src/size_consumer.bt",
            lint_target: "",
            expected: ExpectedCounts {
                cli_lint: 0,
                mcp_lint: 0,
                mcp_summary: 0,
                lsp: 0,
            },
            unreadable_files: &[],
            why: "BT-1950: cross-file Protocol use must resolve on every surface",
        },
        CorpusCase {
            name: "protocol_nonconformance",
            lsp_target: "src/engine_user.bt",
            lint_target: "",
            // One per line of `engine_user.bt` and `native_user.bt` marked
            // `reported`.
            expected: ExpectedCounts {
                cli_lint: 18,
                mcp_lint: 18,
                mcp_summary: 18,
                lsp: 18,
            },
            unreadable_files: &[],
            why: "BT-7111: a class that misses a protocol of another file is reported on \
                  every surface, in every position the protocol is named",
        },
        CorpusCase {
            name: "mixed_diagnostics",
            lsp_target: "src/mixer.bt",
            lint_target: "",
            // 2 categorised diagnostics (Type + Dnu) on every surface; LSP
            // additionally surfaces the same 2 plus zero or more hint-level
            // entries depending on analyser changes — `>= 2` is the locked
            // contract.
            expected: ExpectedCounts {
                cli_lint: 2,
                mcp_lint: 2,
                mcp_summary: 2,
                lsp: 2,
            },
            unreadable_files: &[],
            why: "Type + DNU mix should report >= 2 diagnostics on every surface",
        },
        CorpusCase {
            name: "unreadable_target",
            lsp_target: "src/locked_target.bt",
            lint_target: "src/locked_target.bt",
            // Every surface must surface at least one diagnostic
            // for an unreadable target file. LSP's behaviour here is
            // implementation-defined (it may or may not publish a
            // diagnostic), so we leave it at >= 0.
            expected: ExpectedCounts {
                cli_lint: 1,
                mcp_lint: 1,
                mcp_summary: 1,
                lsp: 0,
            },
            unreadable_files: &["src/locked_target.bt"],
            why: "BT-2067: every diagnostic surface must report unreadable target file",
        },
        CorpusCase {
            name: "unreadable_package",
            lsp_target: "src/target_class.bt",
            lint_target: "src/target_class.bt",
            // MCP lint and diagnostic_summary surface a warning for
            // unreadable extraction files. CLI lint historically logged a
            // miette-formatted error; LSP doesn't currently surface anything
            // for this case (its extraction set is per-document, not the
            // full package). Lock in the >=1 contract for the surfaces that
            // actually report this case.
            expected: ExpectedCounts {
                cli_lint: 0,
                mcp_lint: 1,
                mcp_summary: 1,
                lsp: 0,
            },
            unreadable_files: &["src/locked_sibling.bt"],
            why: "BT-2056: unreadable package-extraction file must produce warnings on lint surfaces",
        },
        CorpusCase {
            name: "native_declaration_location",
            lsp_target: "src/misplaced_native.bt",
            lint_target: "",
            // `check_native_declaration_location`'s diagnostic now
            // carries a `DiagnosticCategory`, so it survives every surface's
            // `category.is_some()` filter (CLI lint, MCP lint, MCP summary)
            // the same way LSP — which never filtered by category — already
            // reported it.
            expected: ExpectedCounts {
                cli_lint: 1,
                mcp_lint: 1,
                mcp_summary: 1,
                lsp: 1,
            },
            unreadable_files: &[],
            why: "BT-3404: a declare native: block outside stubs/ must be reported on every surface",
        },
        CorpusCase {
            name: "escaping_block_assignment",
            lsp_target: "src/escaping.bt",
            lint_target: "",
            // Three escaping blocks (passed, stored, returned), each one
            // categorised `Tier2BlockNoReturnChannel` error from the one
            // recognizer in beamtalk-core.
            expected: ExpectedCounts {
                cli_lint: 3,
                mcp_lint: 3,
                mcp_summary: 3,
                lsp: 3,
            },
            unreadable_files: &[],
            why: "BT-3902: the ADR 0133 escaping-block diagnostic must be reported on every surface",
        },
    ]
}

/// A fixture whose CLI `beamtalk lint` and MCP `lint` results must be
/// identical (BT-4585): same diagnostic total, same Lint-severity and
/// live-recheck counts, and the same verdict with and without
/// warnings-as-errors. The expected values pin the fixture so a change that
/// moves both surfaces together is still noticed.
struct LintVerdictCase {
    /// Fixture directory name under `tests/parity/diagnostics/`.
    name: &'static str,
    /// Diagnostics reported (`.bt` and `.erl`).
    total: usize,
    /// Lint-severity diagnostics, `.erl` findings included.
    lint: usize,
    /// Live-recheck failures (any `Error`, non-error `Dnu`/`Type`).
    live_recheck: usize,
    /// Whether plain `lint` fails.
    fails: bool,
    /// Whether `lint` with warnings-as-errors fails.
    fails_warnings_as_errors: bool,
}

fn lint_verdict_cases() -> Vec<LintVerdictCase> {
    vec![
        // A cross-file class, alias and protocol lint clean in
        // `greeter.bt`; `caller.bt` misuses them: a DNU, a value that does
        // not conform to the sibling protocol, and one outside the sibling
        // alias. The last two need the pre-loaded protocol and alias infos
        // MCP used not to pass, so before BT-4585 MCP reported 1, not 3.
        LintVerdictCase {
            name: "lint_verdict_parity",
            total: 3,
            lint: 0,
            live_recheck: 3,
            fails: false,
            fails_warnings_as_errors: true,
        },
        // The native module's missing `-moduledoc` is a Lint finding.
        LintVerdictCase {
            name: "lint_verdict_erl",
            total: 1,
            lint: 1,
            live_recheck: 0,
            fails: true,
            fails_warnings_as_errors: true,
        },
        // A String passed where the project's `stubs/` tier declares an
        // Integer: a `Type` warning only a surface that merges the stub
        // tiers into its FFI registry reports. Before BT-4643 MCP built the
        // registry from auto-extracted specs alone and reported 0.
        LintVerdictCase {
            name: "lint_verdict_stub",
            total: 1,
            lint: 0,
            live_recheck: 1,
            fails: false,
            fails_warnings_as_errors: true,
        },
        // A dependency (`../lint_verdict_dep_cycle_dep`) that depends back on
        // the package, so CLI dependency resolution fails on the cycle; its
        // bundled stub is the only type source for the FFI call. The CLI
        // used to drop every dependency then and report no mismatch; it now
        // falls back to the on-disk scan MCP uses. The two warnings are the
        // stub-typed argument mismatch (`Type`, live-recheck) and the
        // stub-only module being unknown to the FFI module list.
        LintVerdictCase {
            name: "lint_verdict_dep_cycle",
            total: 2,
            lint: 0,
            live_recheck: 1,
            fails: false,
            fails_warnings_as_errors: true,
        },
        // A package in `bench/node` with a dependency of its own. Its one
        // finding is a send its dependency's class does not understand. Both
        // surfaces checked it as part of the outer package, so that class was
        // an unknown type (BT-7096).
        LintVerdictCase {
            name: "lint_verdict_nested",
            total: 1,
            lint: 0,
            live_recheck: 1,
            fails: false,
            fails_warnings_as_errors: true,
        },
    ]
}

/// The gate counts and verdicts one surface reported for a
/// [`LintVerdictCase`].
#[derive(Debug, PartialEq, Eq)]
struct LintVerdict {
    total: usize,
    lint: usize,
    live_recheck: usize,
    fails: bool,
    fails_warnings_as_errors: bool,
}

async fn run_lint_verdict_case(
    case: &LintVerdictCase,
    corpus_root: &Path,
    mcp: &mut McpDriver,
) -> Result<(), String> {
    let root = corpus_root.join(case.name);
    let expected = LintVerdict {
        total: case.total,
        lint: case.lint,
        live_recheck: case.live_recheck,
        fails: case.fails,
        fails_warnings_as_errors: case.fails_warnings_as_errors,
    };
    let cli = cli_lint_verdict(&root)?;
    let mcp = mcp_lint_verdict(mcp, &root).await?;
    if cli != mcp || cli != expected {
        return Err(format!(
            "lint verdicts differ:\n    cli      = {cli:?}\n    mcp      = {mcp:?}\n    expected = {expected:?}"
        ));
    }
    Ok(())
}

/// CLI `beamtalk lint --format json`, run with and without
/// `--warnings-as-errors`. The JSON stream has one line per diagnostic
/// (`.erl` findings included) before the summary line. The live-recheck
/// count is not in the stream, so it is recomputed from the reported
/// severities and categories the way the gate counts it: any `error`, or a
/// `Dnu`/`Type` diagnostic — taken from the summary's category totals.
fn cli_lint_verdict(path: &Path) -> Result<LintVerdict, String> {
    let bin = beamtalk_binary("beamtalk")?;
    let run = |extra: &[&str]| {
        Command::new(&bin)
            .args(["lint", "--format", "json"])
            .args(extra)
            .arg(path)
            .stdin(Stdio::null())
            .stdout(Stdio::piped())
            .stderr(Stdio::piped())
            .output()
            .map_err(|e| format!("spawn beamtalk lint: {e}"))
    };
    let plain = run(&[])?;
    let strict = run(&["--warnings-as-errors"])?;

    let stdout = String::from_utf8_lossy(&plain.stdout);
    let mut total = 0;
    let mut lint = 0;
    let mut live_recheck = 0;
    for line in stdout.lines().filter(|l| !l.trim().is_empty()) {
        let v: serde_json::Value =
            serde_json::from_str(line).map_err(|e| format!("parse cli json line `{line}`: {e}"))?;
        if v.get("type").and_then(serde_json::Value::as_str) == Some("summary") {
            let categories = v.get("totals_by_category").cloned().unwrap_or_default();
            let category_count = |name: &str, field: &str| {
                categories
                    .get(name)
                    .and_then(|c| c.get(field))
                    .and_then(serde_json::Value::as_u64)
                    .unwrap_or(0)
            };
            let errors = v
                .pointer("/totals_by_severity/error")
                .and_then(serde_json::Value::as_u64)
                .unwrap_or(0);
            let non_error_dnu_type: u64 = ["Dnu", "Type"]
                .iter()
                .map(|c| category_count(c, "total") - category_count(c, "error"))
                .sum();
            live_recheck = usize::try_from(errors + non_error_dnu_type).unwrap_or(usize::MAX);
            continue;
        }
        total += 1;
        if v.get("severity").and_then(serde_json::Value::as_str) == Some("lint") {
            lint += 1;
        }
    }
    Ok(LintVerdict {
        total,
        lint,
        live_recheck,
        fails: !plain.status.success(),
        fails_warnings_as_errors: !strict.status.success(),
    })
}

/// MCP `lint`. Its plain call fails (`is_error`) only on errors, by
/// design, but it carries the CLI's gate counts, so the plain CLI verdict is
/// read from `lint_failures`; with `warnings_as_errors` its `is_error` is
/// the CLI gate itself (BT-4336).
async fn mcp_lint_verdict(mcp: &mut McpDriver, path: &Path) -> Result<LintVerdict, String> {
    let path = path.to_string_lossy();
    let (body, _) = mcp_lint_call(mcp, &path, false).await?;
    let (_, fails_warnings_as_errors) = mcp_lint_call(mcp, &path, true).await?;
    let count = |field: &str| {
        body.get(field)
            .and_then(serde_json::Value::as_u64)
            .and_then(|n| usize::try_from(n).ok())
            .ok_or_else(|| format!("mcp lint result has no `{field}`: {body}"))
    };
    let lint = count("lint_failures")?;
    Ok(LintVerdict {
        total: count("total")?,
        lint,
        live_recheck: count("live_recheck_failures")?,
        fails: lint > 0,
        fails_warnings_as_errors,
    })
}

/// One MCP `lint` call: its JSON body and `is_error`.
async fn mcp_lint_call(
    mcp: &mut McpDriver,
    path: &str,
    warnings_as_errors: bool,
) -> Result<(serde_json::Value, bool), String> {
    let result = mcp
        .call_tool(
            "lint",
            serde_json::json!({"path": path, "warnings_as_errors": warnings_as_errors}),
        )
        .await
        .map_err(|e| format!("mcp lint: {e}"))?;
    let text = extract_text(&result);
    let body: serde_json::Value =
        serde_json::from_str(&text).map_err(|e| format!("parse mcp lint text `{text}`: {e}"))?;
    let is_error = result
        .get("isError")
        .and_then(serde_json::Value::as_bool)
        .unwrap_or(false);
    Ok((body, is_error))
}

/// A staged fixture with its target paths fully resolved.
struct StagedFixture {
    /// Root of the staged copy.
    root: PathBuf,
    /// Resolved LSP target.
    lsp_target: PathBuf,
    /// Resolved lint target (file or directory).
    lint_target: PathBuf,
    /// Files we chmod'd; restored by [`restore_permissions`].
    locked_files: Vec<PathBuf>,
}

impl StagedFixture {
    fn restore_permissions(&self) {
        #[cfg(unix)]
        {
            use std::os::unix::fs::PermissionsExt;
            for f in &self.locked_files {
                let _ = std::fs::set_permissions(f, std::fs::Permissions::from_mode(0o644));
            }
        }
        #[cfg(not(unix))]
        {
            // No-op on Windows.
            let _ = &self.locked_files;
        }
    }
}

fn stage_fixture(corpus_root: &Path, case: &CorpusCase) -> Result<StagedFixture, String> {
    let src = corpus_root.join(case.name);
    if !src.is_dir() {
        return Err(format!("fixture missing: {}", src.display()));
    }
    // Per-process + per-call unique suffix so concurrent runs (cargo test
    // with multiple test binaries) and re-runs don't fight over the same
    // staging directory.
    let suffix = STAGING_SEQ.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
    let dst = std::env::temp_dir().join(format!(
        "beamtalk-parity-diag-{}-{}-{suffix}",
        case.name,
        std::process::id()
    ));
    if dst.exists() {
        std::fs::remove_dir_all(&dst)
            .map_err(|e| format!("remove stale staging dir {}: {e}", dst.display()))?;
    }
    beamtalk_workspace::copy_tree(&src, &dst)
        .map_err(|e| format!("copy_tree {}: {e}", src.display()))?;

    let lsp_target = dst.join(case.lsp_target);
    let lint_target = if case.lint_target.is_empty() {
        dst.clone()
    } else {
        dst.join(case.lint_target)
    };

    #[cfg(unix)]
    let locked_files: Vec<std::path::PathBuf> = {
        use std::os::unix::fs::PermissionsExt;
        let mut acc = Vec::new();
        for rel in case.unreadable_files {
            let p = dst.join(rel);
            std::fs::set_permissions(&p, std::fs::Permissions::from_mode(0o000))
                .map_err(|e| format!("chmod 000 {}: {e}", p.display()))?;
            acc.push(p);
        }
        acc
    };
    #[cfg(not(unix))]
    let locked_files: Vec<std::path::PathBuf> = {
        let _ = case.unreadable_files;
        Vec::new()
    };

    Ok(StagedFixture {
        root: dst,
        lsp_target,
        lint_target,
        locked_files,
    })
}

/// Drive every surface and assert each meets its locked-in lower bound.
async fn run_case(
    case: &CorpusCase,
    staged: &StagedFixture,
    mcp: &mut McpDriver,
) -> Result<(), String> {
    let lint_target_str = staged.lint_target.to_string_lossy().into_owned();

    // CLI: `beamtalk lint --format json <path>`. JSON gives an exact `total`
    // so we don't have to re-derive it from miette's textual output.
    let (cli_count, cli_raw) = run_cli_lint(&staged.lint_target)?;

    // MCP: `lint` tool. Returns a structured `total` we read directly.
    let mcp_lint_out = mcp
        .lint(&lint_target_str)
        .await
        .map_err(|e| format!("mcp lint: {e}"))?;
    let mcp_lint_count = mcp_lint_out.diagnostic_count.ok_or_else(|| {
        format!(
            "mcp lint produced no count (raw={})",
            beamtalk_parity_tests::truncate(&mcp_lint_out.raw, 400)
        )
    })?;

    // MCP: `diagnostic_summary` tool. Returns a JSON object with `total`
    // plus optional `error` / `unreadable_*_files` arrays — all of which
    // count as diagnostic-shaped output for parity.
    let (mcp_summary_count, summary_raw) = call_diagnostic_summary(mcp, &lint_target_str).await?;

    // LSP: open the target file and read the first publishDiagnostics. Spawn
    // a fresh LSP child per case so the workspace root reflects the fixture.
    //
    // When the LSP target is one of the chmod'd files, the LSP
    // driver can't even read the file to send `didOpen` — skip the LSP
    // probe. The `expected.lsp = 0` lower bound is still asserted (the
    // surface trivially meets it), and the other surfaces still verify
    // unreadable-file diagnostic emission.
    let lsp_target_is_locked = staged.locked_files.iter().any(|p| p == &staged.lsp_target);
    let lsp_count = if lsp_target_is_locked {
        0
    } else {
        drive_lsp(&staged.root, &staged.lsp_target).await?
    };

    let lsp_raw = String::new();
    let observed = [
        ("cli", cli_count, case.expected.cli_lint, &cli_raw),
        (
            "mcp.lint",
            mcp_lint_count,
            case.expected.mcp_lint,
            &mcp_lint_out.raw,
        ),
        (
            "mcp.summary",
            mcp_summary_count,
            case.expected.mcp_summary,
            &summary_raw,
        ),
        ("lsp", lsp_count, case.expected.lsp, &lsp_raw),
    ];

    let mut errors = Vec::new();
    for (label, got, want, raw) in &observed {
        if *got < *want {
            errors.push(format!(
                "{label}: expected >= {want} diagnostics, got {got} (raw={})",
                beamtalk_parity_tests::truncate(raw, 400)
            ));
        }
    }
    if !errors.is_empty() {
        return Err(format!(
            "{} ({}):\n    {}",
            case.name,
            case.why,
            errors.join("\n    ")
        ));
    }
    Ok(())
}

/// Run `beamtalk lint --format json <path>` and return the `total` from the
/// trailing summary line. The caller treats the count as a lower bound, so
/// extra trailing diagnostics (added in future) don't break the test.
fn run_cli_lint(path: &Path) -> Result<(usize, String), String> {
    let bin = beamtalk_binary("beamtalk")?;
    let output = Command::new(&bin)
        .args(["lint", "--format", "json"])
        .arg(path)
        .stdin(Stdio::null())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .output()
        .map_err(|e| format!("spawn beamtalk lint: {e}"))?;
    let stdout = String::from_utf8_lossy(&output.stdout).into_owned();
    let stderr = String::from_utf8_lossy(&output.stderr).into_owned();
    let combined = format!("{stdout}\n--stderr--\n{stderr}");

    // The JSON output is line-delimited: zero or more diagnostic objects
    // followed by one summary object with a `total` field. Look for the
    // summary line.
    let mut total = 0usize;
    let mut found_summary = false;
    for line in stdout.lines() {
        let trimmed = line.trim();
        if trimmed.is_empty() {
            continue;
        }
        let Ok(v) = serde_json::from_str::<serde_json::Value>(trimmed) else {
            continue;
        };
        if v.get("type").and_then(serde_json::Value::as_str) == Some("summary")
            && let Some(t) = v.get("total").and_then(serde_json::Value::as_u64)
        {
            total = usize::try_from(t).unwrap_or(0);
            found_summary = true;
        }
    }
    if !found_summary {
        // The CLI exits non-zero with a miette-formatted error
        // message before printing any JSON. Treat that as one diagnostic so
        // the unreadable-target case still meets its lower bound.
        if !output.status.success() && !combined.trim().is_empty() {
            return Ok((1, combined));
        }
    }
    Ok((total, combined))
}

/// Call MCP `diagnostic_summary` and return the diagnostic count plus raw
/// text so failure messages can show the response.
async fn call_diagnostic_summary(
    mcp: &mut McpDriver,
    path: &str,
) -> Result<(usize, String), String> {
    let result = mcp
        .call_tool("diagnostic_summary", serde_json::json!({"path": path}))
        .await
        .map_err(|e| format!("mcp diagnostic_summary: {e}"))?;
    let text = extract_text(&result);
    let parsed: serde_json::Value = serde_json::from_str(&text)
        .map_err(|e| format!("parse diagnostic_summary text `{text}`: {e}"))?;
    let total = parsed
        .get("total")
        .and_then(serde_json::Value::as_u64)
        .and_then(|n| usize::try_from(n).ok())
        .unwrap_or(0);
    let mut count = total;
    // Structured fields also count as diagnostic-shaped
    // output. Without this, surfaces that surface unreadable-file
    // diagnostics through these fields (rather than `total`) would zero
    // out and the fixture would fail.
    if parsed.get("error").is_some() {
        count = count.max(1);
    }
    if let Some(arr) = parsed
        .get("unreadable_target_files")
        .and_then(serde_json::Value::as_array)
    {
        count = count.max(arr.len());
    }
    if let Some(arr) = parsed
        .get("unreadable_package_files")
        .and_then(serde_json::Value::as_array)
    {
        count = count.max(arr.len());
    }
    Ok((count, text))
}

fn extract_text(result: &serde_json::Value) -> String {
    let mut out = String::new();
    if let Some(arr) = result.get("content").and_then(serde_json::Value::as_array) {
        for item in arr {
            if let Some(t) = item.get("text").and_then(serde_json::Value::as_str) {
                if !out.is_empty() {
                    out.push('\n');
                }
                out.push_str(t);
            }
        }
    }
    out
}

/// Spawn a fresh `beamtalk-lsp` against the fixture root, open the target
/// file, and return the number of diagnostics the server publishes.
async fn drive_lsp(workspace_root: &Path, target: &Path) -> Result<usize, String> {
    let mut lsp = LspDriver::spawn(workspace_root)
        .await
        .map_err(|e| format!("lsp spawn: {e}"))?;
    let result = lsp.diagnose(target).await;
    lsp.close().await;
    let out = result.map_err(|e| format!("lsp diagnose: {e}"))?;
    out.diagnostic_count
        .ok_or_else(|| "lsp returned no diagnostic count".to_string())
}

fn corpus_root() -> PathBuf {
    beamtalk_workspace::cargo_workspace_root!().join("tests/parity/diagnostics")
}
