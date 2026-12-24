// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Markdown doctest runner: run the ` ```beamtalk ` blocks of documentation pages.
//!
//! **DDD Context:** CLI / Test System
//!
//! Every ` ```beamtalk ` block of a page is run, in document order, in one REPL
//! session per page (so variables and classes carry from block to block), and
//! each `// =>` is compared with what the REPL prints. A block is excluded only
//! by a `<!-- btskip: reason -->` marker on the line before its fence. The
//! block rules (marker, units, assertions) live in [`super::doc_blocks`], the
//! session in [`super::doc_repl`].
//!
//! ## Stdlib `///` examples (BT-6176)
//!
//! With `--doc-comments` the paths are `.bt` files (or directories of them) and the
//! blocks are the ` ```beamtalk ` fences of their `///` comments, under the same
//! rules: an unmarked block is run, `/// <!-- btskip: reason -->` on the line before
//! the fence excludes it, `// =>` is the REPL display. Two things differ. Only a block
//! with a `// =>` line is an example (a block that merely shows a definition has
//! nothing to check). And each block gets a session of its own, so one example's
//! bindings never leak into the next; the receivers an example needs come from the
//! `.bt` files of `--fixtures DIR`, loaded into every session.
//!
//! The number of not-run blocks is printed per page and in total. With
//! `--skip-budget FILE` it is also a ratchet: a page whose count differs from
//! its budget line fails the run, so the count can only go down by editing the
//! file in the same change.
//!
//! ## Fixture support
//!
//! Markdown chapters can declare companion `.bt` fixture files with an HTML comment:
//!
//! ```markdown
//! <!-- btfixture: fixtures/point.bt -->
//! ```
//!
//! The runner resolves the path relative to the markdown file and loads the
//! fixture into the page's session. Fixture files that contain `TestCase subclass:`
//! are also run as `BUnit` test suites.
//!
//! ## Chapter-embedded test classes
//!
//! A ` ```beamtalk ` block in the chapter that defines a `TestCase subclass:` is itself
//! compiled and run (BT-3932): each top-level class is staged to `<ClassName>.bt` and
//! loaded, so the chapter text is the single source of truth. Mark an illustrative,
//! non-compilable one with `<!-- btskip: reason -->`.

use super::doc_blocks::{self, DocBlock};
use super::doc_repl;
use super::test_stdlib::{
    CompiledTestFile, TestRunOptions, compile_erl_files, erlang_atom, report_results,
    run_all_eunit_tests,
};
use crate::beam_compiler::escape_erlang_string;
use crate::commands::fixture::FixtureCompiler;
use crate::commands::util;
use beamtalk_cli::env::Env;
use beamtalk_process::{errln, outln};
use camino::{Utf8Path, Utf8PathBuf};
use miette::{Context, IntoDiagnostic, Result};
use std::collections::BTreeMap;
use std::fs;
use std::sync::Arc;
use tracing::{info, instrument};

// ──────────────────────────────────────────────────────────────────────────
// Markdown extraction
// ──────────────────────────────────────────────────────────────────────────

/// Return `true` if a block defines a `BUnit` test class (`TestCase subclass:` at line start).
fn is_testcase_block(block: &str) -> bool {
    block.lines().any(|l| l.starts_with("TestCase subclass:"))
}

/// Class name declared by a top-level `Super subclass: Name ...` line, if `line` is one.
fn class_decl_name(line: &str) -> Option<&str> {
    if line.starts_with(char::is_whitespace) {
        return None;
    }
    let (_, rest) = line.split_once(" subclass: ")?;
    let name = rest.split_whitespace().next()?;
    let name = name.split('(').next().unwrap_or(name);
    (!name.is_empty()).then_some(name)
}

/// Split a block into one `(class_name, source)` entry per top-level class.
///
/// The compiler accepts one class per file, so a chapter block that defines a helper class
/// next to its `TestCase` is staged as several files.
fn split_top_level_classes(block: &str) -> Vec<(String, String)> {
    let mut out: Vec<(String, String)> = Vec::new();
    for line in block.lines() {
        if let Some(name) = class_decl_name(line) {
            out.push((name.to_string(), String::new()));
        }
        if let Some((_, src)) = out.last_mut() {
            src.push_str(line);
            src.push('\n');
        }
    }
    out
}

/// Extract the chapter-embedded ` ```beamtalk ` blocks that define a `TestCase subclass:`.
///
/// The chapter text is the single source of truth for its test classes: each block is
/// returned as `(class_name, source)` so the runner can compile and run it directly
/// (BT-3932) instead of keeping a hand-maintained fixture copy that drifts.
pub(crate) fn extract_testcase_blocks(blocks: &[DocBlock]) -> Vec<(String, String)> {
    blocks
        .iter()
        .filter(|b| b.skip.is_none() && is_testcase_block(&b.text))
        .flat_map(|b| split_top_level_classes(&b.text))
        .collect()
}

/// What a page's blocks come to: the units to run, and the not-run blocks.
#[derive(Debug, Default)]
struct PagePlan {
    /// Units of every run block, in document order, grouped by session: one group for
    /// the whole page, or (doc comments) one per block.
    groups: Vec<Vec<doc_blocks::Unit>>,
    /// `(line, reason)` of every block excluded by a marker.
    not_run: Vec<(usize, String)>,
    /// Doc comments only: blocks with no `// =>` line, which are neither run nor in `not_run`.
    /// Counted so that deleting an example's assertion cannot drop it from the suite unseen;
    /// ratcheted under the budget key `<file>#unasserted`.
    unasserted: usize,
    /// Blocks run through the `BUnit` path instead (counted as run).
    testcase_blocks: usize,
    /// Run blocks, including `BUnit` ones.
    run_blocks: usize,
}

/// `true` when a block has a `// =>` line (inline or on its own line).
fn has_assertion(text: &str) -> bool {
    text.lines().any(|l| {
        l.trim_start().starts_with("// =>") || util::find_assertion_marker_pos(l).is_some()
    })
}

/// Sort a page's blocks into run and not-run. A marker without a reason is an error.
fn plan_page(blocks: &[DocBlock], page: &Utf8Path, source: doc_blocks::Source) -> Result<PagePlan> {
    let per_block = source == doc_blocks::Source::DocComments;
    let mut plan = PagePlan::default();
    for block in blocks {
        if let Some(marker) = &block.skip {
            if marker.reason.is_empty() {
                miette::bail!(
                    "{page}:{}: `<!-- btskip -->` needs a reason: write `<!-- btskip: why this \
                     block is not run -->`",
                    block.first_line.saturating_sub(2).max(1)
                );
            }
            if !per_block || has_assertion(&block.text) {
                plan.not_run.push((block.first_line, marker.reason.clone()));
            } else {
                plan.unasserted += 1;
            }
            continue;
        }
        if per_block && !has_assertion(&block.text) {
            plan.unasserted += 1; // shows a definition or a call, nothing to check
            continue;
        }
        plan.run_blocks += 1;
        if !per_block && is_testcase_block(&block.text) {
            plan.testcase_blocks += 1;
        } else if per_block {
            plan.groups.push(doc_blocks::parse_units(block));
        } else {
            if plan.groups.is_empty() {
                plan.groups.push(Vec::new());
            }
            plan.groups[0].extend(doc_blocks::parse_units(block));
        }
    }
    Ok(plan)
}

// ──────────────────────────────────────────────────────────────────────────
// Fixture support
// ──────────────────────────────────────────────────────────────────────────

/// Extract `<!-- btfixture: rel/path.bt -->` declarations from markdown content.
///
/// Returns paths as written (relative to the markdown file's directory).
fn extract_fixture_paths(content: &str) -> Vec<String> {
    content
        .lines()
        .filter_map(|line| {
            line.trim()
                .strip_prefix("<!-- btfixture:")
                .and_then(|r| r.strip_suffix("-->"))
                .map(|p| p.trim().to_string())
                .filter(|p| !p.is_empty())
        })
        .collect()
}

/// Returns `true` if Beamtalk source defines at least one `TestCase subclass:`.
fn has_bunit_tests(content: &str) -> bool {
    content.contains("TestCase subclass:")
}

// ──────────────────────────────────────────────────────────────────────────
// File discovery
// ──────────────────────────────────────────────────────────────────────────

/// Find the pages under `path`: `.md` files directly inside a directory, or for
/// doc comments every `.bt` file below it, as a package's `src` nests them.
///
/// If `path` is a single such file, returns just that file. Sorted.
fn find_page_files(path: &Utf8Path, source: doc_blocks::Source) -> Result<Vec<Utf8PathBuf>> {
    match source {
        doc_blocks::Source::Markdown => util::find_files(path, &["md"]),
        // Not into `_build`, where the dependencies' sources are checked out.
        doc_blocks::Source::DocComments => {
            beamtalk_core::file_walker::FileWalker::source_files().walk(path)
        }
    }
}

// ──────────────────────────────────────────────────────────────────────────
// Main entry point
// ──────────────────────────────────────────────────────────────────────────

/// A `BUnit` fixture file discovered via `<!-- btfixture: ... -->`.
struct BunitFixture {
    /// The markdown file that declared this fixture.
    source_md: Utf8PathBuf,
    /// Absolute path to the `.bt` fixture file.
    fixture_path: Utf8PathBuf,
}

/// One Markdown page, ready to run.
struct Page {
    md: Utf8PathBuf,
    plan: PagePlan,
    /// Absolute `.bt` files to load into the page's session before its units.
    loads: Vec<Utf8PathBuf>,
    /// Doc comments only: the built package the file belongs to.
    package: Option<Arc<doc_repl::DocPackage>>,
}

/// Plan every page: read it, sort its blocks, resolve and stage its fixtures.
fn plan_pages(
    md_files: &[Utf8PathBuf],
    stage_dir: &Utf8Path,
    source: doc_blocks::Source,
    doc_fixtures: &[Utf8PathBuf],
) -> Result<(Vec<Page>, Vec<BunitFixture>)> {
    let mut pages = Vec::new();
    let mut bunit_fixtures: Vec<BunitFixture> = Vec::new();

    for md_file in md_files {
        let content = fs::read_to_string(md_file)
            .into_diagnostic()
            .wrap_err_with(|| format!("Failed to read '{md_file}'"))?;
        let blocks = doc_blocks::extract_blocks(&content, source, md_file.as_str())?;
        let plan = plan_page(&blocks, md_file, source)?;
        let md_dir = md_file.parent().unwrap_or(Utf8Path::new("."));

        // Doc comments: the named fixtures are the page's only loads.
        if source == doc_blocks::Source::DocComments {
            pages.push(Page {
                md: md_file.clone(),
                plan,
                loads: doc_fixtures.to_vec(),
                package: None,
            });
            continue;
        }
        let mut loads: Vec<Utf8PathBuf> = Vec::new();
        for rel_path in extract_fixture_paths(&content) {
            let fixture_path = md_dir.join(&rel_path);
            if !fixture_path.exists() {
                miette::bail!(
                    "btfixture '{rel_path}' declared in '{md_file}' not found \
                     (resolved to '{fixture_path}')"
                );
            }
            // Canonicalise so the path works regardless of CWD at compile time.
            let abs_path = beamtalk_core::paths::canonicalize_utf8(&fixture_path)
                .into_diagnostic()
                .wrap_err_with(|| {
                    format!("Failed to canonicalise fixture path '{fixture_path}'")
                })?;
            let fixture_src = fs::read_to_string(&abs_path)
                .into_diagnostic()
                .wrap_err_with(|| format!("Failed to read fixture '{abs_path}'"))?;
            if has_bunit_tests(&fixture_src) {
                bunit_fixtures.push(BunitFixture {
                    source_md: md_file.clone(),
                    fixture_path: abs_path.clone(),
                });
            }
            loads.push(abs_path);
        }

        // Chapter-embedded `TestCase subclass:` blocks are compiled and run directly.
        let chapter_stage = stage_dir.join(format!("chapter_fixtures_{}", pages.len()));
        for (class_name, source) in extract_testcase_blocks(&blocks) {
            fs::create_dir_all(chapter_stage.as_std_path())
                .into_diagnostic()
                .wrap_err("Failed to create chapter fixture staging directory")?;
            let path = chapter_stage.join(format!("{class_name}.bt"));
            let header =
                "// Copyright 2026 James Casey\n// SPDX-License-Identifier: Apache-2.0\n\n";
            fs::write(&path, format!("{header}{source}"))
                .into_diagnostic()
                .wrap_err_with(|| format!("Failed to write chapter test class '{class_name}'"))?;
            if has_bunit_tests(&source) {
                bunit_fixtures.push(BunitFixture {
                    source_md: md_file.clone(),
                    fixture_path: path.clone(),
                });
            }
            loads.push(path);
        }
        pages.push(Page {
            md: md_file.clone(),
            plan,
            loads,
            package: None,
        });
    }

    bunit_fixtures.sort_by(|a, b| a.fixture_path.cmp(&b.fixture_path));
    bunit_fixtures.dedup_by(|a, b| a.fixture_path == b.fixture_path);
    Ok((pages, bunit_fixtures))
}

/// Erlang source of the `EUnit` wrapper that runs one `BUnit` fixture class.
///
/// The fixture's class module is already loaded (it is `@load`ed by the
/// chapter's btscript), so the wrapper only hands the class to
/// `beamtalk_test_runner:run_class_for_eunit/2`, which runs it through the
/// `BUnit` runner and prints the `FAIL`/`RESULTS:` lines `parse_eunit_output` reads.
fn bunit_eunit_wrapper(eunit_module: &str, class_name: &str, fixture_path: &str) -> String {
    let module = erlang_atom(eunit_module);
    let test_fn = erlang_atom(&format!("{eunit_module}_test_"));
    let class = erlang_atom(class_name);
    let fixture = escape_erlang_string(fixture_path);
    format!(
        "%% Generated by beamtalk test-docs from \"{fixture}\"\n\
         -module({module}).\n\
         -include_lib(\"eunit/include/eunit.hrl\").\n\
         \n\
         {test_fn}() ->\n\
         \x20   {{timeout, 120, fun() ->\n\
         \x20       beamtalk_test_runner:run_class_for_eunit({module}, {class})\n\
         \x20   end}}.\n"
    )
}

/// Generate `EUnit` wrappers for `BUnit` fixture files so they can be run by `EUnit`.
///
/// `BUnit` `.bt` files compile to Beamtalk class modules (via `compile_fixture`),
/// but `EUnit` needs a wrapper that runs the class's test methods. This
/// function discovers `TestCase` subclasses in each fixture, writes one
/// [`bunit_eunit_wrapper`] `.erl` per class, and registers it for compilation
/// and execution.
fn generate_bunit_wrappers(
    bunit_fixtures: &[BunitFixture],
    build_dir: &Utf8Path,
    all_erl_files: &mut Vec<Utf8PathBuf>,
    compiled_files: &mut Vec<CompiledTestFile>,
) -> Result<()> {
    for fixture in bunit_fixtures {
        let (test_classes, _loads) = super::test::discover_test_classes(&fixture.fixture_path)
            .wrap_err_with(|| {
                format!(
                    "Failed to discover test classes in '{}'",
                    fixture.fixture_path
                )
            })?;

        for test_class in &test_classes {
            let eunit_module = format!("{}_tests", test_class.module_name);
            let erl_source = bunit_eunit_wrapper(
                &eunit_module,
                &test_class.class_name,
                fixture.fixture_path.as_str(),
            );
            let erl_file = build_dir.join(format!("{eunit_module}.erl"));
            fs::write(&erl_file, &erl_source)
                .into_diagnostic()
                .wrap_err_with(|| format!("Failed to write EUnit wrapper for '{eunit_module}'"))?;
            all_erl_files.push(erl_file);
            compiled_files.push(CompiledTestFile {
                source_file: fixture.source_md.clone(),
                module_name: eunit_module,
                assertion_count: test_class.test_methods.len(),
            });
        }
    }
    Ok(())
}

/// Budget key suffix for the count of blocks without a `// =>` line (doc comments).
const UNASSERTED_SUFFIX: &str = "#unasserted";

/// The not-run budget: `path<TAB>count` per line, `#` comments.
///
/// A page missing from the file has a budget of 0.
fn read_skip_budget(file: &str) -> Result<BTreeMap<String, usize>> {
    let text = fs::read_to_string(file)
        .into_diagnostic()
        .wrap_err_with(|| format!("Failed to read skip budget '{file}'"))?;
    let mut budget = BTreeMap::new();
    for (i, line) in text.lines().enumerate() {
        let line = line.trim();
        if line.is_empty() || line.starts_with('#') {
            continue;
        }
        let (path, count) = line
            .rsplit_once(char::is_whitespace)
            .and_then(|(p, c)| Some((p.trim(), c.trim().parse::<usize>().ok()?)))
            .ok_or_else(|| {
                miette::miette!("{file}:{}: expected `<page path><TAB><count>`", i + 1)
            })?;
        budget.insert(path.to_string(), count);
    }
    Ok(budget)
}

/// Lexically normalise a requested path to the form the budget keys use: no `./` prefix,
/// no `//`, no trailing `/`; an empty result is `.` (everything).
fn normalise_path(path: &str) -> String {
    let parts: Vec<&str> = path
        .split('/')
        .filter(|c| !c.is_empty() && *c != ".")
        .collect();
    if parts.is_empty() {
        ".".to_string()
    } else {
        parts.join("/")
    }
}

/// Compare each page's not-run count with its budget line; both directions fail,
/// so the budget file can only shrink in the change that removes a marker.
fn check_skip_budget(
    pages: &[Page],
    budget: &BTreeMap<String, usize>,
    requested: &[String],
    full_run: bool,
) -> Vec<String> {
    let mut problems = Vec::new();
    // A line for a page that was not run (renamed, deleted, or with no blocks left)
    // would otherwise sit in the file forever, silently allowing nothing. Only lines under
    // a requested path are judged: running one file must not flag every other file's line.
    // A full run (the recipe that owns the budget file) judges every line, so a line for a
    // page that is no longer requested or no longer exists fails too.
    let requested: Vec<String> = requested.iter().map(|r| normalise_path(r)).collect();
    for key in budget.keys() {
        let path = key.strip_suffix(UNASSERTED_SUFFIX).unwrap_or(key);
        let requested_here = full_run
            || requested
                .iter()
                .any(|r| r == "." || path == r || path.starts_with(&format!("{r}/")));
        if requested_here && !pages.iter().any(|p| p.md.as_str() == path) {
            problems.push(format!(
                "{path}: the skip budget has a line for a page that was not run (renamed, \
                 deleted or without examples): remove the line."
            ));
        }
    }
    for page in pages {
        let counts = [
            (
                page.plan.not_run.len(),
                page.md.to_string(),
                "marked `btskip`",
            ),
            (
                page.plan.unasserted,
                format!("{}{UNASSERTED_SUFFIX}", page.md),
                "without a `// =>` line (not run)",
            ),
        ];
        for (have, key, what) in counts {
            let allowed = budget.get(&key).copied().unwrap_or(0);
            if have > allowed {
                problems.push(format!(
                    "{key}: {have} blocks are {what} but the budget allows {allowed}. Make the \
                     example run, or raise the budget in the skip-budget file in this change and \
                     say why in review.",
                ));
            } else if have < allowed {
                problems.push(format!(
                    "{key}: only {have} blocks are {what} but the budget says {allowed}: lower \
                     the budget to {have}.",
                ));
            }
        }
    }
    problems
}

/// Run doctests extracted from Markdown files.
///
/// For each `.md` file found in each of `paths`:
/// 1. Extract every ` ```beamtalk ` block; those preceded by `<!-- btskip: reason -->` are
///    not run and are counted.
/// 2. Evaluate the rest, in order, in one REPL session per page, comparing `// =>` with
///    the REPL's display.
/// 3. Run `BUnit` test classes embedded in or declared by the page through `EUnit`.
///
/// Files with no ` ```beamtalk ` blocks are skipped silently.
#[instrument(skip_all)]
pub fn run_tests(
    env: &Env,
    paths: &[String],
    skip_budget: Option<&str>,
    full_budget: bool,
    doc_comments: bool,
    fixtures_dir: Option<&str>,
    opts: &TestRunOptions,
) -> Result<()> {
    info!("Starting doctest run");
    let source = if doc_comments {
        doc_blocks::Source::DocComments
    } else {
        doc_blocks::Source::Markdown
    };
    let doc_fixtures = match fixtures_dir {
        Some(dir) => find_doc_fixtures(Utf8Path::new(dir))?,
        None => Vec::new(),
    };

    let mut md_files: Vec<Utf8PathBuf> = Vec::new();
    for path in paths {
        let test_path = Utf8PathBuf::from(path);
        if !test_path.exists() {
            miette::bail!("Path '{}' not found", test_path);
        }
        for md in find_page_files(&test_path, source)? {
            if !md_files.contains(&md) {
                md_files.push(md);
            }
        }
    }
    if md_files.is_empty() {
        outln!("No doc pages found in '{}'", paths.join("', '"));
        return Ok(());
    }

    // Temporary build directory for BUnit fixtures and staged chapter classes.
    let temp_dir = tempfile::tempdir()
        .into_diagnostic()
        .wrap_err("Failed to create temporary directory")?;
    let build_dir = Utf8PathBuf::from_path_buf(temp_dir.path().to_path_buf())
        .map_err(|_| miette::miette!("Non-UTF-8 temp directory path"))?;
    let stage_dir = build_dir.join("stage");
    fs::create_dir_all(stage_dir.as_std_path())
        .into_diagnostic()
        .wrap_err("Failed to create staging directory")?;

    let (pages, bunit_fixtures) = plan_pages(&md_files, &stage_dir, source, &doc_fixtures)?;
    let pages = pages_with_blocks(env, pages, source)?;

    let mut problems: Vec<String> = Vec::new();
    let mut failed_units = 0usize;
    let mut passed_units = 0usize;

    // Phase 1: evaluate every run block of a page on a node of its own, so a class one
    // page defines (a `Counter` of its own shape) never leaks into another page.
    let runnable: Vec<&Page> = pages
        .iter()
        .filter(|p| p.plan.groups.iter().any(|g| !g.is_empty()))
        .collect();
    if !runnable.is_empty() && !opts.quiet {
        outln!(
            "Running the documentation examples of {} page(s) on workspace nodes...",
            runnable.len()
        );
    }
    for outcome in run_pages_in_parallel(env, &runnable) {
        match outcome {
            PageOutcome::Ran(results) => {
                passed_units += results.passed;
                failed_units += results.failures.len();
                problems.extend(results.failures);
            }
            PageOutcome::Broken(problem) => problems.push(problem),
        }
    }

    // Phase 2: the BUnit fixtures of every page, through EUnit.
    let bunit_summary = match run_bunit_fixtures(env, &pages, &bunit_fixtures, &build_dir, opts) {
        Ok(summary) => summary,
        Err(e) => {
            problems.push(format!("BUnit test classes: {e}"));
            String::new()
        }
    };

    // Not-run report and ratchet.
    let total_not_run: usize = pages.iter().map(|p| p.plan.not_run.len()).sum();
    let total_run: usize = pages.iter().map(|p| p.plan.run_blocks).sum();
    if !opts.quiet {
        for page in &pages {
            for (line, reason) in &page.plan.not_run {
                outln!("  not run: {}:{line}: {reason}", page.md);
            }
        }
    }
    if let Some(file) = skip_budget {
        let budget = read_skip_budget(file)?;
        problems.extend(check_skip_budget(&pages, &budget, paths, full_budget));
    }

    outln!(
        "Doc blocks: {total_run} run ({passed_units} checked expressions passed{bunit_summary}), \
         {total_not_run} not run (marked `btskip`) in {} page(s)",
        pages.len()
    );
    outln!("not-run blocks: {total_not_run}");

    if problems.is_empty() {
        return Ok(());
    }
    for problem in &problems {
        errln!("FAIL {problem}");
    }
    miette::bail!(
        "{} documentation problem(s) ({failed_units} failing expression(s))",
        problems.len()
    )
}

/// What running one page's units came to.
enum PageOutcome {
    /// The units ran; some may have failed.
    Ran(doc_repl::UnitResults),
    /// The node, session or a fixture load failed before the units could run.
    Broken(String),
}

/// Run one page on a fresh node: start it, then evaluate each group of units in a session
/// of its own (fresh bindings), with the page's fixtures loaded first.
fn run_page(env: &Env, page: &Page) -> PageOutcome {
    let attempt = || -> Result<doc_repl::UnitResults> {
        let node = doc_repl::DocNode::start(env, page.package.as_deref())?;
        let mut total = doc_repl::UnitResults::default();
        for group in page.plan.groups.iter().filter(|g| !g.is_empty()) {
            let mut client = node.session()?;
            for load in &page.loads {
                doc_repl::load_file(&mut client, load.as_str())
                    .wrap_err_with(|| format!("{}", page.md))?;
            }
            let results = doc_repl::run_units(&mut client, page.md.as_str(), group);
            total.passed += results.passed;
            total.failures.extend(results.failures);
        }
        Ok(total)
    };
    match attempt() {
        Ok(results) => PageOutcome::Ran(results),
        Err(e) => PageOutcome::Broken(format!("{}: {e:#}", page.md)),
    }
}

/// The `.bt` fixture files of `dir` (the named receivers of `--doc-comments` examples),
/// absolute and sorted.
fn find_doc_fixtures(dir: &Utf8Path) -> Result<Vec<Utf8PathBuf>> {
    let files = util::find_files(dir, &["bt"])?;
    if files.is_empty() {
        miette::bail!("no fixture .bt files in '{dir}'");
    }
    files
        .iter()
        .map(|f| {
            beamtalk_core::paths::canonicalize_utf8(f)
                .into_diagnostic()
                .wrap_err_with(|| format!("Failed to canonicalise fixture '{f}'"))
        })
        .collect()
}

/// The pages with a block to report on, and for doc comments their packages built.
fn pages_with_blocks(env: &Env, pages: Vec<Page>, source: doc_blocks::Source) -> Result<Vec<Page>> {
    let mut pages: Vec<Page> = pages
        .into_iter()
        .filter(|p| p.plan.run_blocks + p.plan.not_run.len() + p.plan.unasserted > 0)
        .collect();
    if source == doc_blocks::Source::DocComments {
        build_page_packages(env, &mut pages)?;
    }
    Ok(pages)
}

/// Compile the package (and dependencies) of every page that has an example to
/// run, as `beamtalk test` does, and give the page its classes. A file under no
/// `beamtalk.toml` (the standard library's) keeps to the fixtures.
fn build_page_packages(env: &Env, pages: &mut [Page]) -> Result<()> {
    let mut built: BTreeMap<Utf8PathBuf, Arc<doc_repl::DocPackage>> = BTreeMap::new();
    for page in pages {
        if page.plan.groups.iter().all(Vec::is_empty) {
            continue;
        }
        let Some(root) = super::test::canonical_package_root(&page.md) else {
            continue;
        };
        let package = if let Some(package) = built.get(&root) {
            Arc::clone(package)
        } else {
            let manifest = beamtalk_package::manifest::find_manifest(&root)
                .map_err(|e| super::deps::toolchain::explain_manifest_error(env, &root, e))?;
            let Some(manifest) = manifest else { continue };
            super::build::build_for_tests(
                env,
                root.as_str(),
                &beamtalk_core::CompilerOptions::default(),
            )
            .wrap_err_with(|| format!("Failed to build package '{}'", manifest.name))?;
            let package = Arc::new(doc_repl::DocPackage {
                name: manifest.name,
                built: super::test::BuiltPackage::read(&root)?,
            });
            built.insert(root, Arc::clone(&package));
            package
        };
        page.package = Some(package);
    }
    Ok(())
}

/// Run `pages` on up to four threads at once, answering outcomes in page order.
fn run_pages_in_parallel(env: &Env, pages: &[&Page]) -> Vec<PageOutcome> {
    let next = std::sync::atomic::AtomicUsize::new(0);
    let slots: Vec<std::sync::Mutex<Option<PageOutcome>>> =
        pages.iter().map(|_| std::sync::Mutex::new(None)).collect();
    let workers = std::thread::available_parallelism()
        .map_or(1, std::num::NonZero::get)
        .min(4)
        .min(pages.len().max(1));
    std::thread::scope(|scope| {
        for _ in 0..workers {
            scope.spawn(|| {
                loop {
                    let i = next.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
                    let Some(page) = pages.get(i) else { break };
                    let outcome = run_page(env, page);
                    if let Ok(mut slot) = slots[i].lock() {
                        *slot = Some(outcome);
                    }
                }
            });
        }
    });
    slots
        .into_iter()
        .zip(pages)
        .map(|(slot, page)| {
            slot.into_inner().ok().flatten().unwrap_or_else(|| {
                PageOutcome::Broken(format!("{}: page worker panicked", page.md))
            })
        })
        .collect()
}

/// Compile and run the `BUnit` classes declared by the pages; returns a note for the summary line.
fn run_bunit_fixtures(
    env: &Env,
    pages: &[Page],
    bunit_fixtures: &[BunitFixture],
    build_dir: &Utf8Path,
    opts: &TestRunOptions,
) -> Result<String> {
    if bunit_fixtures.is_empty() {
        return Ok(String::new());
    }
    // A sibling `src/` alias a doctest btfixture field is typed with needs the same
    // pre-loading as `test_stdlib::run_tests` (BT-3563).
    let pre_loaded_aliases = pages
        .iter()
        .filter_map(|p| p.md.parent())
        .map(crate::commands::build::collect_sibling_src_alias_infos)
        .next()
        .unwrap_or_default();
    let fixtures = FixtureCompiler::bootstrap(
        build_dir,
        opts.no_warnings,
        opts.warnings_as_errors,
        &pre_loaded_aliases,
        None,
    );

    // Every fixture the pages load must be compiled: a BUnit class may use a helper class.
    let mut fixture_modules: Vec<String> = Vec::new();
    for page in pages {
        if !bunit_fixtures.iter().any(|f| f.source_md == page.md) {
            continue;
        }
        for load in &page.loads {
            fixture_modules.push(
                fixtures
                    .compile_fixture(load)
                    .wrap_err_with(|| format!("Failed to compile fixture for '{}'", page.md))?,
            );
        }
    }
    fixture_modules.sort();
    fixture_modules.dedup();

    let mut compiled_files: Vec<CompiledTestFile> = Vec::new();
    let mut all_erl_files: Vec<Utf8PathBuf> = Vec::new();
    generate_bunit_wrappers(
        bunit_fixtures,
        build_dir,
        &mut all_erl_files,
        &mut compiled_files,
    )?;
    compile_erl_files(&all_erl_files, build_dir)?;

    let test_module_names: Vec<&str> = compiled_files
        .iter()
        .map(|f| f.module_name.as_str())
        .collect();
    let total_tests: usize = compiled_files.iter().map(|f| f.assertion_count).sum();
    let eunit_result = run_all_eunit_tests(
        env,
        &test_module_names,
        &fixture_modules,
        build_dir,
        opts.verbose,
    )?;
    report_results(
        &compiled_files,
        &eunit_result,
        bunit_fixtures.len(),
        total_tests,
        opts.quiet,
    )?;
    Ok(format!(", {total_tests} BUnit tests passed"))
}

// ──────────────────────────────────────────────────────────────────────────
// Unit tests
// ──────────────────────────────────────────────────────────────────────────

#[cfg(test)]
mod tests {
    use super::*;

    // ── bunit_eunit_wrapper ────────────────────────────────────────────────

    #[test]
    fn test_bunit_wrapper_runs_class_through_bunit_runner() {
        let erl = bunit_eunit_wrapper(
            "bt@ch12custom_errors_tests",
            "Ch12CustomErrors",
            "/docs/learning/fixtures/ch12custom_errors.bt",
        );
        assert!(erl.contains("-module('bt@ch12custom_errors_tests')."));
        // The test function name contains `@`, so it must be a quoted atom.
        assert!(erl.contains("'bt@ch12custom_errors_tests_test_'() ->"));
        assert!(erl.contains(
            "beamtalk_test_runner:run_class_for_eunit('bt@ch12custom_errors_tests', \
             'Ch12CustomErrors')"
        ));
    }

    // ── plan_page ──────────────────────────────────────────────────────────

    fn plan(md: &str) -> Result<PagePlan> {
        plan_page(
            &doc_blocks::extract_blocks(md, doc_blocks::Source::Markdown, "t.md").unwrap(),
            Utf8Path::new("t.md"),
            doc_blocks::Source::Markdown,
        )
    }

    #[test]
    fn test_extract_testcase_blocks_splits_classes_and_honours_skip() {
        let md = "```beamtalk\nValue subclass: Money\n  field: a = 0\n\nTestCase subclass: MoneyTest\n  testA => 1\n```\n\n<!-- btskip: sketch -->\n```beamtalk\nTestCase subclass: Sketch\n  testB => ...\n```\n\n```beamtalk\n1 + 1  // => 2\n```\n";
        let blocks = doc_blocks::extract_blocks(md, doc_blocks::Source::Markdown, "t.md").unwrap();
        let found = extract_testcase_blocks(&blocks);
        let names: Vec<&str> = found.iter().map(|(n, _)| n.as_str()).collect();
        assert_eq!(names, ["Money", "MoneyTest"]);
        assert!(found[1].1.starts_with("TestCase subclass: MoneyTest"));
        assert!(!found[0].1.contains("TestCase"));
    }

    #[test]
    fn test_plan_runs_unmarked_blocks_and_counts_marked_ones() {
        let md = "```beamtalk\n1 + 1  // => 2\n```\n\n<!-- btskip: needs a second node -->\n```beamtalk\nNode connect\n```\n\n```beamtalk\nx := 3\n```\n";
        let p = plan(md).unwrap();
        assert_eq!(p.run_blocks, 2);
        assert_eq!(p.groups[0].len(), 2, "a block without `// =>` is still run");
        assert_eq!(p.not_run.len(), 1);
        assert_eq!(p.not_run[0].1, "needs a second node");
    }

    #[test]
    fn test_plan_rejects_marker_without_reason() {
        let err = plan("<!-- btskip -->\n```beamtalk\n1\n```\n").unwrap_err();
        assert!(err.to_string().contains("needs a reason"), "{err}");
    }

    #[test]
    fn test_plan_testcase_blocks_are_run_by_bunit_not_as_units() {
        let p = plan("```beamtalk\nTestCase subclass: T\n  testA => 1\n```\n").unwrap();
        assert_eq!(p.run_blocks, 1);
        assert_eq!(p.testcase_blocks, 1);
        assert!(p.groups.is_empty());
    }

    #[test]
    fn test_doc_comment_plan_runs_only_blocks_with_an_assertion_one_session_each() {
        let src = "/// ```beamtalk\n/// c := Counter spawn\n/// ```\n/// ```beamtalk\n/// 1 + 1  // => 2\n/// ```\n/// <!-- btskip: BUG: wrong -->\n/// ```beamtalk\n/// 2 + 2  // => 5\n/// ```\n/// <!-- btskip: shows a call -->\n/// ```beamtalk\n/// foo bar\n/// ```\n/// ```beamtalk\n/// 3\n/// // => 3\n/// ```\n";
        let source = doc_blocks::Source::DocComments;
        let blocks = doc_blocks::extract_blocks(src, source, "t.bt").unwrap();
        let p = plan_page(&blocks, Utf8Path::new("t.bt"), source).unwrap();
        assert_eq!(p.run_blocks, 2);
        assert_eq!(p.groups.len(), 2, "one session per block");
        assert_eq!(
            p.not_run.len(),
            1,
            "a marked block with no `// =>` is not counted"
        );
        assert_eq!(p.not_run[0].1, "BUG: wrong");
    }

    // ── skip budget ────────────────────────────────────────────────────────

    fn req() -> Vec<String> {
        vec!["docs".to_string()]
    }

    fn page_with_not_run(n: usize) -> Page {
        Page {
            md: Utf8PathBuf::from("docs/x.md"),
            plan: PagePlan {
                not_run: (0..n).map(|i| (i, "r".to_string())).collect(),
                ..PagePlan::default()
            },
            loads: Vec::new(),
            package: None,
        }
    }

    #[test]
    fn test_budget_fails_when_count_goes_up_or_is_stale() {
        let budget: BTreeMap<String, usize> = [("docs/x.md".to_string(), 2)].into();
        assert!(check_skip_budget(&[page_with_not_run(2)], &budget, &req(), false).is_empty());
        assert_eq!(
            check_skip_budget(&[page_with_not_run(3)], &budget, &req(), false).len(),
            1
        );
        assert_eq!(
            check_skip_budget(&[page_with_not_run(1)], &budget, &req(), false).len(),
            1
        );
        assert_eq!(
            check_skip_budget(&[page_with_not_run(1)], &BTreeMap::new(), &req(), false).len(),
            1,
            "a page missing from the file has a budget of 0"
        );
        let stale: BTreeMap<String, usize> = [
            ("docs/x.md".to_string(), 1),
            ("docs/gone.md".to_string(), 4),
        ]
        .into();
        let problems = check_skip_budget(&[page_with_not_run(1)], &stale, &req(), false);
        assert_eq!(problems.len(), 1, "{problems:?}");
        assert!(problems[0].starts_with("docs/gone.md"), "{problems:?}");
        assert!(
            check_skip_budget(
                &[page_with_not_run(1)],
                &stale,
                &["docs/x.md".to_string()],
                false
            )
            .is_empty(),
            "a line outside the requested paths is out of scope for the run"
        );
        assert!(
            check_skip_budget(
                &[page_with_not_run(1)],
                &stale,
                &["./docs/x.md".to_string()],
                false
            )
            .is_empty(),
            "a `./`-prefixed path is normalised"
        );
        let scoped = ["docs/other.md".to_string()];
        let p = check_skip_budget(&[page_with_not_run(1)], &stale, &scoped, true);
        assert_eq!(p.len(), 1, "a full run judges every line: {p:?}");
        assert!(p[0].starts_with("docs/gone.md"), "{p:?}");
        let mut page = page_with_not_run(0);
        page.plan.unasserted = 1;
        let problems = check_skip_budget(&[page], &BTreeMap::new(), &req(), false);
        assert_eq!(problems.len(), 1, "{problems:?}");
        assert!(
            problems[0].starts_with("docs/x.md#unasserted"),
            "{problems:?}"
        );
    }
}
