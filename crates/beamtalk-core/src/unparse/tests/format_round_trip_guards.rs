// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! The rules the format round-trip corpus test (`format_round_trip_corpus`)
//! runs by, and the fast-tier checks of them (BT-5726).
//!
//! The corpus test itself formats every corpus file twice, so it runs in the
//! slow `ci:corpus` tier. This module holds what it is built from (the
//! corpus walk, the pinned skips, the report) plus cheap checks that run on
//! every PR: the guard rules on in-memory inputs, and a parse-only pass over
//! the corpus, so a PR that adds an unparsable `.bt` file without pinning
//! it fails on the PR rather than on main after merge. The `next`-layout
//! corpus checks (BT-6304) also live here, so they run on every PR (a pass
//! over the corpus takes seconds). This module's name
//! deliberately avoids the slow tier's `_corpus` test filter.
//!
//! Only the parity-case DSL files (`*.parity.bt`, which share the `.bt`
//! extension but are not Beamtalk source) and the pinned
//! [`NEGATIVE_FIXTURES`] may fail to parse. Every other file must parse and
//! round-trip. A missing or empty corpus directory, or an unreadable
//! subdirectory, fails rather than passing vacuously: unlike the
//! `corpus_test_support` suites, which skip in a partial checkout, the
//! formatter's corpus gate always needs its corpus.

use std::path::{Path, PathBuf};

use super::super::round_trip::{ast_fingerprint, comment_multiset_by_word};
use super::super::{FormatError, format_source};
use crate::source_analysis::corpus_test_support::{bt_file_walker, read_corpus_file, repo_root};
use crate::source_analysis::{Severity, lex_with_eof, parse};

/// The directories the round-trip invariant covers, relative to the repo
/// root. Each must exist and hold at least one `.bt` file.
const CORPUS_DIRS: &[&str] = &[
    "stdlib",
    "examples",
    "tests",
    "crates/beamtalk-core/src/unparse/fixtures",
];

/// The negative fixtures: corpus files that must fail to parse, so the
/// formatter skips them. A pin whose file parses, or no longer exists, fails
/// the checks (the pin is stale).
pub(super) const NEGATIVE_FIXTURES: &[&str] = &[
    "tests/parity/diagnostics/class_state_removed/src/counter.bt",
    "tests/parity/fixtures/diagnostic/bad_syntax.bt",
];

/// `true` if the file at `shown` (a `/`-separated repo-relative path) may
/// fail to parse: a parity-case DSL file or one of `pins`.
fn may_skip(shown: &str, pins: &[&str]) -> bool {
    shown.ends_with(".parity.bt") || pins.contains(&shown)
}

/// `path` relative to `root`, with `/` separators on every platform, so it
/// compares equal to the [`NEGATIVE_FIXTURES`] pins.
fn shown_path(root: &Path, path: &Path) -> String {
    let relative = path.strip_prefix(root).unwrap_or(path);
    relative
        .components()
        .map(|c| c.as_os_str().to_string_lossy())
        .collect::<Vec<_>>()
        .join("/")
}

/// Every `.bt` file under `dirs` (relative to `root`), sorted. Panics if a
/// directory is missing, yields no file, or has an unreadable subdirectory
/// or dangling `.bt` symlink: a broken walk must fail, not skip.
fn corpus_files_in(root: &Path, dirs: &[&str]) -> Vec<PathBuf> {
    let walker = bt_file_walker(true);
    let mut files: Vec<PathBuf> = Vec::new();
    for dir in dirs {
        let path = root.join(dir);
        assert!(path.is_dir(), "corpus directory {dir} is missing");
        let found = walker
            .walk_pathbuf(&path)
            .unwrap_or_else(|e| panic!("cannot walk corpus directory {dir}: {e}"));
        assert!(!found.is_empty(), "corpus directory {dir} has no .bt file");
        files.extend(found);
    }
    files.sort();
    files
}

/// Every corpus file as `(shown path, source)`, sorted by path.
pub(super) fn corpus_sources() -> Vec<(String, String)> {
    let root = repo_root();
    corpus_files_in(&root, CORPUS_DIRS)
        .iter()
        .map(|path| (shown_path(&root, path), read_corpus_file(path)))
        .collect()
}

/// The first error `parse` reports for `source`, if any.
fn first_parse_error(source: &str) -> Option<String> {
    let (_, diagnostics) = parse(lex_with_eof(source));
    diagnostics
        .into_iter()
        .find(|d| d.severity == Severity::Error)
        .map(|d| d.message.to_string())
}

/// What one run over the corpus found.
#[derive(Default)]
pub(super) struct Report {
    pub(super) formatted: usize,
    /// `path: first parse error` for each file skipped for parse errors.
    pub(super) skipped: Vec<String>,
    /// `(path, problem)` for each problem, in file order; one file can have
    /// several.
    pub(super) failures: Vec<(String, String)>,
}

impl Report {
    fn fail(&mut self, shown: &str, problem: impl Into<String>) {
        self.failures.push((shown.to_string(), problem.into()));
    }

    /// The number of distinct files with a problem.
    pub(super) fn failing_files(&self) -> usize {
        let mut paths: Vec<&str> = self.failures.iter().map(|(p, _)| p.as_str()).collect();
        paths.dedup();
        paths.len()
    }

    /// The problems, one `path: problem` line each.
    pub(super) fn problems(&self) -> Vec<String> {
        self.failures
            .iter()
            .map(|(path, problem)| format!("{path}: {problem}"))
            .collect()
    }
}

/// Pins in `pins` that name no file of `sources`, as failures.
fn missing_pins(sources: &[(String, String)], pins: &[&str], report: &mut Report) {
    for pin in pins {
        if !sources.iter().any(|(shown, _)| shown == pin) {
            report.fail(
                pin,
                "pinned as a negative fixture but not in the corpus; remove the pin",
            );
        }
    }
}

/// Parses each of `sources` and checks that exactly the files [`may_skip`]
/// allows fail to parse, and that every pin names a corpus file that fails.
fn parse_report(sources: &[(String, String)], pins: &[&str]) -> Report {
    let mut report = Report::default();
    for (shown, source) in sources {
        match first_parse_error(source) {
            Some(error) if may_skip(shown, pins) => {
                report.skipped.push(format!("{shown}: {error}"));
            }
            Some(error) => report.fail(
                shown,
                format!(
                    "does not parse ({error}); only pinned negative fixtures and \
                     parity-case files may fail to parse"
                ),
            ),
            None if pins.contains(&shown.as_str()) => {
                report.fail(
                    shown,
                    "pinned as a negative fixture but parses; remove the pin",
                );
            }
            None => {}
        }
    }
    missing_pins(sources, pins, &mut report);
    report
}

/// Formats each of `sources` with `format` and checks the round-trip
/// invariant: the comments (doc comments word by word, since the formatter
/// re-fills long `///` paragraphs, BT-6345) and the AST fingerprint survive (checked
/// here, independently of `format`'s own safety net), and formatting is
/// idempotent. A file `format` refuses for parse errors is skipped only
/// when [`may_skip`] allows it; a pin that formats, or names no file, is a
/// failure.
pub(super) fn round_trip_report(
    sources: &[(String, String)],
    format: impl Fn(&str) -> Result<String, FormatError>,
    pins: &[&str],
) -> Report {
    let mut report = Report::default();
    for (shown, source) in sources {
        let pass1 = match format(source) {
            Ok(out) => out,
            Err(FormatError::ParseErrors) => {
                let error = first_parse_error(source)
                    .unwrap_or_else(|| "`parse` reports no error".to_string());
                if may_skip(shown, pins) {
                    report.skipped.push(format!("{shown}: {error}"));
                } else {
                    report.fail(
                        shown,
                        format!(
                            "refused for parse errors ({error}); only pinned negative \
                             fixtures and parity-case files may be"
                        ),
                    );
                }
                continue;
            }
            Err(e) => {
                report.fail(shown, e.to_string());
                continue;
            }
        };
        report.formatted += 1;
        if pins.contains(&shown.as_str()) {
            report.fail(
                shown,
                "pinned as a negative fixture but parses; remove the pin",
            );
        }

        if comment_multiset_by_word(source) != comment_multiset_by_word(&pass1) {
            report.fail(shown, "comment set changed");
        }
        let (before, _) = parse(lex_with_eof(source));
        let (after, _) = parse(lex_with_eof(&pass1));
        if ast_fingerprint(&before) != ast_fingerprint(&after) {
            report.fail(shown, "AST changed");
        }
        match format(&pass1) {
            Ok(pass2) if pass2 == pass1 => {}
            Ok(_) => report.fail(shown, "formatting is not idempotent"),
            Err(e) => report.fail(shown, format!("second pass failed: {e}")),
        }
    }
    missing_pins(sources, pins, &mut report);
    report
}

// --- Fast-tier checks ---

#[test]
fn only_pinned_files_in_the_format_gate_fail_to_parse() {
    let sources = corpus_sources();
    let report = parse_report(&sources, NEGATIVE_FIXTURES);
    assert!(
        report.failures.is_empty(),
        "{} corpus files break the format round-trip gate's skip rules:\n{}\n\n\
         skipped for parse errors:\n{}",
        report.failing_files(),
        report.problems().join("\n"),
        report.skipped.join("\n")
    );
}

#[test]
#[should_panic(expected = "has no .bt file")]
fn an_empty_corpus_directory_fails() {
    let root = tempfile::tempdir().expect("tempdir");
    std::fs::create_dir(root.path().join("empty")).expect("mkdir");
    corpus_files_in(root.path(), &["empty"]);
}

#[test]
#[should_panic(expected = "is missing")]
fn a_missing_corpus_directory_fails() {
    let root = tempfile::tempdir().expect("tempdir");
    corpus_files_in(root.path(), &["absent"]);
}

#[test]
fn shown_paths_use_forward_slashes() {
    let root = Path::new("root");
    let path = root.join("tests").join("parity").join("a.bt");
    assert_eq!(shown_path(root, &path), "tests/parity/a.bt");
}

#[test]
fn only_pinned_files_may_be_skipped() {
    // The old test let up to half the corpus be skipped as "parse errors",
    // so a formatter or parser regression that refused valid files, or made
    // them fail to parse, went green.
    let sources = vec![
        ("ok.bt".to_string(), "x := 1\n".to_string()),
        ("broken.bt".to_string(), "x := (\n".to_string()),
        ("pinned.bt".to_string(), "x := (\n".to_string()),
        ("case.parity.bt".to_string(), "x := (\n".to_string()),
    ];
    let report = round_trip_report(&sources, |_| Err(FormatError::ParseErrors), &["pinned.bt"]);
    assert_eq!(report.formatted, 0);
    assert_eq!(report.skipped.len(), 2, "{:?}", report.skipped);
    let failed: Vec<&str> = report.failures.iter().map(|(p, _)| p.as_str()).collect();
    assert_eq!(failed, ["ok.bt", "broken.bt"]);

    let parsed = parse_report(&sources, &["pinned.bt"]);
    let failed: Vec<&str> = parsed.failures.iter().map(|(p, _)| p.as_str()).collect();
    assert_eq!(failed, ["broken.bt"]);
}

#[test]
fn a_stale_pin_fails() {
    let sources = vec![("pinned.bt".to_string(), "x := 1\n".to_string())];
    for report in [
        round_trip_report(
            &sources,
            super::super::format_source,
            &["pinned.bt", "gone.bt"],
        ),
        parse_report(&sources, &["pinned.bt", "gone.bt"]),
    ] {
        let failed: Vec<&str> = report.failures.iter().map(|(p, _)| p.as_str()).collect();
        assert_eq!(failed, ["pinned.bt", "gone.bt"], "{:?}", report.problems());
    }
}

/// The same invariant as the corpus test (same AST and comments, second pass
/// identical), over the same files, in the fast tier.
///
/// The name avoids `_corpus`: the slow tier's `corpus_tests` filter matches
/// the whole test path, so a `_corpus` name would leave the fast tier.
#[test]
fn format_round_trips_every_file() {
    let sources = corpus_sources();
    let report = round_trip_report(&sources, format_source, NEGATIVE_FIXTURES);
    assert!(
        report.failures.is_empty(),
        "{} of {} corpus files do not round-trip ({} problems):\n{}",
        report.failing_files(),
        sources.len(),
        report.failures.len(),
        report.problems().join("\n"),
    );
    assert!(report.formatted > 0, "no corpus file was formatted");
}

/// A guard over the whole corpus that does not share code with
/// [`round_trip_report`]. Every file's output
/// (a) re-parses without an error, (b) formats to itself, and (c) keeps every
/// comment (doc comments word by word).
#[test]
fn formatted_output_reparses_is_stable_and_keeps_every_comment() {
    let mut problems: Vec<String> = Vec::new();
    for (shown, source) in corpus_sources() {
        let Ok(out) = format_source(&source) else {
            continue; // refused for parse errors: pinned negative fixtures only
        };
        if first_parse_error(&out).is_some() {
            problems.push(format!("{shown}: output does not re-parse"));
            continue;
        }
        match format_source(&out) {
            Ok(again) if again == out => {}
            _ => problems.push(format!("{shown}: second pass changes the output")),
        }
        if comment_multiset_by_word(&source) != comment_multiset_by_word(&out) {
            problems.push(format!("{shown}: comments lost or added"));
        }
    }
    assert!(problems.is_empty(), "{}", problems.join("\n"));
}

/// The `///` lines the `next` doc reflow never touches (BT-6345): code
/// fences and their contents, `// =>` lines, `@expect`, `<!-- btskip -->`
/// markers, table rows and headings, trimmed. A fence is tracked across the
/// `///` lines of one doc comment.
fn untouched_doc_lines(source: &str) -> Vec<String> {
    let mut out = Vec::new();
    let mut in_fence = false;
    for line in source.lines() {
        let Some(rest) = line.trim_start().strip_prefix("///") else {
            in_fence = false;
            continue;
        };
        let text = rest.trim();
        let fence = text.starts_with("```") || text.starts_with("~~~");
        if in_fence
            || fence
            || text.contains("// =>")
            || text.starts_with("@expect")
            || text.starts_with("<!--")
            || text.starts_with('|')
            || text.starts_with('#')
        {
            out.push(text.to_string());
        }
        if fence {
            in_fence = !in_fence;
        }
    }
    out.sort();
    out
}

#[test]
fn the_doc_reflow_never_touches_fences_examples_expects_tables_headings_or_markers() {
    let mut problems: Vec<String> = Vec::new();
    for (shown, source) in corpus_sources() {
        let Ok(out) = format_source(&source) else {
            continue;
        };
        if untouched_doc_lines(&source) != untouched_doc_lines(&out) {
            problems.push(format!("{shown}: an untouched doc-comment line changed"));
        }
    }
    assert!(problems.is_empty(), "{}", problems.join("\n"));
}

#[test]
fn doc_word_blocks_keep_word_order_and_blank_lines_within_a_block() {
    use super::super::round_trip::doc_word_blocks;
    let source = "/// one two\n///\n/// three\nx := 1\n";
    assert_eq!(
        doc_word_blocks(source),
        vec![vec!["///one", "///two", "///", "///three"]]
    );
    // Re-filled paragraphs are equal; reordered words are not.
    assert_eq!(
        doc_word_blocks("/// one\n/// two\n///\n/// three\nx := 1\n"),
        doc_word_blocks(source)
    );
    assert_ne!(
        doc_word_blocks("/// two one\n///\n/// three\nx := 1\n"),
        doc_word_blocks(source)
    );
    // A word moved into another block is not equal either, but moving a whole
    // block (a statement printed after the classes) is.
    assert_ne!(
        doc_word_blocks("/// one\nx := 1\n/// two\ny := 2\n"),
        doc_word_blocks("/// one two\nx := 1\ny := 2\n")
    );
    assert_eq!(
        doc_word_blocks("/// one\nx := 1\n/// two\ny := 2\n"),
        doc_word_blocks("/// two\nx := 1\n/// one\ny := 2\n")
    );
}

#[test]
fn doc_comments_stay_tied_to_their_declaration() {
    use super::super::round_trip::doc_comments_by_declaration;
    use crate::source_analysis::{lex_with_eof, parse};
    let docs = |src: &str| doc_comments_by_declaration(&parse(lex_with_eof(src)).0);
    let source =
        "/// First one.\n///\n/// Second para.\nObject subclass: A\n\n  /// Doc of b.\n  b => 1\n";
    // Tree order: the class, then its members.
    assert_eq!(docs(source), ["First one.\u{b6}Second para.", "Doc of b."]);
    // A re-filled paragraph is equal.
    assert_eq!(
        docs(
            "/// First\n/// one.\n///\n/// Second\n/// para.\nObject subclass: A\n\n  /// Doc\n  /// of b.\n  b => 1\n"
        ),
        docs(source)
    );
    // The same docs on swapped declarations are not.
    assert_ne!(
        docs(
            "/// Doc of b.\nObject subclass: A\n\n  /// First one.\n  ///\n  /// Second para.\n  b => 1\n"
        ),
        docs(source)
    );
}

#[test]
fn doc_comments_by_declaration_collapses_only_whitespace() {
    use super::super::round_trip::doc_comments_by_declaration;
    use crate::source_analysis::{lex_with_eof, parse};
    let docs = |src: &str| doc_comments_by_declaration(&parse(lex_with_eof(src)).0);
    // A tab and non-ASCII whitespace are whitespace, like a space.
    assert_eq!(
        docs("/// a\tb\u{a0}c\nObject subclass: A\n  b => 1\n"),
        docs("/// a b c\nObject subclass: A\n  b => 1\n")
    );
    // A literal backslash-n, a backslash-u escape and a trailing quote are text.
    assert_eq!(
        docs("/// joined by \\n\n/// next\nObject subclass: A\n  b => 1\n"),
        docs("/// joined by \\n next\nObject subclass: A\n  b => 1\n")
    );
    assert_ne!(
        docs("/// joined by \\n\nObject subclass: A\n  b => 1\n"),
        docs("/// joined by n\nObject subclass: A\n  b => 1\n")
    );
    assert_eq!(
        docs("/// a malformed \\u{zz} escape\nObject subclass: A\n  b => 1\n"),
        ["a malformed \\u{zz} escape".to_string(), String::new()]
    );
    assert_eq!(
        docs("/// ends in a quote \"\nObject subclass: A\n  b => 1\n")[0],
        "ends in a quote \""
    );
    assert_ne!(
        docs("/// ends in a quote \"\nObject subclass: A\n  b => 1\n"),
        docs("/// ends in a quote\nObject subclass: A\n  b => 1\n")
    );
}

#[test]
fn a_tab_in_an_over_wide_doc_paragraph_formats() {
    let long = "word ".repeat(30);
    let source = format!("/// {long}\tend\nObject subclass: A\n  b => 1\n");
    assert!(
        format_source(&source).is_ok(),
        "the reflow turns the tab into a space; the round-trip check must agree"
    );
    // Non-ASCII whitespace (NBSP, ideographic space) is whitespace to the reflow too.
    let source = format!("/// {long}10\u{a0}ms and\u{3000}more\nObject subclass: A\n  b => 1\n");
    assert!(format_source(&source).is_ok());
    let source = format!("/// {long}joined by \\n\n/// next\nObject subclass: A\n  b => 1\n");
    assert!(format_source(&source).is_ok());
}
