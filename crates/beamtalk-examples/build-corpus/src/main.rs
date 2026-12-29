// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

mod classes;

use std::collections::{BTreeSet, HashSet};
use std::fs;
use std::path::{Path, PathBuf};

use beamtalk_core::ast::{ClassDefinition, Module};
use beamtalk_core::build_layout::write_if_changed;
use beamtalk_core::source_analysis::{lex_with_eof, parse};
use beamtalk_examples::category::{REPL_PROTOCOL_FIXTURES, STDLIB_FIXTURES, STDLIB_TESTS};
use beamtalk_examples::{Corpus, CorpusEntry, bundled_corpus_path};
use pulldown_cmark::{CodeBlockKind, Event, Tag, TagEnd};

/// The learning guide: its `.md` chapters and its `fixtures/` feed the corpus.
const LEARNING_DOCS_DIR: &str = "docs/learning";

/// The language guide's pages, `docs/guide-*.md`: their fenced `beamtalk` blocks feed the corpus.
const GUIDE_DIR: &str = "docs";
const GUIDE_PREFIX: &str = "guide-";

/// The guide's name in its entries' titles and tags. The same for every page, so that a search
/// ranks an example by what it shows and not by the page it is on.
const GUIDE_NAME: &str = "beamtalk-language-features";

/// The category of the guide's entries.
const GUIDE_CATEGORY: &str = "language-reference";

/// Usage: `build-corpus [STAGING_SYSROOT]`.
///
/// Writes the corpus to `STAGING_SYSROOT/share/beamtalk/corpus.json`
/// ([`bundled_corpus_path`]). The staging sysroot defaults to cargo's target
/// directory (`$CARGO_TARGET_DIR`, else the repo's `target/`), where the dev
/// binaries in `target/debug/` and `target/release/` find it and
/// `just install` copies it from. The corpus is a build output, never
/// checked in (BT-4614).
fn main() {
    let root = find_repo_root();
    let staging_sysroot = std::env::args_os()
        .nth(1)
        .or_else(|| std::env::var_os("CARGO_TARGET_DIR"))
        .map_or_else(|| root.join("target"), PathBuf::from);
    let corpus = generate_corpus(&root);
    let json = serde_json::to_string_pretty(&corpus).expect("serialization must succeed");

    let output_path = bundled_corpus_path(&staging_sysroot);
    if let Some(dir) = output_path.parent() {
        fs::create_dir_all(dir).expect("failed to create the corpus output directory");
    }
    fs::write(&output_path, format!("{json}\n")).expect("failed to write corpus.json");

    eprintln!(
        "Wrote {} entries to {}",
        corpus.entries.len(),
        output_path.display()
    );

    // The class corpus is committed (the library embeds it), so regenerate it
    // in place; `class_corpus_is_up_to_date` fails if it is stale (BT-6177).
    let class_corpus = classes::generate_class_corpus(&root);
    let class_path = root.join(classes::CLASS_CORPUS_RELPATH);
    // Unchanged content keeps the file's time, or every crate above the library recompiles.
    write_if_changed(&class_path, &classes::render(&class_corpus))
        .expect("failed to write class_corpus.json");
    eprintln!(
        "Wrote {} classes to {}",
        class_corpus.entries.len(),
        class_path.display()
    );
}

/// Build the corpus from the repository sources rooted at `root`.
///
/// Pure (no I/O beyond reading the source tree): given the same source tree it
/// always returns the same `Corpus` — entries are sorted by id and every entry's
/// tags are sorted+deduped, so `serde_json` serialization is byte-stable. The
/// `corpus_generation_is_deterministic` test pins this invariant.
fn generate_corpus(root: &Path) -> Corpus {
    let mut entries = Vec::new();

    // .bt fixture files — whole-file entries
    extract_bt_dir(root, "stdlib/test/fixtures", None, &mut entries);
    extract_bt_dir(root, "tests/repl-protocol/fixtures", None, &mut entries);
    extract_bt_dir(
        root,
        &format!("{LEARNING_DOCS_DIR}/fixtures"),
        None,
        &mut entries,
    );

    // .bt test files — whole-file entries (tests show how to *use* patterns)
    extract_bt_dir(root, "stdlib/test", Some("/fixtures/"), &mut entries);

    // .bt example files
    extract_bt_dir(root, "examples", None, &mut entries);

    // .md learning docs — extract fenced beamtalk code blocks
    extract_md_files(root, LEARNING_DOCS_DIR, "", &mut entries);

    // The language guide's pages
    extract_md_files(root, GUIDE_DIR, GUIDE_PREFIX, &mut entries);

    // Add synonym tags for common vocabulary mismatches
    add_synonym_tags(&mut entries);

    // Deterministic: sort entries by source-path-derived id
    entries.sort_by(|a, b| a.id.cmp(&b.id));

    // Sort tags within each entry
    for entry in &mut entries {
        entry.tags.sort();
        entry.tags.dedup();
    }

    // Verify no duplicate IDs
    let mut seen_ids = HashSet::new();
    for entry in &entries {
        assert!(
            seen_ids.insert(&entry.id),
            "duplicate corpus entry ID: {}",
            entry.id
        );
    }

    Corpus { entries }
}

/// Find the repository root by walking up from the current directory.
fn find_repo_root() -> PathBuf {
    let mut dir = std::env::current_dir().expect("cannot determine current directory");
    loop {
        if dir.join("Cargo.toml").exists() && dir.join("Justfile").exists() {
            return dir;
        }
        assert!(
            dir.pop(),
            "could not find repo root (no Cargo.toml + Justfile found)"
        );
    }
}

/// Parse a .bt source string and return the AST module.
fn parse_bt(source: &str) -> Module {
    let tokens = lex_with_eof(source);
    let (module, _diagnostics) = parse(tokens);
    module
}

/// Check if a .bt source parses without errors.
fn parses_cleanly(source: &str) -> bool {
    let tokens = lex_with_eof(source);
    let (_module, diagnostics) = parse(tokens);
    diagnostics
        .iter()
        .all(|d| d.severity != beamtalk_core::source_analysis::Severity::Error)
}

/// Extract tags from a parsed module: class names, superclass names, selectors, class kind.
fn extract_tags_from_module(module: &Module) -> Vec<String> {
    let mut tags = BTreeSet::new();
    for class in &module.classes {
        tags.insert(class.name.name.to_string());
        if let Some(ref superclass) = class.superclass {
            tags.insert(superclass.name.to_string());
        }
        tags.insert(format!("{:?}", class.class_kind).to_lowercase());
        extract_method_tags(class, &mut tags);
    }
    tags.into_iter().collect()
}

/// Extract method selector names from a class definition.
fn extract_method_tags(class: &ClassDefinition, tags: &mut BTreeSet<String>) {
    for method in &class.methods {
        let name = method.selector.name();
        if !name.is_empty() {
            tags.insert(name.to_string());
        }
    }
    for method in &class.class_methods {
        let name = method.selector.name();
        if !name.is_empty() {
            tags.insert(name.to_string());
        }
    }
}

/// Normalize a path string to use forward slashes (for cross-platform consistency).
fn normalize_path(path: &str) -> String {
    path.replace('\\', "/")
}

/// Generate a slug-style ID from the normalized relative path and optional suffix.
///
/// Uses the full relative path (not just the file stem) to prevent collisions
/// between same-named files in different directories.
fn make_id(rel_path: &str, suffix: Option<&str>) -> String {
    // Strip extension from rel_path
    let without_ext = rel_path.rsplit_once('.').map_or(rel_path, |(base, _)| base);
    let base = without_ext.to_string();
    let id = match suffix {
        Some(s) => format!("{base}-{s}"),
        None => base,
    };
    id.to_lowercase()
        .replace(|c: char| !c.is_alphanumeric() && c != '-', "-")
        .replace("--", "-")
        .trim_matches('-')
        .to_string()
}

/// Generate a human-readable title from a file stem.
fn title_from_stem(stem: &str) -> String {
    stem.replace(['_', '-'], " ")
        .split_whitespace()
        .map(|word| {
            let mut chars = word.chars();
            match chars.next() {
                None => String::new(),
                Some(c) => {
                    let upper: String = c.to_uppercase().collect();
                    upper + chars.as_str()
                }
            }
        })
        .collect::<Vec<_>>()
        .join(" ")
}

/// Derive a category from a file path within the repo.
fn category_from_path(rel_path: &str) -> String {
    if rel_path.starts_with("stdlib/test/fixtures") {
        STDLIB_FIXTURES.to_string()
    } else if rel_path.starts_with("tests/repl-protocol/fixtures") {
        REPL_PROTOCOL_FIXTURES.to_string()
    } else if rel_path.starts_with("docs/learning/fixtures") {
        "learning-fixtures".to_string()
    } else if rel_path.starts_with("stdlib/test") {
        STDLIB_TESTS.to_string()
    } else if rel_path.starts_with("examples/") {
        // Extract project name: examples/bank/src/... -> examples-bank
        let parts: Vec<&str> = rel_path.split('/').collect();
        if parts.len() >= 2 {
            format!("examples-{}", parts[1])
        } else {
            "examples".to_string()
        }
    } else if rel_path.starts_with("docs/learning") {
        "learning".to_string()
    } else if rel_path.starts_with("docs/guide-") {
        GUIDE_CATEGORY.to_string()
    } else {
        "other".to_string()
    }
}

/// Generate an explanation from the file's leading comments.
fn explanation_from_comments(source: &str) -> String {
    let mut lines = Vec::new();
    let mut found_comment = false;
    for line in source.lines() {
        let trimmed = line.trim();
        if trimmed.starts_with("// Copyright") || trimmed.starts_with("// SPDX") {
            continue;
        }
        // Skip blank lines before the first comment
        if trimmed.is_empty() && !found_comment {
            continue;
        }
        if let Some(comment) = trimmed.strip_prefix("// ") {
            found_comment = true;
            lines.push(comment.to_string());
        } else if trimmed == "//" {
            found_comment = true;
            lines.push(String::new());
        } else {
            break;
        }
    }
    // Trim trailing empty lines
    while lines.last().is_some_and(String::is_empty) {
        lines.pop();
    }
    if lines.is_empty() {
        String::new()
    } else {
        lines.join(" ").trim().to_string()
    }
}

/// Walk a directory for .bt files in sorted order.
///
/// Uses strict errors and *panics* on a walk failure rather than silently
/// yielding an empty vec: a transient read error (e.g. concurrent filesystem
/// activity in CI) must not silently drop a whole directory's entries, which
/// would produce a truncated `corpus.json` and surface as a confusing,
/// non-deterministic "corpus out of date" diff. A build that cannot
/// read its inputs must fail loudly, not emit a partial corpus.
fn walk_bt_files(dir: &Path) -> Vec<PathBuf> {
    use beamtalk_core::file_walker::FileWalker;

    if !dir.exists() {
        return Vec::new();
    }
    FileWalker::source_files()
        .walk_pathbuf(dir)
        .unwrap_or_else(|e| panic!("failed to walk '{}' for corpus build: {e:?}", dir.display()))
}

/// Extract .bt files from a directory as whole-file corpus entries.
///
/// If `skip_containing` is set, files whose relative path contains that
/// substring are skipped (e.g. `"/fixtures/"` to avoid double-processing).
fn extract_bt_dir(
    root: &Path,
    rel_dir: &str,
    skip_containing: Option<&str>,
    entries: &mut Vec<CorpusEntry>,
) {
    let dir = root.join(rel_dir);
    for path in walk_bt_files(&dir) {
        let rel_path = normalize_path(&path.strip_prefix(root).unwrap_or(&path).to_string_lossy());

        if let Some(skip) = skip_containing
            && rel_path.contains(skip)
        {
            continue;
        }

        let Ok(source) = fs::read_to_string(&path) else {
            eprintln!("warning: cannot read file {}", path.display());
            continue;
        };
        let stem = path.file_stem().unwrap_or_default().to_string_lossy();
        let category = category_from_path(&rel_path);
        let module = parse_bt(&source);
        let mut tags = extract_tags_from_module(&module);
        tags.push(stem.to_string());

        let title = if module.classes.is_empty() {
            title_from_stem(&stem)
        } else {
            module
                .classes
                .iter()
                .map(|c| c.name.name.to_string())
                .collect::<Vec<_>>()
                .join(", ")
        };

        let explanation = explanation_from_comments(&source);

        entries.push(CorpusEntry {
            id: make_id(&rel_path, None),
            title,
            category,
            tags,
            source: strip_license_header(&source),
            explanation,
        });
    }
}

/// Extract fenced beamtalk code blocks from markdown files in a directory.
fn extract_md_files(root: &Path, rel_dir: &str, prefix: &str, entries: &mut Vec<CorpusEntry>) {
    let dir = root.join(rel_dir);
    let mut md_files: Vec<PathBuf> = Vec::new();
    if let Ok(read_dir) = fs::read_dir(&dir) {
        for entry in read_dir.flatten() {
            let path = entry.path();
            let named = entry.file_name().to_string_lossy().starts_with(prefix);
            if named && path.is_file() && path.extension().is_some_and(|ext| ext == "md") {
                md_files.push(path);
            }
        }
    }
    md_files.sort();

    for path in md_files {
        extract_md_code_blocks(root, &path, entries);
    }
}

/// Extract fenced beamtalk code blocks from a single markdown file.
fn extract_md_code_blocks(root: &Path, path: &Path, entries: &mut Vec<CorpusEntry>) {
    let Ok(content) = fs::read_to_string(path) else {
        eprintln!("warning: cannot read file {}", path.display());
        return;
    };
    let rel_path = normalize_path(&path.strip_prefix(root).unwrap_or(path).to_string_lossy());
    let category = category_from_path(&rel_path);
    let stem = if category == GUIDE_CATEGORY {
        GUIDE_NAME.into()
    } else {
        path.file_stem().unwrap_or_default().to_string_lossy()
    };

    let parser = pulldown_cmark::Parser::new(&content);

    let mut in_beamtalk_block = false;
    let mut block_content = String::new();
    let mut block_index = 0u32;
    let mut current_heading = String::new();
    let mut in_heading = false;

    for event in parser {
        match event {
            Event::Start(Tag::Heading { .. }) => {
                current_heading.clear();
                in_heading = true;
            }
            Event::End(TagEnd::Heading(_)) => {
                in_heading = false;
            }
            Event::Text(text) => {
                if in_beamtalk_block {
                    block_content.push_str(&text);
                } else if in_heading {
                    current_heading.push_str(&text);
                }
            }
            Event::Code(code) if in_heading => {
                current_heading.push_str(&code);
            }
            Event::Start(Tag::CodeBlock(CodeBlockKind::Fenced(lang)))
                if lang.as_ref() == "beamtalk" =>
            {
                in_beamtalk_block = true;
                block_content.clear();
            }
            Event::End(TagEnd::CodeBlock) if in_beamtalk_block => {
                in_beamtalk_block = false;
                let code = block_content.trim().to_string();
                // Skip very short blocks (< 3 lines) — trivial arithmetic examples
                let line_count = code.lines().count();
                if line_count >= 3 && parses_cleanly(&code) {
                    let module = parse_bt(&code);
                    let mut tags = extract_tags_from_module(&module);
                    tags.push(stem.to_string());

                    let title = if current_heading.is_empty() {
                        format!("{} block {}", title_from_stem(&stem), block_index)
                    } else {
                        format!("{} ({})", current_heading.trim(), stem)
                    };

                    entries.push(CorpusEntry {
                        id: make_id(&rel_path, Some(&format!("block-{block_index}"))),
                        title,
                        category: category.clone(),
                        tags,
                        source: code,
                        explanation: format!("Code example from {rel_path}"),
                    });
                }
                block_index += 1;
            }
            _ => {}
        }
    }
}

/// Strip the license header (Copyright + SPDX lines) from source.
fn strip_license_header(source: &str) -> String {
    source
        .lines()
        .skip_while(|line| {
            let trimmed = line.trim();
            trimmed.starts_with("// Copyright")
                || trimmed.starts_with("// SPDX")
                || trimmed.is_empty()
        })
        .collect::<Vec<_>>()
        .join("\n")
        .trim()
        .to_string()
}

/// Synonym map: concepts that agents commonly search for mapped to Beamtalk terminology.
const SYNONYMS: &[(&str, &[&str])] = &[
    (
        "do:",
        &[
            "loop",
            "iterate",
            "for each",
            "forEach",
            "for-each",
            "iteration",
        ],
    ),
    ("collect:", &["map", "transform", "mapping"]),
    ("select:", &["filter", "where", "filtering"]),
    ("reject:", &["filter out", "exclude"]),
    (
        "inject:into:",
        &["reduce", "fold", "accumulate", "aggregate"],
    ),
    ("detect:", &["find", "search", "first match"]),
    (
        "blocks",
        &["lambda", "closure", "anonymous function", "callback"],
    ),
    ("new", &["constructor", "instantiate", "create"]),
    (
        "Actor",
        &["async", "concurrent", "process", "gen_server", "genserver"],
    ),
    ("ifTrue:", &["if", "conditional", "branch"]),
    ("ifFalse:", &["if not", "unless", "negation"]),
    ("ifTrue:ifFalse:", &["if else", "ternary", "conditional"]),
    (
        "printString",
        &["toString", "to_string", "string conversion"],
    ),
    (
        "subclass:",
        &["inherit", "inheritance", "extends", "subclassing"],
    ),
    ("error:", &["throw", "raise", "exception"]),
    (
        "try:catch:",
        &["exception handling", "error handling", "try catch"],
    ),
    ("++", &["concatenate", "concat", "string join", "append"]),
    ("Supervisor", &["supervision", "fault tolerance", "restart"]),
    (
        "state:",
        &["instance variable", "field", "property", "member"],
    ),
    (
        "field:",
        &["instance variable", "field", "property", "member"],
    ),
    (
        "respondsTo:",
        &["duck typing", "protocol", "interface", "method check"],
    ),
    (":=", &["assignment", "assign", "set", "mutation", "mutate"]),
];

/// Add synonym tags to entries based on their existing tags and source content.
fn add_synonym_tags(entries: &mut [CorpusEntry]) {
    for entry in entries.iter_mut() {
        let mut new_tags = Vec::new();
        let source_lower = entry.source.to_lowercase();
        let existing_tags_lower: Vec<String> =
            entry.tags.iter().map(|t| t.to_lowercase()).collect();

        for &(beamtalk_term, synonyms) in SYNONYMS {
            let term_lower = beamtalk_term.to_lowercase();
            let has_term = existing_tags_lower.iter().any(|t| t.contains(&term_lower))
                || source_lower.contains(&term_lower);

            if has_term {
                for &synonym in synonyms {
                    new_tags.push(synonym.to_string());
                }
            }
        }
        entry.tags.extend(new_tags);
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Every corpus source under `docs/`, as a GitHub Actions path pattern.
    ///
    /// `ci.yml` ignores `docs/**` and must put each of these back: `just
    /// build` runs `build-corpus` over them, which fails on a duplicate entry
    /// ID, so a doc-only change to one must still build in CI before it
    /// merges (BT-4554, BT-4614). `docs_corpus_sources_trigger_full_ci`
    /// enforces it.
    const DOCS_CORPUS_SOURCE_PATTERNS: &[&str] = &["docs/learning/**", "docs/guide-*.md"];

    /// Count `- '<pattern>'` list items in a workflow file's `paths:` filters.
    fn path_filter_count(workflow: &str, pattern: &str) -> usize {
        let item = format!("- '{pattern}'");
        workflow.lines().filter(|l| l.trim() == item).count()
    }

    /// The lines of `trigger`'s block under `on:` (the `  <trigger>:` key and
    /// everything indented deeper), or an empty list when it is absent.
    fn trigger_block<'a>(workflow: &'a str, trigger: &str) -> Vec<&'a str> {
        let key = format!("  {trigger}:");
        let mut lines = workflow.lines().skip_while(|l| l.trim_end() != key);
        let mut block = Vec::new();
        if let Some(first) = lines.next() {
            block.push(first);
            for l in lines {
                if l.trim().is_empty() || l.starts_with("    ") {
                    block.push(l);
                } else if !(l.trim_start().starts_with('#') && l.starts_with("  ")) {
                    break;
                }
            }
        }
        block
    }

    /// A doc-only PR that edits a corpus source under `docs/` must run
    /// `ci.yml`, whose `just build` regenerates the corpus from it. Each
    /// source must be re-included after `!docs/**` in `ci.yml`'s one `paths:`
    /// list (the `push` trigger's). A `pull_request` always starts `ci.yml`
    /// (BT-5086) and its `changes` job applies that same list to the PR's
    /// files (`bt-ci code-filter`, `scripts/ci/ci_tool`), so the `pull_request` trigger
    /// must not carry a second, diverging `paths:` list.
    #[test]
    fn docs_corpus_sources_trigger_full_ci() {
        let learning = format!("{LEARNING_DOCS_DIR}/**");
        let guide = format!("{GUIDE_DIR}/{GUIDE_PREFIX}*.md");
        for source in [&learning, &guide] {
            assert!(
                DOCS_CORPUS_SOURCE_PATTERNS.contains(&source.as_str()),
                "corpus source {source} is missing from DOCS_CORPUS_SOURCE_PATTERNS"
            );
        }

        let root = find_repo_root();
        let ci = fs::read_to_string(root.join(".github/workflows/ci.yml"))
            .unwrap_or_else(|e| panic!("cannot read ci.yml: {e}"));

        for pattern in DOCS_CORPUS_SOURCE_PATTERNS {
            assert_eq!(
                path_filter_count(&ci, pattern),
                1,
                "ci.yml must re-include '{pattern}' after '!docs/**' in its \
                 `paths:` list (the push trigger's, which the PR `changes` job \
                 also applies), or a PR editing it skips the build that \
                 regenerates the corpus from it"
            );
        }

        let pull_request = trigger_block(&ci, "pull_request");
        assert!(
            !pull_request.is_empty(),
            "ci.yml must run on pull_request so its `ci-ok` check always exists"
        );
        assert!(
            !pull_request.iter().any(|l| l.trim() == "paths:"),
            "ci.yml's pull_request trigger must not have its own `paths:` list: \
             the `changes` job applies the push list to PRs, and a second list \
             could diverge from it"
        );
    }

    /// Regression guard: two back-to-back builds of the same source
    /// tree must serialize identically — entries sorted by id, tags sorted+
    /// deduped, no hash-collection field leaking iteration order. This pins the
    /// in-process invariant (the ordering logic). The corpus is a build output
    /// rather than a checked-in file (BT-4614), so nothing compares it across
    /// processes; this test is what keeps it reproducible.
    #[test]
    fn corpus_generation_is_deterministic() {
        let root = find_repo_root();

        let first = serde_json::to_string_pretty(&generate_corpus(&root))
            .expect("serialization must succeed");
        let second = serde_json::to_string_pretty(&generate_corpus(&root))
            .expect("serialization must succeed");

        assert_eq!(
            first, second,
            "corpus generation is non-deterministic: two builds of the same \
             source tree produced different output"
        );
        // A non-empty corpus also guards against a silent walk truncation
        // (e.g. a swallowed directory read error) regressing to an empty build.
        assert!(
            !first.is_empty() && first.contains("\"id\""),
            "corpus generation produced no entries"
        );
    }
}
