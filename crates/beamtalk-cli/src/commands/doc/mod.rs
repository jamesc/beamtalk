// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Generate HTML API documentation from Beamtalk source files.
//!
//! **DDD Context:** CLI / Documentation
//!
//! Parses `.bt` source files, extracts doc comments and class hierarchy,
//! and generates static HTML reference documentation. The generated docs
//! match what would be available at runtime via the runtime-embedded
//! documentation system (ADR 0033).
//!
//! Part of ADR 0008 (Doc Comments and API Documentation).

use beamtalk_process::outln;

mod assets;
mod extractor;
mod highlighter;
mod layout;
#[cfg(test)]
mod link_check;
mod renderer;
mod see;
mod site;

use camino::{Utf8Path, Utf8PathBuf};
use miette::{Context, IntoDiagnostic, Result};
use std::collections::HashMap;
use std::fs;
use tracing::{debug, info, instrument};

use assets::{write_css, write_search_js};
#[cfg(test)]
use extractor::MethodInfo;
use extractor::{ClassInfo, collect_inherited_methods, find_source_files, parse_class_info};
use layout::build_sidebar_html;
use renderer::{write_class_page, write_index_page};
use site::{
    SiteLinks, generate_adr_docs, generate_learning_guide, generate_prose_docs,
    write_site_landing_page,
};

/// Prose documentation pages to render from the docs/ directory.
const PROSE_PAGES: &[(&str, &str, &str)] = &[
    (
        "beamtalk-installation.md",
        "installation.html",
        "Installation",
    ),
    ("beamtalk-upgrading.md", "upgrading.html", "Upgrading"),
    ("beamtalk-tooling.md", "tooling.html", "Tooling"),
    (
        "beamtalk-agent-native-development.md",
        "agent-native-development.html",
        "Agent-Native Development",
    ),
    (
        "beamtalk-principles.md",
        "principles.html",
        "Design Principles",
    ),
    (
        "beamtalk-language-features.md",
        "language-features.html",
        "Language Features",
    ),
    // The language guide's pages (BT-7393); the page above is their index.
    ("guide-start.md", "guide-start.html", "Start Here"),
    (
        "guide-has-that.md",
        "guide-has-that.html",
        "Beamtalk Has That",
    ),
    (
        "guide-classes-and-values.md",
        "guide-classes-and-values.html",
        "Classes and Values",
    ),
    (
        "guide-messages.md",
        "guide-messages.html",
        "Messages and Operators",
    ),
    (
        "guide-blocks-and-control-flow.md",
        "guide-blocks-and-control-flow.html",
        "Blocks and Control Flow",
    ),
    (
        "guide-text-and-numbers.md",
        "guide-text-and-numbers.html",
        "Text and Numbers",
    ),
    (
        "guide-collections.md",
        "guide-collections.html",
        "Collections, Files and JSON",
    ),
    (
        "guide-pattern-matching.md",
        "guide-pattern-matching.html",
        "Patterns and Destructuring",
    ),
    ("guide-types.md", "guide-types.html", "Types"),
    (
        "guide-generics-protocols-traits.md",
        "guide-generics-protocols-traits.html",
        "Generics, Protocols and Traits",
    ),
    (
        "guide-unions-and-shapes.md",
        "guide-unions-and-shapes.html",
        "Unions, Aliases and Shapes",
    ),
    ("guide-actors.md", "guide-actors.html", "Actors"),
    (
        "guide-servers-and-timers.md",
        "guide-servers-and-timers.html",
        "Servers, Timers and Later Answers",
    ),
    (
        "guide-supervision.md",
        "guide-supervision.html",
        "Supervision",
    ),
    ("guide-erlang.md", "guide-erlang.html", "Calling Erlang"),
    (
        "guide-live-code.md",
        "guide-live-code.html",
        "Changing Running Code",
    ),
    (
        "guide-workspace-and-reflection.md",
        "guide-workspace-and-reflection.html",
        "Workspace and Reflection",
    ),
    (
        "guide-observability.md",
        "guide-observability.html",
        "Watching a Running System",
    ),
    (
        "guide-distribution.md",
        "guide-distribution.html",
        "Several Nodes",
    ),
    (
        "guide-names-and-visibility.md",
        "guide-names-and-visibility.html",
        "Names and Visibility",
    ),
    (
        "guide-tests-and-warnings.md",
        "guide-tests-and-warnings.html",
        "Tests and Warnings",
    ),
    (
        "beamtalk-syntax-rationale.md",
        "syntax-rationale.html",
        "Syntax Rationale",
    ),
    (
        "beamtalk-architecture.md",
        "architecture.html",
        "Architecture",
    ),
    ("beamtalk-ddd-model.md", "ddd-model.html", "Domain Model"),
    ("beamtalk-security.md", "security.html", "Security"),
    (
        "known-limitations.md",
        "known-limitations.html",
        "Known Limitations",
    ),
    // BT-6179: user documentation that the pages above link to. Rendering it
    // (instead of leaving the links dangling) keeps those links on-site.
    (
        "beamtalk-packages.md",
        "packages.html",
        "Packages and Dependencies",
    ),
    (
        "beamtalk-native-erlang.md",
        "native-erlang.html",
        "Native Erlang Interop",
    ),
    ("repl-protocol.md", "repl-protocol.html", "REPL Protocol"),
    (
        "cli-json-output.md",
        "cli-json-output.html",
        "CLI JSON Output",
    ),
    ("cli-workspace.md", "cli-workspace.html", "Workspace CLI"),
    ("performance.md", "performance.html", "Performance"),
];

/// Generate HTML API documentation.
///
/// Parses all `.bt` files in the given path, extracts doc comments and
/// class hierarchy, and generates static HTML to the output directory.
#[instrument(skip_all, fields(path = %path, output = %output_dir))]
pub fn run(path: &str, output_dir: &str) -> Result<()> {
    info!("Generating documentation");
    let source_path = Utf8PathBuf::from(path);
    let output_path = Utf8PathBuf::from(output_dir);

    generate_api_docs(&source_path, &output_path, "")?;

    Ok(())
}

/// Generate the full documentation site with landing page, API docs, prose pages, and ADRs.
///
/// Site structure:
/// - `/` — Landing page with navigation
/// - `/apidocs/` — API reference (class docs from `.bt` files)
/// - `/docs/` — Prose documentation pages rendered from markdown
/// - `/adr/` — Architecture Decision Records
#[instrument(skip_all, fields(lib_path = %lib_path, docs_path = %docs_path, output = %output_dir))]
pub fn run_site(lib_path: &str, docs_path: &str, output_dir: &str) -> Result<()> {
    info!("Generating documentation site");
    let output_path = Utf8PathBuf::from(output_dir);

    // Create output directory
    fs::create_dir_all(&output_path)
        .into_diagnostic()
        .wrap_err_with(|| format!("Failed to create output directory '{output_path}'"))?;

    // 1. Generate API docs in apidocs/ subdirectory
    let lib_source = Utf8PathBuf::from(lib_path);
    let apidocs_path = output_path.join("apidocs");
    generate_api_docs(&lib_source, &apidocs_path, "../")?;

    let docs_source = Utf8PathBuf::from(docs_path);

    // 2. Generate learning guide first so nav builders know whether to include the link.
    // Every rendered page, so links between sections (prose, ADR, learning) resolve.
    let site_links = SiteLinks::discover(&docs_source, PROSE_PAGES)?;
    let learning_available = generate_learning_guide(&docs_source, &output_path, &site_links)?;

    // 3. Generate ADR pages; collect link-rewriting pairs for prose rendering
    let adr_links = generate_adr_docs(&docs_source, &output_path, &site_links, learning_available)?;

    // 4. Generate prose docs in docs/ subdirectory (with ADR link rewriting)
    generate_prose_docs(
        &docs_source,
        &output_path,
        PROSE_PAGES,
        &adr_links,
        &site_links,
        learning_available,
    )?;

    // 5. Generate landing page
    write_site_landing_page(&output_path, PROSE_PAGES, learning_available)?;

    // 6. Copy images (logo SVGs, favicons) from docs/images/ to site root
    copy_images(&docs_source, &output_path)?;

    // 7. Write shared CSS to root (prose pages and landing page reference it)
    write_css(&output_path)?;

    outln!("  Site root: {output_path}/");
    Ok(())
}

/// Generate API reference docs into the given output directory.
///
/// `asset_prefix` is prepended to cross-site navigation links in the sidebar
/// (e.g., `"../"` when generating into a subdirectory like `apidocs/`).
fn generate_api_docs(
    source_path: &Utf8Path,
    output_path: &Utf8Path,
    asset_prefix: &str,
) -> Result<()> {
    // Find .bt source files
    let source_files = find_source_files(source_path)?;
    if source_files.is_empty() {
        miette::bail!("No .bt source files found in '{}'", source_path.as_str());
    }

    outln!("Generating docs for {} file(s)...", source_files.len());

    // Parse all source files to extract class info
    let mut classes = Vec::new();
    for file in &source_files {
        if let Some(class_info) = parse_class_info(source_path, file)? {
            classes.push(class_info);
        }
    }

    // Sort classes alphabetically
    classes.sort_by(|a, b| a.name.cmp(&b.name));

    // Build class hierarchy map for inherited methods
    let hierarchy: HashMap<String, String> = classes
        .iter()
        .filter_map(|c| c.superclass.as_ref().map(|s| (c.name.clone(), s.clone())))
        .collect();

    // Collect all methods by class name for inheritance lookup
    let methods_by_class: HashMap<String, &ClassInfo> =
        classes.iter().map(|c| (c.name.clone(), c)).collect();

    // Create output directory
    fs::create_dir_all(output_path)
        .into_diagnostic()
        .wrap_err_with(|| format!("Failed to create output directory '{output_path}'"))?;

    // Generate CSS and JS assets
    write_css(output_path)?;
    write_search_js(output_path, &classes)?;

    // Build sidebar HTML (shared across all pages)
    let sidebar_html = build_sidebar_html(&classes, asset_prefix);

    // Generate index page (include README.md from source dir if present, per ADR 0008)
    let readme_path = source_path.join("README.md");
    let readme = fs::read_to_string(&readme_path).ok();
    write_index_page(
        output_path,
        &classes,
        readme.as_deref(),
        &sidebar_html,
        asset_prefix,
    )?;

    // Generate per-class pages
    for class in &classes {
        let inherited = collect_inherited_methods(class, &hierarchy, &methods_by_class);
        write_class_page(
            output_path,
            class,
            &inherited,
            &methods_by_class,
            &sidebar_html,
            asset_prefix,
        )?;
    }

    info!(
        class_count = classes.len(),
        "Documentation generated successfully"
    );
    outln!("Generated documentation for {} class(es)", classes.len());
    outln!("  Output: {output_path}/");

    Ok(())
}

/// Copy `docs/images/` to `_site/images/` if the source directory exists.
///
/// Silently no-ops when `docs_source/images/` is absent so that standalone
/// `beamtalk doc` invocations (no site) are unaffected.
fn copy_images(docs_source: &Utf8Path, site_root: &Utf8Path) -> Result<()> {
    let src = docs_source.join("images");
    if !src.exists() {
        return Ok(());
    }
    let dst = site_root.join("images");
    fs::create_dir_all(&dst)
        .into_diagnostic()
        .wrap_err("Failed to create images/ output directory")?;
    for entry in fs::read_dir(&src).into_diagnostic()? {
        let entry = entry.into_diagnostic()?;
        let path = Utf8PathBuf::from_path_buf(entry.path())
            .map_err(|p| miette::miette!(beamtalk_process::utf8_path::not_utf8(&p)))?;
        if path.is_file() {
            let filename = path
                .file_name()
                .ok_or_else(|| miette::miette!("Image path has no filename: {path}"))?;
            fs::copy(&path, dst.join(filename))
                .into_diagnostic()
                .wrap_err_with(|| format!("Failed to copy image '{path}'"))?;
        }
    }
    debug!("Copied images to {dst}/");
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::fs;
    use tempfile::TempDir;

    use camino::Utf8Path;
    use extractor::{find_source_files, parse_class_info};
    use renderer::{
        html_escape, method_anchor, render_doc, render_doc_comment, render_doc_trusted, see_address,
    };
    use see::After;

    #[test]
    fn test_find_source_files_single_file() {
        let temp = TempDir::new().unwrap();
        let dir = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
        let file = dir.join("Test.bt");
        fs::write(&file, "// stub").unwrap();

        let files = find_source_files(&file).unwrap();
        assert_eq!(files.len(), 1);
    }

    #[test]
    fn test_find_source_files_directory() {
        let temp = TempDir::new().unwrap();
        let dir = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
        fs::write(dir.join("A.bt"), "// stub").unwrap();
        fs::write(dir.join("B.bt"), "// stub").unwrap();
        fs::write(dir.join("README.md"), "not bt").unwrap();

        let files = find_source_files(&dir).unwrap();
        assert_eq!(files.len(), 2);
    }

    #[test]
    fn test_find_source_files_sorted() {
        let temp = TempDir::new().unwrap();
        let dir = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
        fs::write(dir.join("Zebra.bt"), "// stub").unwrap();
        fs::write(dir.join("Alpha.bt"), "// stub").unwrap();

        let files = find_source_files(&dir).unwrap();
        assert!(files[0].as_str() < files[1].as_str());
    }

    #[test]
    fn test_find_source_files_nonexistent() {
        let result = find_source_files(Utf8Path::new("/nonexistent"));
        assert!(result.is_err());
    }

    #[test]
    fn test_find_source_files_recurses_into_subdirectories() {
        // Matches `beamtalk build`, so every class that compiles also gets
        // documented — whether it lives in `src/` or `src/collections/`.
        let temp = TempDir::new().unwrap();
        let dir = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
        fs::create_dir_all(dir.join("collections/ordered")).unwrap();
        fs::write(dir.join("object.bt"), "// stub").unwrap();
        fs::write(dir.join("collections/array.bt"), "// stub").unwrap();
        fs::write(dir.join("collections/ordered/list.bt"), "// stub").unwrap();

        let files = find_source_files(&dir).unwrap();
        assert_eq!(
            files.len(),
            3,
            "Nested classes must be documented: {files:?}"
        );
    }

    #[test]
    fn test_find_source_files_skips_build_directories() {
        // Recursion must not turn `beamtalk doc <package-root>` into "document
        // every dependency too" — `_build/deps/**` classes are not this
        // package's API.
        let temp = TempDir::new().unwrap();
        let dir = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
        fs::create_dir_all(dir.join("_build/deps/http/src")).unwrap();
        fs::create_dir_all(dir.join("target")).unwrap();
        fs::write(dir.join("Mine.bt"), "// stub").unwrap();
        fs::write(dir.join("_build/deps/http/src/HTTPClient.bt"), "// stub").unwrap();
        fs::write(dir.join("target/Stale.bt"), "// stub").unwrap();

        let files = find_source_files(&dir).unwrap();
        assert_eq!(files.len(), 1, "Only the package's own class: {files:?}");
        assert!(files[0].as_str().ends_with("Mine.bt"));
    }

    #[test]
    fn test_find_source_files_skips_a_nested_project_bt_7268() {
        // A project kept in a folder below this one is not this package's API.
        let temp = TempDir::new().unwrap();
        let dir = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
        fs::create_dir_all(dir.join("src")).unwrap();
        fs::create_dir_all(dir.join(".factory/other/src")).unwrap();
        fs::write(dir.join("beamtalk.toml"), "").unwrap();
        fs::write(dir.join("src/Aa.bt"), "// stub").unwrap();
        fs::write(dir.join(".factory/other/beamtalk.toml"), "").unwrap();
        fs::write(dir.join(".factory/other/src/Bb.bt"), "// stub").unwrap();

        let files = find_source_files(&dir).unwrap();
        assert_eq!(files, vec![dir.join("src/Aa.bt")]);
    }

    #[test]
    fn test_parse_class_info() {
        let temp = TempDir::new().unwrap();
        let dir = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
        let file = dir.join("Counter.bt");
        fs::write(
            &file,
            "/// A simple counter.\nActor subclass: Counter\n  increment => 1\n",
        )
        .unwrap();

        let info = parse_class_info(&dir, &file).unwrap().unwrap();
        assert_eq!(info.name, "Counter");
        assert_eq!(info.superclass.as_deref(), Some("Actor"));
        assert!(!info.is_sealed);
        assert!(!info.is_abstract);
        assert!(info.doc_comment.unwrap().contains("simple counter"));
        assert_eq!(info.methods.len(), 1);
        assert_eq!(info.methods[0].signature, "increment");
        assert!(!info.methods[0].is_sealed);
    }

    #[test]
    fn test_parse_class_info_sealed() {
        let temp = TempDir::new().unwrap();
        let dir = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
        let file = dir.join("Leaf.bt");
        fs::write(
            &file,
            "sealed Object subclass: Leaf\n  sealed value => 42\n",
        )
        .unwrap();

        let info = parse_class_info(&dir, &file).unwrap().unwrap();
        assert_eq!(info.name, "Leaf");
        assert!(info.is_sealed);
        assert!(!info.is_abstract);
        assert_eq!(info.methods.len(), 1);
        assert!(info.methods[0].is_sealed);
    }

    #[test]
    fn test_parse_class_info_sealed_class_methods_are_sealed_without_keyword() {
        // BT-5008: a method of a sealed class is badged sealed whether or not
        // it carries the keyword; an open class's methods keep the keyword's meaning.
        let temp = TempDir::new().unwrap();
        let dir = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
        let sealed_file = dir.join("Leaf.bt");
        fs::write(
            &sealed_file,
            "sealed Object subclass: Leaf\n  value => 42\n  class make => 1\n",
        )
        .unwrap();
        let info = parse_class_info(&dir, &sealed_file).unwrap().unwrap();
        assert!(info.methods[0].is_sealed);
        assert!(info.class_methods[0].is_sealed);

        let open_file = dir.join("Open.bt");
        fs::write(
            &open_file,
            "Object subclass: Open\n  value => 42\n  sealed other => 1\n  class make => 1\n",
        )
        .unwrap();
        let info = parse_class_info(&dir, &open_file).unwrap().unwrap();
        assert!(!info.methods[0].is_sealed);
        assert!(info.methods[1].is_sealed);
        assert!(!info.class_methods[0].is_sealed);
    }

    #[test]
    fn test_parse_class_info_abstract() {
        let temp = TempDir::new().unwrap();
        let dir = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
        let file = dir.join("Base.bt");
        fs::write(&file, "abstract Object subclass: Base\n  greet => nil\n").unwrap();

        let info = parse_class_info(&dir, &file).unwrap().unwrap();
        assert_eq!(info.name, "Base");
        assert!(!info.is_sealed);
        assert!(info.is_abstract);
    }

    #[test]
    fn test_parse_class_info_no_class() {
        let temp = TempDir::new().unwrap();
        let dir = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
        let file = dir.join("empty.bt");
        fs::write(&file, "x := 42\n").unwrap();

        let info = parse_class_info(&dir, &file).unwrap();
        assert!(info.is_none());
    }

    #[test]
    fn test_parse_class_info_parse_error_returns_none() {
        // A stray unmatched closing paren is a genuine syntax error (not just
        // "no class definition"), exercising the `has_errors` bail branch —
        // distinct from `test_parse_class_info_no_class` above.
        let temp = TempDir::new().unwrap();
        let dir = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
        let file = dir.join("broken.bt");
        let source = "Object subclass: Broken\n  foo => )\n";
        fs::write(&file, source).unwrap();

        let tokens = beamtalk_core::source_analysis::lex_with_eof(source);
        let (_module, diagnostics) = beamtalk_core::source_analysis::parse(tokens);
        assert!(
            diagnostics
                .iter()
                .any(|d| d.severity == beamtalk_core::source_analysis::Severity::Error),
            "fixture must actually contain a parse error for this test to be meaningful"
        );

        let info = parse_class_info(&dir, &file).unwrap();
        assert!(
            info.is_none(),
            "parse errors must yield None, not a partial ClassInfo"
        );
    }

    #[test]
    fn test_parse_class_info_binary_and_keyword_selectors_and_class_methods() {
        // Exercises `format_signature`'s Binary and Keyword arms (only the
        // Unary arm was covered above) plus the `class_methods` mapping,
        // which is otherwise untouched by every other `parse_class_info` test.
        let temp = TempDir::new().unwrap();
        let dir = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
        let file = dir.join("Vector.bt");
        fs::write(
            &file,
            "Object subclass: Vector\n  + other :: Vector -> Vector => self\n  at: index :: Integer put: value :: Object -> Object => value\n  class zero => self new\n",
        )
        .unwrap();

        let info = parse_class_info(&dir, &file).unwrap().unwrap();
        assert_eq!(info.name, "Vector");
        assert_eq!(
            info.methods
                .iter()
                .map(|m| m.signature.as_str())
                .collect::<Vec<_>>(),
            vec!["+ other", "at: index put: value"]
        );
        assert_eq!(info.class_methods.len(), 1);
        assert_eq!(info.class_methods[0].signature, "zero");
    }

    #[test]
    fn test_html_escape() {
        assert_eq!(html_escape("<div>"), "&lt;div&gt;");
        assert_eq!(html_escape("a & b"), "a &amp; b");
        assert_eq!(html_escape("\"hi\""), "&quot;hi&quot;");
    }

    #[test]
    fn test_method_anchor() {
        assert_eq!(method_anchor("increment"), "increment");
        assert_eq!(method_anchor("+ other"), "plus-other");
        assert_eq!(method_anchor("- other"), "minus-other");
        assert_eq!(method_anchor("* other"), "star-other");
        assert_eq!(
            method_anchor("at: index put: value"),
            "at--index-put--value"
        );
        assert_eq!(method_anchor("/= other"), "slasheq-other");
        assert_eq!(method_anchor("<= other"), "lteq-other");
    }

    #[test]
    fn test_render_doc_basic() {
        let html = render_doc("Hello world.");
        assert!(html.contains("<p>Hello world.</p>"));
    }

    #[test]
    fn test_render_doc_code_block() {
        let html = render_doc("Example:\n```beamtalk\n3 + 4\n```");
        assert!(html.contains("<pre><code class=\"language-beamtalk\">"));
        // Content is syntax-highlighted, so check for the number spans
        assert!(html.contains("hl-number"));
    }

    #[test]
    fn test_render_doc_heading() {
        let html = render_doc("## Examples");
        assert!(html.contains("<h2>Examples</h2>"));
    }

    #[test]
    fn test_render_doc_inline_code() {
        let html = render_doc("use `foo` here");
        assert!(html.contains("<code>foo</code>"));
    }

    #[test]
    fn test_render_doc_table() {
        let md = "| A | B |\n|---|---|\n| 1 | 2 |";
        let html = render_doc(md);
        assert!(html.contains("<table>"));
        assert!(html.contains("</table>"));
        // Table renders with header and body rows
        assert!(html.contains("<thead>"));
        assert!(html.contains("<th>"));
        assert!(html.contains("<tbody>"));
    }

    #[test]
    fn test_render_doc_link() {
        let html = render_doc("[click](https://example.com)");
        assert!(html.contains("<a href=\"https://example.com\">click</a>"));
    }

    #[test]
    fn test_render_doc_bold_italic() {
        let html = render_doc("**bold** and *italic*");
        assert!(html.contains("<strong>bold</strong>"));
        assert!(html.contains("<em>italic</em>"));
    }

    #[test]
    fn test_render_doc_list() {
        let html = render_doc("- one\n- two");
        assert!(html.contains("<ul>"));
        assert!(html.contains("<li>one</li>"));
    }

    /// The IDE and `:help` read the same cases (see the fixture).
    #[test]
    fn test_render_doc_comment_see_lines_conformance() {
        #[derive(serde::Deserialize)]
        struct Case {
            name: String,
            doc: String,
            body: String,
            see: Vec<Line>,
        }
        #[derive(serde::Deserialize)]
        struct Line {
            name: String,
            link: bool,
            about: Option<String>,
            then: Option<String>,
        }
        #[derive(serde::Deserialize)]
        struct Fixture {
            cases: Vec<Case>,
        }
        let fixture: Fixture =
            serde_json::from_str(include_str!("../../../tests/fixtures/doc_see_cases.json"))
                .unwrap();
        let known = see_classes();
        let classes = known.iter().map(|c| (c.name.clone(), c)).collect();

        assert!(!fixture.cases.is_empty());
        for case in fixture.cases {
            let (body, sees) = super::see::split(&case.doc);
            assert_eq!(body, case.body, "{}", case.name);
            assert_eq!(sees.len(), case.see.len(), "{}", case.name);
            for (see, line) in sees.iter().zip(case.see) {
                assert_eq!(see.name, line.name, "{}", case.name);
                let after = match (line.about, line.then) {
                    (Some(about), _) => After::About(about),
                    (_, Some(then)) => After::Then(then),
                    _ => After::Nothing,
                };
                assert_eq!(see.after, after, "{}", case.name);
                let target = see.target.as_ref();
                let address = target.and_then(|target| see_address(target, &classes));
                assert_eq!(address.is_some(), line.link, "{}: {}", case.name, see.name);
            }
        }
    }

    /// The classes of `doc_see_cases.json`.
    fn see_classes() -> [ClassInfo; 2] {
        let method = |selector: &str, signature: &str| MethodInfo {
            selector: selector.to_string(),
            signature: signature.to_string(),
            doc_comment: None,
            line_number: None,
            is_sealed: false,
            is_internal: false,
        };
        let class = |name: &str, superclass: Option<&str>, methods, class_methods| ClassInfo {
            name: name.to_string(),
            superclass: superclass.map(String::from),
            is_sealed: false,
            is_abstract: false,
            is_internal: false,
            doc_comment: None,
            methods,
            class_methods,
            source_file: None,
            source_root: None,
        };
        [
            class(
                "Object",
                None,
                vec![method("printString", "printString")],
                vec![],
            ),
            class(
                "Actor",
                Some("Object"),
                vec![
                    method("withTimeout:", "withTimeout: ms"),
                    method("+", "+ other"),
                ],
                vec![method("spawn", "spawn")],
            ),
        ]
    }

    #[test]
    fn test_see_address_of_a_method_on_both_sides() {
        let mut known = see_classes();
        known[1].methods[1].selector = "spawn".to_string();
        known[1].methods[1].signature = "spawn".to_string();
        let classes = known.iter().map(|c| (c.name.clone(), c)).collect();
        let html = render_doc_comment("@see Actor#spawn\n@see Actor class#spawn", &classes);
        assert!(html.contains("\"Actor.html#instance-spawn\""), "{html}");
        assert!(html.contains("\"Actor.html#spawn\""), "{html}");
    }

    #[test]
    fn test_render_doc_comment_see_also() {
        let known = see_classes();
        let classes = known.iter().map(|c| (c.name.clone(), c)).collect();
        let html = render_doc_comment(
            "Text.\n\n@see Actor (for `x` and <b>)\n@see Actor#withTimeout: (for y)\n\
             @see Actor - z\n@see Actor#printString\n@see # no\n@see [a](https://b.example)\n@see `c`\n@see 3. d\n@see ***\n@see ~~~ e\n@see *f*\n@see Actor#*\n\n## Examples",
            &classes,
        );
        assert_eq!(
            html,
            "<p>Text.</p>\n<h2>Examples</h2>\n<h2>See also</h2>\n<ul class=\"see-also\">\n\
             <li><a href=\"Actor.html\">Actor</a>: for <code>x</code> and &lt;b&gt;</li>\n\
             <li><a href=\"Actor.html#withTimeout--ms\">Actor » withTimeout:</a> for y</li>\n\
             <li><a href=\"Actor.html\">Actor</a> - z</li>\n\
             <li><a href=\"Object.html#printString\">Actor » printString</a></li>\n\
             <li># no</li>\n<li><a href=\"https://b.example\">a</a></li>\n<li><code>c</code></li>\n\
             <li>3. d</li>\n<li>***</li>\n<li>~~~ e</li>\n<li><em>f</em></li>\n\
             <li>Actor » *</li>\n</ul>\n"
        );
        assert!(!render_doc_comment("Text.", &classes).contains("See also"));
    }

    #[test]
    fn test_render_doc_sanitizes_raw_html() {
        let html = render_doc("<script>alert('xss')</script>");
        assert!(!html.contains("<script>"));
        assert!(html.contains("&lt;script&gt;"));
    }

    #[test]
    fn test_render_doc_drops_html_comments() {
        // Multi-line block comment (as seen in stdlib/src/README.md)
        let multiline = "<!--\nCopyright 2026 James Casey\nSPDX-License-Identifier: Apache-2.0\n-->\n# Title\n\nBody.";
        let html = render_doc(multiline);
        assert!(
            !html.contains("<!--"),
            "HTML comment delimiters should be removed"
        );
        assert!(
            !html.contains("Copyright"),
            "license text should not appear in output"
        );
        assert!(
            html.contains("<h1>Title</h1>"),
            "content after comment should render"
        );

        // Single-line inline comment
        let inline = "<!-- short comment -->\n# Title\n";
        let html = render_doc(inline);
        assert!(!html.contains("<!--"), "inline comment should be removed");

        // Inline comment within paragraph text
        let inline2 = "Before <!-- note --> after.";
        let html = render_doc(inline2);
        assert!(
            !html.contains("<!--"),
            "inline comment in paragraph should be removed"
        );
    }

    #[test]
    fn test_render_doc_trusted_preserves_details_blocks() {
        let md = "Some text.\n\n<details>\n<summary>Hint</summary>\n\nThe answer is 42.\n\n</details>\n\nMore text.";
        let html = render_doc_trusted(md);
        assert!(
            html.contains("<details>"),
            "trusted render should preserve <details> tag, got: {html}"
        );
        assert!(
            html.contains("<summary>"),
            "trusted render should preserve <summary> tag, got: {html}"
        );
        assert!(
            html.contains("</details>"),
            "trusted render should preserve closing </details> tag"
        );
        assert!(
            html.contains("The answer is 42."),
            "hint content should be present"
        );

        // Untrusted render should escape the same content
        let escaped = render_doc(md);
        assert!(
            !escaped.contains("<details>"),
            "untrusted render should escape <details> tag"
        );
    }

    #[test]
    fn test_render_doc_trusted_still_drops_comments() {
        let md = "<!-- license -->\n# Title\n\nBody.";
        let html = render_doc_trusted(md);
        assert!(
            !html.contains("<!--"),
            "trusted render should still drop HTML comments"
        );
        assert!(
            !html.contains("license"),
            "comment content should not appear"
        );
        assert!(
            html.contains("<h1 id=\"title\">Title</h1>"),
            "non-comment content should render"
        );
    }

    #[test]
    fn test_collect_inherited_methods() {
        let parent = ClassInfo {
            name: "Parent".into(),
            superclass: None,
            is_sealed: false,
            is_abstract: false,
            is_internal: false,
            doc_comment: None,
            methods: vec![MethodInfo {
                selector: "parentMethod".to_string(),
                signature: "parentMethod".into(),
                doc_comment: None,
                line_number: None,
                is_sealed: false,
                is_internal: false,
            }],
            class_methods: vec![],
            source_file: None,
            source_root: None,
        };
        let child = ClassInfo {
            name: "Child".into(),
            superclass: Some("Parent".into()),
            is_sealed: false,
            is_abstract: false,
            is_internal: false,
            doc_comment: None,
            methods: vec![],
            class_methods: vec![],
            source_file: None,
            source_root: None,
        };

        let hierarchy: HashMap<String, String> = [("Child".into(), "Parent".into())].into();
        let methods_by_class: HashMap<String, &ClassInfo> =
            [("Parent".into(), &parent), ("Child".into(), &child)].into();

        let inherited = collect_inherited_methods(&child, &hierarchy, &methods_by_class);
        assert_eq!(inherited.len(), 1);
        assert_eq!(inherited[0].0, "Parent");
        assert_eq!(inherited[0].1.len(), 1);
    }

    #[test]
    fn test_generate_full_docs() {
        let temp = TempDir::new().unwrap();
        let src_dir = Utf8PathBuf::from_path_buf(temp.path().join("src")).unwrap();
        let out_dir = Utf8PathBuf::from_path_buf(temp.path().join("out")).unwrap();
        fs::create_dir_all(&src_dir).unwrap();

        fs::write(
            src_dir.join("Counter.bt"),
            "/// A counter class.\nActor subclass: Counter\n  /// Increment by one.\n  increment => 1\n",
        )
        .unwrap();

        run(src_dir.as_str(), out_dir.as_str()).unwrap();

        // Verify output files exist
        assert!(out_dir.join("index.html").exists());
        assert!(out_dir.join("Counter.html").exists());
        assert!(out_dir.join("style.css").exists());
        assert!(out_dir.join("search.js").exists());

        // Verify content
        let index = fs::read_to_string(out_dir.join("index.html")).unwrap();
        assert!(index.contains("Counter"));
        assert!(index.contains("A counter class."));

        let class_page = fs::read_to_string(out_dir.join("Counter.html")).unwrap();
        assert!(class_page.contains("Counter"));
        assert!(class_page.contains("increment"));
        assert!(class_page.contains("Increment by one."));
        assert!(class_page.contains("Actor"));
        // Non-sealed, non-abstract class should not have badges
        assert!(!class_page.contains("badge-sealed"));
        assert!(!class_page.contains("badge-abstract"));
    }

    #[test]
    fn test_generate_docs_sealed_abstract_badges() {
        let temp = TempDir::new().unwrap();
        let src_dir = Utf8PathBuf::from_path_buf(temp.path().join("src")).unwrap();
        let out_dir = Utf8PathBuf::from_path_buf(temp.path().join("out")).unwrap();
        fs::create_dir_all(&src_dir).unwrap();

        fs::write(
            src_dir.join("Leaf.bt"),
            "sealed Object subclass: Leaf\n  sealed value => 42\n  name => nil\n",
        )
        .unwrap();
        fs::write(
            src_dir.join("Base.bt"),
            "abstract Object subclass: Base\n  greet => nil\n",
        )
        .unwrap();

        run(src_dir.as_str(), out_dir.as_str()).unwrap();

        let leaf_page = fs::read_to_string(out_dir.join("Leaf.html")).unwrap();
        assert!(leaf_page.contains("badge-sealed"));
        assert!(!leaf_page.contains("badge-abstract"));
        // Sealed method should have a badge
        assert!(leaf_page.contains("value"));

        let base_page = fs::read_to_string(out_dir.join("Base.html")).unwrap();
        assert!(base_page.contains("badge-abstract"));
        assert!(!base_page.contains("badge-sealed"));
    }

    /// BT-7390: internal classes and methods stay documented, marked as such (ADR 0071).
    #[test]
    fn test_generate_docs_internal_badges_bt_7390() {
        let temp = TempDir::new().unwrap();
        let src_dir = Utf8PathBuf::from_path_buf(temp.path().join("src")).unwrap();
        let out_dir = Utf8PathBuf::from_path_buf(temp.path().join("out")).unwrap();
        fs::create_dir_all(&src_dir).unwrap();
        fs::write(
            src_dir.join("Helper.bt"),
            "internal Object subclass: Helper\n  name => nil\n",
        )
        .unwrap();
        fs::write(
            src_dir.join("Tool.bt"),
            "Object subclass: Tool\n  internal step => nil\n  run => nil\n",
        )
        .unwrap();

        run(src_dir.as_str(), out_dir.as_str()).unwrap();

        let badges = |page: &str| {
            fs::read_to_string(out_dir.join(page))
                .unwrap()
                .matches("badge-internal")
                .count()
        };
        assert_eq!(badges("Helper.html"), 1, "the class");
        assert_eq!(
            badges("Tool.html"),
            1,
            "`step`, neither the class nor `run`"
        );
        assert_eq!(badges("index.html"), 1, "`Helper`, not `Tool`");
    }

    #[test]
    fn test_generate_cross_references() {
        let temp = TempDir::new().unwrap();
        let src_dir = Utf8PathBuf::from_path_buf(temp.path().join("src")).unwrap();
        let out_dir = Utf8PathBuf::from_path_buf(temp.path().join("out")).unwrap();
        fs::create_dir_all(&src_dir).unwrap();

        fs::write(
            src_dir.join("Parent.bt"),
            "Object subclass: Parent\n  base => 1\n",
        )
        .unwrap();
        fs::write(
            src_dir.join("Child.bt"),
            "Parent subclass: Child\n  extra => 2\n",
        )
        .unwrap();

        run(src_dir.as_str(), out_dir.as_str()).unwrap();

        let child_page = fs::read_to_string(out_dir.join("Child.html")).unwrap();
        // Should link to Parent
        assert!(child_page.contains("Parent.html"));
    }

    #[test]
    fn test_generate_site() {
        let temp = TempDir::new().unwrap();
        let lib_dir = Utf8PathBuf::from_path_buf(temp.path().join("stdlib/src")).unwrap();
        let docs_dir = Utf8PathBuf::from_path_buf(temp.path().join("docs")).unwrap();
        let out_dir = Utf8PathBuf::from_path_buf(temp.path().join("site")).unwrap();
        fs::create_dir_all(&lib_dir).unwrap();
        fs::create_dir_all(&docs_dir).unwrap();

        fs::write(
            lib_dir.join("Counter.bt"),
            "/// A counter.\nActor subclass: Counter\n  increment => 1\n",
        )
        .unwrap();
        fs::write(
            docs_dir.join("beamtalk-installation.md"),
            "# Installation\n\nInstall Beamtalk from a release archive.",
        )
        .unwrap();
        fs::write(
            docs_dir.join("beamtalk-language-features.md"),
            "# Language Features\n\nBeamtalk syntax overview.",
        )
        .unwrap();
        fs::write(
            docs_dir.join("beamtalk-principles.md"),
            "# Design Principles\n\nCore philosophy.",
        )
        .unwrap();
        fs::write(
            docs_dir.join("beamtalk-architecture.md"),
            "# Architecture\n\nCompiler pipeline.",
        )
        .unwrap();
        fs::write(
            docs_dir.join("beamtalk-agent-native-development.md"),
            "# Agent-Native Development\n\nAI agents.",
        )
        .unwrap();
        fs::write(
            docs_dir.join("beamtalk-syntax-rationale.md"),
            "# Syntax Rationale\n\nWhy Beamtalk syntax diverges from Smalltalk.",
        )
        .unwrap();
        fs::write(
            docs_dir.join("beamtalk-ddd-model.md"),
            "# Domain Model\n\nDDD bounded contexts.",
        )
        .unwrap();
        fs::write(
            docs_dir.join("beamtalk-security.md"),
            "# Security\n\nSecurity model.",
        )
        .unwrap();
        fs::write(
            docs_dir.join("beamtalk-tooling.md"),
            "# Tooling\n\nCLI and REPL.",
        )
        .unwrap();
        fs::write(
            docs_dir.join("known-limitations.md"),
            "# Known Limitations\n\nWhat's not yet supported.",
        )
        .unwrap();
        // BT-6179: the other user docs in PROSE_PAGES
        for (src, _, _) in PROSE_PAGES {
            let page = docs_dir.join(src);
            if !page.exists() {
                fs::write(page, "# Stub\n\nStub content.\n").unwrap();
            }
        }

        run_site(lib_dir.as_str(), docs_dir.as_str(), out_dir.as_str()).unwrap();

        // Landing page exists and links to all sections
        let landing = fs::read_to_string(out_dir.join("index.html")).unwrap();
        assert!(landing.contains("Beamtalk"));
        assert!(landing.contains("apidocs/"));
        assert!(landing.contains("docs/language-features.html"));
        // The guide's pages are reached through its index, not a card each.
        assert!(!landing.contains("docs/guide-"));

        // API docs in subdirectory
        assert!(out_dir.join("apidocs/index.html").exists());
        assert!(out_dir.join("apidocs/Counter.html").exists());
        assert!(out_dir.join("apidocs/style.css").exists());

        // API docs have cross-navigation back to home
        let api_index = fs::read_to_string(out_dir.join("apidocs/index.html")).unwrap();
        assert!(api_index.contains("../"));

        // Prose docs (including new Tooling page)
        assert!(out_dir.join("docs/language-features.html").exists());
        assert!(out_dir.join("docs/principles.html").exists());
        assert!(out_dir.join("docs/tooling.html").exists());
        assert!(out_dir.join("docs/known-limitations.html").exists());

        let prose = fs::read_to_string(out_dir.join("docs/language-features.html")).unwrap();
        assert!(prose.contains("Language Features"));
        assert!(prose.contains("../style.css"));
        assert!(prose.contains("../apidocs/"));
        // Prose nav includes Home link
        assert!(prose.contains("../\">Home</a>"));

        // ADR index (no ADR dir in test, so directory is absent but run_site succeeds)
        // The adr/ dir is only created when docs/ADR/ exists in the source

        // Root CSS
        assert!(out_dir.join("style.css").exists());
    }

    #[test]
    fn test_copy_images_copies_files() {
        let temp = TempDir::new().unwrap();
        let docs_dir = Utf8PathBuf::from_path_buf(temp.path().join("docs")).unwrap();
        let img_src = docs_dir.join("images");
        let site_dir = Utf8PathBuf::from_path_buf(temp.path().join("site")).unwrap();
        fs::create_dir_all(&img_src).unwrap();
        fs::create_dir_all(&site_dir).unwrap();

        fs::write(img_src.join("logo.svg"), "<svg/>").unwrap();
        fs::write(img_src.join("favicon.ico"), [0u8; 4]).unwrap();

        copy_images(&docs_dir, &site_dir).unwrap();

        assert!(site_dir.join("images/logo.svg").exists());
        assert!(site_dir.join("images/favicon.ico").exists());
        let content = fs::read_to_string(site_dir.join("images/logo.svg")).unwrap();
        assert_eq!(content, "<svg/>");
    }

    #[test]
    fn test_copy_images_no_op_when_absent() {
        let temp = TempDir::new().unwrap();
        let docs_dir = Utf8PathBuf::from_path_buf(temp.path().join("docs")).unwrap();
        let site_dir = Utf8PathBuf::from_path_buf(temp.path().join("site")).unwrap();
        fs::create_dir_all(&docs_dir).unwrap();
        fs::create_dir_all(&site_dir).unwrap();

        // No docs/images/ dir — should succeed without creating site/images/
        copy_images(&docs_dir, &site_dir).unwrap();
        assert!(!site_dir.join("images").exists());
    }

    #[test]
    fn test_generate_site_with_learning_guide() {
        let temp = TempDir::new().unwrap();
        let lib_dir = Utf8PathBuf::from_path_buf(temp.path().join("stdlib/src")).unwrap();
        let docs_dir = Utf8PathBuf::from_path_buf(temp.path().join("docs")).unwrap();
        let learning_dir = docs_dir.join("learning");
        let out_dir = Utf8PathBuf::from_path_buf(temp.path().join("site")).unwrap();
        fs::create_dir_all(&lib_dir).unwrap();
        fs::create_dir_all(&learning_dir).unwrap();

        fs::write(
            lib_dir.join("Counter.bt"),
            "/// A counter.\nActor subclass: Counter\n  increment => 1\n",
        )
        .unwrap();

        // Minimal prose pages required by PROSE_PAGES
        for (src, _out, title) in PROSE_PAGES {
            let fname = src.to_string();
            fs::write(
                docs_dir.join(&fname),
                format!("# {title}\n\nStub content.\n"),
            )
            .unwrap();
        }

        // Two learning chapters
        fs::write(
            learning_dir.join("01-getting-started.md"),
            "# Getting Started\n\nHello world.\n\n```beamtalk\n\"hello\" size // => 5\n```\n",
        )
        .unwrap();
        fs::write(
            learning_dir.join("02-basic-types.md"),
            "# Basic Types\n\nIntegers and floats.\n",
        )
        .unwrap();

        run_site(lib_dir.as_str(), docs_dir.as_str(), out_dir.as_str()).unwrap();

        // Learning guide index
        assert!(out_dir.join("learning/index.html").exists());
        let index = fs::read_to_string(out_dir.join("learning/index.html")).unwrap();
        assert!(index.contains("Getting Started"));
        assert!(index.contains("Basic Types"));
        assert!(index.contains("01-getting-started.html"));

        // Individual chapter pages
        assert!(out_dir.join("learning/01-getting-started.html").exists());
        assert!(out_dir.join("learning/02-basic-types.html").exists());
        let ch1 = fs::read_to_string(out_dir.join("learning/01-getting-started.html")).unwrap();
        assert!(ch1.contains("Getting Started"));
        assert!(ch1.contains("../style.css"));
        // Chapter nav lists both chapters
        assert!(ch1.contains("02-basic-types.html"));

        // Landing page has a "Learn Beamtalk" card
        let landing = fs::read_to_string(out_dir.join("index.html")).unwrap();
        assert!(landing.contains("learning/"));
        assert!(landing.contains("Learn Beamtalk"));
    }
}
