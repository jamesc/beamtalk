// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! HTML rendering for API documentation pages and utility helpers.
//!
//! **DDD Context:** CLI / Documentation

use camino::Utf8Path;
use miette::{Context, IntoDiagnostic, Result};
use std::collections::HashMap;
use std::fmt::Write as _;
use std::fs;
use tracing::debug;

use super::extractor::{ClassInfo, MethodInfo};
use super::highlighter::highlight_beamtalk;
use super::layout::{page_footer, page_header, write_hierarchy_tree};
use super::see::{self, After, See, Target};

// Re-export the shared implementation so `doc/highlighter.rs`, `doc/layout.rs`,
// `doc/site.rs`, and tests in `doc/mod.rs` can still reach it via
// `use super::renderer::html_escape` without any changes to those call sites.
pub(super) use crate::commands::util::html_escape;

/// Convert a class name to a link if the class exists in the docs.
pub(super) fn class_link(name: &str, classes: &HashMap<String, &ClassInfo>) -> String {
    if classes.contains_key(name) {
        format!("<a href=\"{name}.html\">{name}</a>")
    } else {
        html_escape(name)
    }
}

/// Render trusted first-party markdown as HTML, preserving structural HTML.
///
/// Use this for learning guide chapters, prose docs, and ADR pages where
/// the markdown source is trusted first-party content that may contain
/// HTML elements like `<details>` / `<summary>` for collapsible sections.
///
/// HTML comments are still stripped, but other HTML is passed through.
pub(super) fn render_doc_trusted(doc: &str) -> String {
    render_doc_inner(doc, true)
}

/// Render markdown doc comment as HTML.
///
/// Uses `pulldown-cmark` for full `CommonMark` + GFM table support.
/// Beamtalk code blocks get syntax highlighting via `highlight_beamtalk()`.
///
/// Raw HTML events are escaped to prevent injection from doc comments.
/// Block-level HTML comments (`<!-- … -->`) are silently dropped so that
/// license headers in README files do not appear in rendered output.
pub(super) fn render_doc(doc: &str) -> String {
    render_doc_inner(doc, false)
}

/// Render the doc comment of a class or a method as HTML.
///
/// Like [`render_doc`], but its `@see` lines are a list at the end, in which each
/// class and method that is one of `classes` or in one is a link.
pub(super) fn render_doc_comment(doc: &str, classes: &HashMap<String, &ClassInfo>) -> String {
    let (body, sees) = see::split(doc);
    let mut html = render_doc_inner(&body, false);
    if !sees.is_empty() {
        html.push_str("<h2>See also</h2>\n<ul class=\"see-also\">\n");
        for see in &sees {
            let _ = writeln!(html, "<li>{}</li>", see_html(see, classes));
        }
        html.push_str("</ul>\n");
    }
    html
}

fn see_html(see: &See, classes: &HashMap<String, &ClassInfo>) -> String {
    let address = see.target.as_ref().and_then(|t| see_address(t, classes));
    // The text can have code and links in it, as any other.
    let mut line = match (&see.target, address) {
        (Some(_), Some(address)) => format!("[{}]({address})", markdown_escape(&see.name)),
        (Some(_), None) => markdown_escape(&see.name),
        // So that no block starts here.
        (None, _) if see.name.starts_with(['#', '>', '-', '+']) || see.name.starts_with("* ") => {
            format!("\\{}", see.name)
        }
        (None, _) => see.name.clone(),
    };
    match &see.after {
        After::Nothing => {}
        // A keyword selector has its colon.
        After::About(about) if see.name.ends_with(':') => {
            let _ = write!(line, " {about}");
        }
        After::About(about) => {
            let _ = write!(line, ": {about}");
        }
        After::Then(then) if then.starts_with(['.', ',', ':', ';']) => line.push_str(then),
        After::Then(then) => {
            let _ = write!(line, " {then}");
        }
    }
    let html = render_doc_inner(&line, false);
    let html = html.trim_end();
    html.strip_prefix("<p>")
        .and_then(|html| html.strip_suffix("</p>"))
        .unwrap_or(html)
        .to_string()
}

/// The page of a class, or the place on it of a method, which can be inherited.
pub(super) fn see_address(
    target: &Target,
    classes: &HashMap<String, &ClassInfo>,
) -> Option<String> {
    let mut class = classes.get(&target.class)?;
    let Some((selector, on_class)) = &target.method else {
        return Some(format!("{}.html", class.name));
    };
    // No chain is longer than the number of classes, but one in a wrong source.
    for _ in 0..classes.len() {
        let methods = if *on_class {
            &class.class_methods
        } else {
            &class.methods
        };
        if let Some(method) = methods.iter().find(|m| m.selector == *selector) {
            let anchor = if *on_class {
                method_anchor(&method.signature)
            } else {
                instance_anchor(class, method)
            };
            return Some(format!("{}.html#{anchor}", class.name));
        }
        class = classes.get(class.superclass.as_ref()?)?;
    }
    None
}

fn markdown_escape(text: &str) -> String {
    let mut escaped = String::with_capacity(text.len());
    for c in text.chars() {
        if c.is_ascii_punctuation() {
            escaped.push('\\');
        }
        escaped.push(c);
    }
    escaped
}

/// Inner implementation shared by `render_doc`, `render_doc_comment` and
/// `render_doc_trusted`.
fn render_doc_inner(doc: &str, trusted: bool) -> String {
    use pulldown_cmark::{CodeBlockKind, CowStr, Event, Options, Parser, Tag, TagEnd};

    let options =
        Options::ENABLE_TABLES | Options::ENABLE_STRIKETHROUGH | Options::ENABLE_HEADING_ATTRIBUTES;
    let parser = Parser::new_ext(doc, options);

    let mut html = String::new();
    let mut code_text = String::new();
    let mut in_beamtalk_code = false;
    let mut in_code_block = false;

    // pulldown-cmark 0.13 emits HtmlBlock content as one Event::Html per line,
    // wrapped by Start(HtmlBlock)/End(HtmlBlock).  We must collect all events
    // first so we can examine each HtmlBlock span as a whole before deciding
    // whether it is a pure comment and should be dropped.
    let raw_events: Vec<Event<'_>> = parser.collect();
    let events = if trusted {
        strip_html_comments_trusted(raw_events)
    } else {
        strip_html_comments(raw_events)
    };

    // Trusted prose gets GitHub-style heading ids so `page.md#section` links
    // (rewritten to `page.html#section`) have an anchor to land on (BT-6179).
    let events = if trusted {
        add_heading_ids(&events)
    } else {
        events
    };

    let events = events.into_iter().filter_map(|event| match event {
        Event::Start(Tag::CodeBlock(ref kind)) => {
            let lang = match kind {
                CodeBlockKind::Fenced(lang) => lang.as_ref(),
                CodeBlockKind::Indented => "",
            };
            in_beamtalk_code = lang.is_empty() || lang == "beamtalk";
            in_code_block = true;
            code_text.clear();
            let css_class = if in_beamtalk_code {
                " class=\"language-beamtalk\""
            } else {
                ""
            };
            Some(Event::Html(CowStr::from(format!("<pre><code{css_class}>"))))
        }
        Event::End(TagEnd::CodeBlock) => {
            let body = if in_beamtalk_code {
                highlight_beamtalk(&code_text)
            } else {
                html_escape(&code_text)
            };
            in_code_block = false;
            code_text.clear();
            Some(Event::Html(CowStr::from(format!("{body}</code></pre>\n"))))
        }
        Event::Text(text) if in_code_block => {
            code_text.push_str(&text);
            None
        }
        _ if in_code_block => None,
        other => Some(other),
    });

    pulldown_cmark::html::push_html(&mut html, events);
    html
}

/// GitHub's heading slug: lowercase, keep alphanumerics, `-` and `_`, turn
/// spaces into `-`, drop everything else.
pub(super) fn github_slug(text: &str) -> String {
    text.chars()
        .filter_map(|c| {
            if c.is_alphanumeric() || c == '-' || c == '_' {
                Some(c.to_lowercase().collect::<String>())
            } else if c == ' ' {
                Some("-".to_string())
            } else {
                None
            }
        })
        .collect()
}

/// Give every heading without an explicit `{#id}` a GitHub-style slug id,
/// suffixing `-1`, `-2`, … on repeats exactly as GitHub does.
fn add_heading_ids<'a>(events: &[pulldown_cmark::Event<'a>]) -> Vec<pulldown_cmark::Event<'a>> {
    use pulldown_cmark::{CowStr, Event, Tag, TagEnd};
    use std::collections::HashMap;

    let mut seen: HashMap<String, usize> = HashMap::new();
    let mut out: Vec<Event<'_>> = Vec::with_capacity(events.len());
    let mut i = 0;
    while i < events.len() {
        if let Event::Start(Tag::Heading {
            level,
            id,
            classes,
            attrs,
        }) = &events[i]
        {
            let mut text = String::new();
            let mut j = i + 1;
            while j < events.len() && !matches!(events[j], Event::End(TagEnd::Heading(_))) {
                if let Event::Text(t) | Event::Code(t) = &events[j] {
                    text.push_str(t);
                }
                j += 1;
            }
            let new_id = if let Some(explicit) = id {
                explicit.clone()
            } else {
                let base = github_slug(&text);
                let n = seen.entry(base.clone()).or_insert(0);
                let slug = if *n == 0 {
                    base.clone()
                } else {
                    format!("{base}-{n}")
                };
                *n += 1;
                CowStr::from(slug)
            };
            out.push(Event::Start(Tag::Heading {
                level: *level,
                id: Some(new_id),
                classes: classes.clone(),
                attrs: attrs.clone(),
            }));
        } else {
            out.push(events[i].clone());
        }
        i += 1;
    }
    out
}

/// Remove HTML comment blocks from a pulldown-cmark event stream.
///
/// pulldown-cmark emits each `HtmlBlock` as a `Start(HtmlBlock)` sentinel,
/// one `Event::Html` per source line, then `End(HtmlBlock)`.  We accumulate
/// the full block text and drop the entire span when it is a pure HTML comment
/// (`<!-- … -->`).  Non-comment HTML blocks are emitted as escaped
/// `Event::Text` to prevent markup injection.
///
/// Inline HTML comments (`Event::InlineHtml`) that are a pure comment on a
/// single token are also dropped; other inline HTML is escaped.
fn strip_html_comments(events: Vec<pulldown_cmark::Event<'_>>) -> Vec<pulldown_cmark::Event<'_>> {
    use pulldown_cmark::{CowStr, Event, Tag, TagEnd};

    let mut out = Vec::with_capacity(events.len());
    let mut iter = events.into_iter();

    while let Some(event) = iter.next() {
        match event {
            Event::Start(Tag::HtmlBlock) => {
                // Consume the whole block and decide whether to keep it.
                let mut content = String::new();
                for inner in iter.by_ref() {
                    match inner {
                        Event::End(TagEnd::HtmlBlock) => break,
                        Event::Html(s) => content.push_str(&s),
                        _ => {}
                    }
                }
                let trimmed = content.trim();
                if !(trimmed.starts_with("<!--") && trimmed.ends_with("-->")) {
                    // Not a comment — emit as escaped text.
                    out.push(Event::Text(CowStr::Boxed(content.into_boxed_str())));
                }
            }
            // Inline or bare Html outside an HtmlBlock — drop if pure comment,
            // otherwise escape to prevent injection.
            Event::InlineHtml(raw) | Event::Html(raw) => {
                let trimmed = raw.trim();
                if !(trimmed.starts_with("<!--") && trimmed.ends_with("-->")) {
                    out.push(Event::Text(raw));
                }
            }
            other => out.push(other),
        }
    }

    out
}

/// Strip HTML comments from trusted content, preserving all other HTML.
///
/// Like `strip_html_comments` but does **not** escape non-comment HTML,
/// because the content is trusted first-party markdown (learning guide
/// chapters, prose docs) that may use structural HTML like `<details>`.
fn strip_html_comments_trusted(
    events: Vec<pulldown_cmark::Event<'_>>,
) -> Vec<pulldown_cmark::Event<'_>> {
    use pulldown_cmark::{CowStr, Event, Tag, TagEnd};

    let mut out = Vec::with_capacity(events.len());
    let mut iter = events.into_iter();

    while let Some(event) = iter.next() {
        match event {
            Event::Start(Tag::HtmlBlock) => {
                let mut content = String::new();
                for inner in iter.by_ref() {
                    match inner {
                        Event::End(TagEnd::HtmlBlock) => break,
                        Event::Html(s) => content.push_str(&s),
                        _ => {}
                    }
                }
                let trimmed = content.trim();
                if !(trimmed.starts_with("<!--") && trimmed.ends_with("-->")) {
                    // Trusted content — re-emit as raw HTML so tags render.
                    out.push(Event::Html(CowStr::Boxed(content.into_boxed_str())));
                }
            }
            Event::InlineHtml(raw) | Event::Html(raw) => {
                let trimmed = raw.trim();
                if !(trimmed.starts_with("<!--") && trimmed.ends_with("-->")) {
                    // Preserve inline HTML in trusted content.
                    out.push(Event::Html(raw));
                }
            }
            other => out.push(other),
        }
    }

    out
}

/// Write the index (landing) page.
///
/// If `readme` is provided (from source dir's README.md), it is rendered
/// above the class listing as the project overview (per ADR 0008).
pub(super) fn write_index_page(
    output_dir: &Utf8Path,
    classes: &[ClassInfo],
    readme: Option<&str>,
    sidebar_html: &str,
    asset_prefix: &str,
) -> Result<()> {
    let mut html = String::new();
    html.push_str(&page_header(
        "Beamtalk API Reference",
        "style.css",
        asset_prefix,
    ));
    html.push_str("<div class=\"page-wrapper\">\n");
    html.push_str(
        "<button class=\"sidebar-toggle\" \
         onclick=\"var s=document.querySelector('.sidebar'),o=document.getElementById('sidebar-overlay');\
s.classList.toggle('open');o.classList.toggle('active');\" \
         aria-label=\"Toggle navigation\">☰</button>\n\
<div id=\"sidebar-overlay\" class=\"sidebar-overlay\" \
  onclick=\"document.querySelector('.sidebar').classList.remove('open');\
this.classList.remove('active');\"></div>\n",
    );
    html.push_str(sidebar_html);
    html.push_str("<main class=\"main-content\">\n");
    html.push_str("<div id=\"search-results\" class=\"search-results\"></div>\n");

    html.push_str("<h1>Beamtalk API Reference</h1>\n");

    if let Some(readme_content) = readme {
        html.push_str("<section class=\"readme\">\n");
        html.push_str(&render_doc(readme_content));
        html.push_str("</section>\n");
    } else {
        html.push_str("<p>Standard library classes and API documentation.</p>\n");
    }

    // Class hierarchy tree
    write_hierarchy_tree(&mut html, classes);

    html.push_str("<h2>All Classes</h2>\n");
    html.push_str("<ul class=\"class-list\">\n");

    for class in classes {
        let summary = class
            .doc_comment
            .as_ref()
            .and_then(|d| d.lines().next())
            .map(html_escape)
            .unwrap_or_default();

        let _ = writeln!(
            html,
            "<li><a href=\"{name}.html\">{name}</a>{badge}\
             <span class=\"class-summary\">{summary}</span></li>",
            name = html_escape(&class.name),
            badge = if class.is_internal {
                " <span class=\"badge badge-internal\">Internal</span>"
            } else {
                ""
            },
        );
    }

    html.push_str("</ul>\n");
    html.push_str("</main>\n");
    html.push_str(&page_footer());

    let index_path = output_dir.join("index.html");
    fs::write(&index_path, html)
        .into_diagnostic()
        .wrap_err("Failed to write index.html")?;
    debug!("Generated {}", index_path);
    Ok(())
}

/// Write a per-class documentation page.
pub(super) fn write_class_page(
    output_dir: &Utf8Path,
    class: &ClassInfo,
    inherited: &[(&str, &[MethodInfo])],
    all_classes: &HashMap<String, &ClassInfo>,
    sidebar_html: &str,
    asset_prefix: &str,
) -> Result<()> {
    let title = format!("{} — Beamtalk", class.name);
    let mut html = String::new();
    html.push_str(&page_header(&title, "style.css", asset_prefix));
    html.push_str("<div class=\"page-wrapper\">\n");
    html.push_str(
        "<button class=\"sidebar-toggle\" \
         onclick=\"var s=document.querySelector('.sidebar'),o=document.getElementById('sidebar-overlay');\
s.classList.toggle('open');o.classList.toggle('active');\" \
         aria-label=\"Toggle navigation\">☰</button>\n\
<div id=\"sidebar-overlay\" class=\"sidebar-overlay\" \
  onclick=\"document.querySelector('.sidebar').classList.remove('open');\
this.classList.remove('active');\"></div>\n",
    );
    html.push_str(&sidebar_html.replace(
        &format!("\">{}</a>", html_escape(&class.name)),
        &format!("\" class=\"active\">{}</a>", html_escape(&class.name)),
    ));
    html.push_str("<main class=\"main-content\">\n");

    write_class_header(&mut html, class, all_classes);
    write_class_toc(&mut html, class);
    write_class_methods(&mut html, class, all_classes);
    write_inherited_methods(&mut html, inherited, all_classes);

    html.push_str("</main>\n");
    html.push_str(&page_footer());

    let class_path = output_dir.join(format!("{}.html", class.name));
    fs::write(&class_path, html)
        .into_diagnostic()
        .wrap_err_with(|| format!("Failed to write {}.html", class.name))?;
    debug!("Generated {}", class_path);
    Ok(())
}

/// Write class page header: breadcrumb, title, superclass, and class doc.
fn write_class_header(
    html: &mut String,
    class: &ClassInfo,
    all_classes: &HashMap<String, &ClassInfo>,
) {
    html.push_str("<div class=\"breadcrumb\">");
    html.push_str("<a href=\"index.html\">API Reference</a> &rsaquo; ");
    html.push_str(&html_escape(&class.name));
    html.push_str("</div>\n");

    let _ = writeln!(html, "<h1>{}</h1>", html_escape(&class.name));

    if let Some(ref superclass) = class.superclass {
        html.push_str("<div class=\"superclass\">Inherits from ");
        html.push_str(&class_link(superclass, all_classes));
        html.push_str("</div>\n");
    }

    if class.is_sealed {
        html.push_str("<span class=\"badge badge-sealed\">Sealed</span>\n");
    }
    if class.is_abstract {
        html.push_str("<span class=\"badge badge-abstract\">Abstract</span>\n");
    }
    if class.is_internal {
        html.push_str("<span class=\"badge badge-internal\">Internal</span>\n");
    }

    if let Some(ref doc) = class.doc_comment {
        html.push_str("<div class=\"class-doc\">\n");
        html.push_str(&render_doc_comment(doc, all_classes));
        html.push_str("</div>\n");
    }
}

/// Write method table of contents.
fn write_class_toc(html: &mut String, class: &ClassInfo) {
    if class.methods.is_empty() && class.class_methods.is_empty() {
        return;
    }
    html.push_str("<div class=\"toc\">\n");
    html.push_str("<h2>Methods</h2>\n<ul>\n");
    for method in &class.class_methods {
        let anchor = method_anchor(&method.signature);
        let _ = writeln!(
            html,
            "<li><a href=\"#{anchor}\">class » {sig}</a></li>",
            sig = html_escape(&method.signature),
        );
    }
    for method in &class.methods {
        let anchor = instance_anchor(class, method);
        let _ = writeln!(
            html,
            "<li><a href=\"#{anchor}\">{sig}</a></li>",
            sig = html_escape(&method.signature),
        );
    }
    html.push_str("</ul>\n</div>\n");
}

/// Write class and instance method sections with source links.
fn write_class_methods(
    html: &mut String,
    class: &ClassInfo,
    all_classes: &HashMap<String, &ClassInfo>,
) {
    let source = class.source_file.as_deref();
    let root = class.source_root.as_deref();

    if !class.class_methods.is_empty() {
        html.push_str("<h2>Class Methods</h2>\n");
        for method in &class.class_methods {
            let anchor = method_anchor(&method.signature);
            write_method_html_with_source(html, method, &anchor, source, root, all_classes);
        }
    }

    if !class.methods.is_empty() {
        html.push_str("<h2>Instance Methods</h2>\n");
        for method in &class.methods {
            let anchor = instance_anchor(class, method);
            write_method_html_with_source(html, method, &anchor, source, root, all_classes);
        }
    }
}

/// Write inherited methods section.
fn write_inherited_methods(
    html: &mut String,
    inherited: &[(&str, &[MethodInfo])],
    all_classes: &HashMap<String, &ClassInfo>,
) {
    if inherited.is_empty() {
        return;
    }
    html.push_str("<div class=\"inherited-section\">\n");
    html.push_str("<h2>Inherited Methods</h2>\n");
    for (parent_name, methods) in inherited {
        let _ = writeln!(
            html,
            "<h3>From {}</h3>",
            class_link(parent_name, all_classes)
        );
        for method in *methods {
            write_method_html(html, method, all_classes);
        }
    }
    html.push_str("</div>\n");
}

/// Render a single method's HTML, with optional source link.
fn write_method_html(
    html: &mut String,
    method: &MethodInfo,
    all_classes: &HashMap<String, &ClassInfo>,
) {
    let anchor = method_anchor(&method.signature);
    write_method_html_with_source(html, method, &anchor, None, None, all_classes);
}

/// Render a method with a source file link.
fn write_method_html_with_source(
    html: &mut String,
    method: &MethodInfo,
    anchor: &str,
    source_file: Option<&str>,
    source_root: Option<&str>,
    all_classes: &HashMap<String, &ClassInfo>,
) {
    let _ = writeln!(html, "<div class=\"method\" id=\"{anchor}\">");
    html.push_str("<div class=\"method-header\">\n");
    let _ = writeln!(
        html,
        "<span class=\"method-signature\">{}</span>",
        html_escape(&method.signature)
    );

    if method.is_sealed {
        html.push_str("<span class=\"badge badge-sealed\">Sealed</span>\n");
    }
    if method.is_internal {
        html.push_str("<span class=\"badge badge-internal\">Internal</span>\n");
    }

    if let (Some(file), Some(line)) = (source_file, method.line_number) {
        let root = source_root.unwrap_or("stdlib/src").trim_end_matches('/');
        let _ = writeln!(
            html,
            "<a class=\"source-link\" \
             href=\"https://github.com/jamesc/beamtalk/blob/main/{root}/{file}#L{line}\" \
             title=\"View source\">source</a>",
        );
    }

    html.push_str("</div>\n");

    if let Some(ref doc) = method.doc_comment {
        html.push_str("<div class=\"method-doc\">\n");
        html.push_str(&render_doc_comment(doc, all_classes));
        html.push_str("</div>\n");
    }

    html.push_str("</div>\n");
}

/// The place on its class's page of an instance method, which can have the name of
/// one on the class side.
pub(super) fn instance_anchor(class: &ClassInfo, method: &MethodInfo) -> String {
    let anchor = method_anchor(&method.signature);
    let is_same = |other: &MethodInfo| other.signature == method.signature;
    if class.class_methods.iter().any(is_same) {
        format!("instance-{anchor}")
    } else {
        anchor
    }
}

/// Generate an HTML anchor ID from a method signature.
pub(super) fn method_anchor(signature: &str) -> String {
    let mut result = String::new();
    for c in signature.chars() {
        match c {
            _ if c.is_ascii_alphanumeric() || c == '_' => result.push(c),
            '+' => result.push_str("plus"),
            '-' => result.push_str("minus"),
            '*' => result.push_str("star"),
            '/' => result.push_str("slash"),
            '%' => result.push_str("percent"),
            '=' => result.push_str("eq"),
            '<' => result.push_str("lt"),
            '>' => result.push_str("gt"),
            '~' => result.push_str("tilde"),
            _ => result.push('-'),
        }
    }
    result
}
