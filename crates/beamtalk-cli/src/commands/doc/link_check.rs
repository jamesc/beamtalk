// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Link check over the built documentation site (BT-6179).
//!
//! Builds the real site (`docs/` + `stdlib/src/`) into a temp directory and
//! verifies that every internal `href`/`src` resolves to a file in the site
//! and that every `#fragment` names an `id` on the target page. This runs
//! locally with `cargo test` and in CI with the rest of the Rust tests.
//!
//! **DDD Context:** CLI / Documentation

use super::run_site;
use camino::{Utf8Path, Utf8PathBuf};
use std::collections::{BTreeSet, HashMap, HashSet};
use std::fs;
use tempfile::TempDir;

fn repo_root() -> Utf8PathBuf {
    Utf8PathBuf::from(env!("CARGO_MANIFEST_DIR"))
        .join("../..")
        .canonicalize_utf8()
        .expect("repo root")
}

fn html_files(dir: &Utf8Path, out: &mut Vec<Utf8PathBuf>) {
    for entry in fs::read_dir(dir).unwrap() {
        let path = Utf8PathBuf::from_path_buf(entry.unwrap().path()).unwrap();
        if path.is_dir() {
            html_files(&path, out);
        } else if path.extension() == Some("html") {
            out.push(path);
        }
    }
}

/// Values of every `attr="..."` occurrence in `html`.
fn attr_values<'a>(html: &'a str, attr: &str) -> Vec<&'a str> {
    let needle = format!(" {attr}=\"");
    let mut vals = Vec::new();
    let mut rest = html;
    while let Some(pos) = rest.find(&needle) {
        rest = &rest[pos + needle.len()..];
        if let Some(end) = rest.find('"') {
            vals.push(&rest[..end]);
            rest = &rest[end..];
        }
    }
    vals
}

fn unescape(s: &str) -> String {
    s.replace("&amp;", "&")
        .replace("&lt;", "<")
        .replace("&gt;", ">")
        .replace("&quot;", "\"")
}

/// Lexically resolve `rel` against `base_dir`, returning `None` if it leaves `root`.
fn resolve(root: &Utf8Path, base_dir: &Utf8Path, rel: &str) -> Option<Utf8PathBuf> {
    let start = if let Some(stripped) = rel.strip_prefix('/') {
        return resolve(root, root, stripped);
    } else {
        // Compare in URL form so a `\`-separated `base_dir` (Windows) resolves
        // the same as a `/`-separated one, on every platform.
        let (root_s, base_s) = (url_form(root), url_form(base_dir));
        let rest = base_s.strip_prefix(root_s.trim_end_matches('/'))?;
        if !rest.is_empty() && !rest.starts_with('/') {
            return None;
        }
        rest.to_string()
    };
    let mut parts: Vec<String> = start
        .split('/')
        .filter(|p| !p.is_empty())
        .map(str::to_string)
        .collect();
    for comp in rel.split('/') {
        match comp {
            "" | "." => {}
            ".." => {
                parts.pop()?;
            }
            c => parts.push(c.to_string()),
        }
    }
    Some(root.join(parts.join("/")))
}

/// `path` in the site's URL form: components joined with `/`, whatever the
/// host separator is, so reported messages are the same on every platform.
fn url_form(path: &Utf8Path) -> String {
    path.as_str().replace('\\', "/")
}

/// Every broken internal link or anchor in the site rooted at `root`.
fn broken_links(root: &Utf8Path) -> BTreeSet<String> {
    let mut files = Vec::new();
    html_files(root, &mut files);
    assert!(!files.is_empty(), "site build produced no HTML");

    let mut ids: HashMap<Utf8PathBuf, HashSet<String>> = HashMap::new();
    let mut pages: HashMap<Utf8PathBuf, String> = HashMap::new();
    for f in &files {
        let html = fs::read_to_string(f).unwrap();
        let set = attr_values(&html, "id")
            .into_iter()
            .chain(attr_values(&html, "name"))
            .map(unescape)
            .collect();
        ids.insert(f.clone(), set);
        pages.insert(f.clone(), html);
    }

    let mut broken = BTreeSet::new();
    for (file, html) in &pages {
        let rel_file = url_form(file.strip_prefix(root).unwrap());
        for raw in attr_values(html, "href")
            .into_iter()
            .chain(attr_values(html, "src"))
        {
            let href = unescape(raw);
            if href.contains("://")
                || href.starts_with("mailto:")
                || href.starts_with("javascript:")
                || href.starts_with("data:")
                || href.starts_with("//")
            {
                continue;
            }
            let href = href.split('?').next().unwrap_or("");
            let (path, frag) = href.split_once('#').map_or((href, ""), |(p, f)| (p, f));
            let target = if path.is_empty() {
                file.clone()
            } else {
                let Some(t) = resolve(root, file.parent().unwrap(), path) else {
                    broken.insert(format!("{rel_file}: '{raw}' escapes the site"));
                    continue;
                };
                if t.is_dir() { t.join("index.html") } else { t }
            };
            if !target.exists() {
                broken.insert(format!("{rel_file}: '{raw}' -> missing file"));
                continue;
            }
            if !frag.is_empty() && target.extension() == Some("html") {
                let known = ids.get(&target).is_some_and(|s| s.contains(frag));
                if !known {
                    broken.insert(format!("{rel_file}: '{raw}' -> no anchor #{frag}"));
                }
            }
        }
    }
    broken
}

#[test]
fn built_site_has_no_broken_internal_links_or_anchors() {
    let root = repo_root();
    let temp = TempDir::new().unwrap();
    let out = Utf8PathBuf::from_path_buf(temp.path().join("site")).unwrap();
    run_site(
        root.join("stdlib/src").as_str(),
        root.join("docs").as_str(),
        out.as_str(),
    )
    .expect("site build must succeed (an unresolvable prose link fails it)");

    let broken = broken_links(&out);
    assert!(
        broken.is_empty(),
        "{} broken link(s) in the built site:\n{}",
        broken.len(),
        broken.iter().cloned().collect::<Vec<_>>().join("\n")
    );
}

#[test]
fn link_checker_detects_missing_files_and_anchors() {
    let temp = TempDir::new().unwrap();
    let root = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
    fs::create_dir_all(root.join("docs")).unwrap();
    fs::write(
        root.join("docs/a.html"),
        "<h1 id=\"top\">A</h1><a href=\"b.html#ok\">1</a><a href=\"b.html#nope\">2</a>\
         <a href=\"gone.html\">3</a><a href=\"#top\">4</a><a href=\"#absent\">5</a>\
         <a href=\"https://example.com/x\">6</a><a href=\"../\">7</a>",
    )
    .unwrap();
    fs::write(root.join("docs/b.html"), "<h2 id=\"ok\">B</h2>").unwrap();
    fs::write(root.join("index.html"), "<p>home</p>").unwrap();

    let broken: Vec<String> = broken_links(&root).into_iter().collect();
    assert_eq!(
        broken,
        vec![
            "docs/a.html: '#absent' -> no anchor #absent".to_string(),
            "docs/a.html: 'b.html#nope' -> no anchor #nope".to_string(),
            "docs/a.html: 'gone.html' -> missing file".to_string(),
        ]
    );
}

#[test]
fn url_form_uses_forward_slashes_on_every_platform() {
    // A path built with `join` uses the host separator; a Windows-style
    // string path keeps its backslash on Unix, so both shapes are covered.
    let joined = Utf8PathBuf::from("docs").join("a.html");
    assert_eq!(url_form(&joined), "docs/a.html");
    assert_eq!(url_form(Utf8Path::new("docs\\a.html")), "docs/a.html");
    assert_eq!(url_form(Utf8Path::new("docs/a.html")), "docs/a.html");
}

#[test]
fn resolve_accepts_backslash_separated_base_dir() {
    // Built as strings so this exercises the Windows form on every platform.
    let root = Utf8PathBuf::from("C:\\site");
    let base = Utf8PathBuf::from("C:\\site\\docs\\sub");
    let up = resolve(&root, &base, "../other.html").unwrap();
    assert_eq!(url_form(&up), "C:/site/docs/other.html");
    let sib = resolve(&root, &base, "sibling.html").unwrap();
    assert_eq!(url_form(&sib), "C:/site/docs/sub/sibling.html");
    assert!(resolve(&root, &base, "../../../x.html").is_none());
}
