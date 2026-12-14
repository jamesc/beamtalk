// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! The class corpus: `crates/beamtalk-examples/class_corpus.json`, generated
//! from `stdlib/src` through [`beamtalk_core::doc_extract`] — the same
//! extraction `beamtalk doc` uses for the docs site (BT-6177).
//!
//! The file stays committed because `beamtalk-examples` embeds it with
//! `include_bytes!`; `class_corpus_is_up_to_date` fails when it differs from a
//! fresh run, and `just build-corpus` rewrites it.

use std::fs;
use std::path::{Path, PathBuf};

use beamtalk_core::doc_extract::{DocClass, DocExtractError, DocMethod, extract_doc_class};
use beamtalk_examples::{ClassCorpus, ClassEntry, MethodEntry};

/// Where the standard library's classes live, relative to the repo root.
pub(crate) const STDLIB_SRC_DIR: &str = "stdlib/src";

/// Where the generated class corpus is committed, relative to the repo root.
pub(crate) const CLASS_CORPUS_RELPATH: &str = "crates/beamtalk-examples/class_corpus.json";

/// Build the class corpus from the `.bt` files directly under `root/stdlib/src`.
///
/// Public classes only (`internal` classes and methods are left out, ADR 0071),
/// sorted by class name so the serialized output is byte-stable.
pub(crate) fn generate_class_corpus(root: &Path) -> ClassCorpus {
    let dir = root.join(STDLIB_SRC_DIR);
    let mut files: Vec<PathBuf> = walk_bt(&dir);
    files.sort();

    let mut entries = Vec::new();
    for file in files {
        let source = fs::read_to_string(&file)
            .unwrap_or_else(|e| panic!("cannot read {}: {e}", file.display()));
        match extract_doc_class(&source) {
            Ok(class) if !class.is_internal => entries.push(to_entry(&class)),
            Ok(_) | Err(DocExtractError::NoClass) => {}
            Err(DocExtractError::ParseErrors) => {
                panic!(
                    "{} has parse errors; cannot build the class corpus",
                    file.display()
                )
            }
        }
    }
    entries.sort_by(|a, b| a.name.cmp(&b.name));
    for pair in entries.windows(2) {
        assert!(
            pair[0].name != pair[1].name,
            "duplicate class {}",
            pair[0].name
        );
    }
    ClassCorpus { entries }
}

fn walk_bt(dir: &Path) -> Vec<PathBuf> {
    let mut out = Vec::new();
    let Ok(read) = fs::read_dir(dir) else {
        return out;
    };
    for entry in read.flatten() {
        let path = entry.path();
        if path.is_dir() {
            out.extend(walk_bt(&path));
        } else if path.extension().is_some_and(|e| e == "bt") {
            out.push(path);
        }
    }
    out
}

fn to_entry(class: &DocClass) -> ClassEntry {
    let details: Vec<MethodEntry> = class
        .methods
        .iter()
        .map(|m| method_entry(m, false))
        .chain(class.class_methods.iter().map(|m| method_entry(m, true)))
        .flatten()
        .collect();
    ClassEntry {
        name: class.name.clone(),
        superclass: class.superclass.clone().unwrap_or_else(|| "Object".into()),
        doc: class.doc_comment.clone(),
        methods: details.iter().map(|m| m.selector.clone()).collect(),
        method_details: details,
        is_sealed: class.is_sealed,
        is_abstract: class.is_abstract,
    }
}

fn method_entry(m: &DocMethod, class_side: bool) -> Option<MethodEntry> {
    (!m.is_internal).then(|| MethodEntry {
        selector: m.selector.clone(),
        signature: m.signature.clone(),
        doc: m.doc_comment.clone(),
        class_side,
    })
}

/// The corpus as the committed file stores it.
pub(crate) fn render(corpus: &ClassCorpus) -> String {
    let json = serde_json::to_string_pretty(&corpus.entries).expect("serialization must succeed");
    format!("{json}\n")
}

#[cfg(test)]
mod tests {
    use std::collections::{BTreeMap, BTreeSet};

    use super::*;

    fn root() -> PathBuf {
        crate::find_repo_root()
    }

    /// Class name -> selectors, read from `stdlib/src` through the parser
    /// directly (not `doc_extract`), so the checks below do not just compare
    /// the generator with itself. Includes `internal` classes (flag in `.1`).
    fn stdlib_classes(root: &Path) -> BTreeMap<String, (bool, BTreeSet<String>)> {
        let mut out = BTreeMap::new();
        for file in walk_bt(&root.join(STDLIB_SRC_DIR)) {
            let source = fs::read_to_string(&file).unwrap();
            let (mut module, _) = beamtalk_core::source_analysis::parse(
                beamtalk_core::source_analysis::lex_with_eof(&source),
            );
            let _ = beamtalk_core::compilation::fold_same_file_extensions(&mut module);
            if let Some(class) = module.classes.first() {
                let selectors = class
                    .methods
                    .iter()
                    .chain(&class.class_methods)
                    .map(|m| m.selector.name().to_string())
                    .collect();
                out.insert(class.name.name.to_string(), (class.is_internal, selectors));
            }
        }
        out
    }

    #[test]
    fn class_corpus_is_up_to_date() {
        let root = root();
        let fresh = render(&generate_class_corpus(&root));
        let committed = fs::read_to_string(root.join(CLASS_CORPUS_RELPATH))
            .expect("class_corpus.json must exist");
        assert!(
            committed == fresh,
            "crates/beamtalk-examples/class_corpus.json is stale: run `just build-corpus` \
             and commit the result"
        );
    }

    #[test]
    fn class_corpus_generation_is_deterministic() {
        let root = root();
        assert_eq!(
            render(&generate_class_corpus(&root)),
            render(&generate_class_corpus(&root))
        );
    }

    #[test]
    fn every_public_stdlib_class_has_an_entry() {
        let root = root();
        let corpus = generate_class_corpus(&root);
        let names: BTreeSet<&str> = corpus.entries.iter().map(|e| e.name.as_str()).collect();
        let public: Vec<_> = stdlib_classes(&root)
            .into_iter()
            .filter(|(_, (internal, _))| !internal)
            .map(|(n, _)| n)
            .collect();
        assert!(
            public.len() > 100,
            "stdlib scan found only {} classes",
            public.len()
        );
        let missing: Vec<_> = public
            .iter()
            .filter(|n| !names.contains(n.as_str()))
            .collect();
        assert!(
            missing.is_empty(),
            "stdlib classes without a corpus entry: {missing:?}"
        );
    }

    #[test]
    fn every_entry_names_an_existing_class_and_existing_selectors() {
        let root = root();
        let stdlib = stdlib_classes(&root);
        // Check the committed file, not a fresh run, so a hand edit is caught
        // even before the staleness check.
        let committed = fs::read_to_string(root.join(CLASS_CORPUS_RELPATH)).unwrap();
        let entries: Vec<ClassEntry> = serde_json::from_str(&committed).unwrap();
        for entry in &entries {
            let (_, selectors) = stdlib
                .get(&entry.name)
                .unwrap_or_else(|| panic!("entry {} is not a class in stdlib/src", entry.name));
            for m in &entry.methods {
                assert!(
                    selectors.contains(m),
                    "{} lists selector {m}, which stdlib/src does not define",
                    entry.name
                );
            }
            let detail_selectors: Vec<&String> =
                entry.method_details.iter().map(|m| &m.selector).collect();
            assert_eq!(
                detail_selectors,
                entry.methods.iter().collect::<Vec<_>>(),
                "{}: method_details disagrees with methods",
                entry.name
            );
        }
    }
}
