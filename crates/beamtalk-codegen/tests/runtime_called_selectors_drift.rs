// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-6408: drift test for `SelectorAudit runtimeCalledSelectors`.
//!
//! `unusedSelectors` excludes the selectors the runtime (or compiler) invokes on
//! user objects without a source-visible send. Those calls live in many modules
//! (Erlang runtime, Rust codegen), so there is no single call to scan. The
//! source of truth is `runtime/runtime-called-selectors.tsv`: one row per
//! selector, naming a file and the call-site text that must appear in it.
//!
//! This test fails when
//! 1. the Beamtalk list in `stdlib/src/selector_audit.bt` and the manifest name
//!    different selectors, or
//! 2. a manifest row's call-site text is no longer in its file (the runtime
//!    stopped calling the selector, or moved the call).
//!
//! It cannot find a runtime call nobody listed; a new hook call site must add a
//! manifest row, and the first check then forces the `.bt` list to follow.

use std::collections::BTreeSet;
use std::fs;
use std::path::PathBuf;

/// Entries of `runtimeCalledSelectors` with no runtime or compiler call site,
/// found when this check was added (BT-6408). Existing tests assert `hash`
/// (`workspace_native_api.btscript`) and all three
/// (`selector_audit_unused_test.bt`), so they stay until the owner decides to
/// drop them. A listed entry that gains a manifest row, or leaves the `.bt`
/// list, fails the test, so the list only shrinks.
const KNOWN_DRIFT: &[(&str, &str)] = &[
    (
        "inspect",
        "the runtime implements inspect itself and never calls a user override",
    ),
    (
        "hash",
        "the runtime implements hash itself and never calls a user override",
    ),
    (
        "isSupervisor",
        "an ordinary Beamtalk send from supervision_spec.bt, not a runtime call",
    ),
];

fn repo_root() -> PathBuf {
    beamtalk_workspace::cargo_workspace_root!()
}

fn read(rel: &str) -> String {
    let path = repo_root().join(rel);
    fs::read_to_string(&path).unwrap_or_else(|e| panic!("read {}: {e}", path.display()))
}

/// `(selector, file, call-site text)` rows of the manifest.
fn manifest() -> Vec<(String, String, String)> {
    read("runtime/runtime-called-selectors.tsv")
        .lines()
        .filter(|l| !l.starts_with('#') && !l.trim().is_empty())
        .map(|l| {
            let parts: Vec<&str> = l.split('\t').collect();
            assert_eq!(
                parts.len(),
                3,
                "manifest row needs 3 tab-separated fields: {l:?}"
            );
            (parts[0].into(), parts[1].into(), parts[2].into())
        })
        .collect()
}

/// The `#symbol` literals in the body of `class internal runtimeCalledSelectors`.
fn bt_list() -> BTreeSet<String> {
    let src = read("stdlib/src/selector_audit.bt");
    let start = src
        .find("class internal runtimeCalledSelectors")
        .expect("runtimeCalledSelectors definition");
    let body = &src[start..];
    let open = body.find("#(").expect("list literal") + 2;
    let close = open + body[open..].find(')').expect("end of list literal");
    body[open..close]
        .split(',')
        .map(|s| s.trim().trim_start_matches('#').to_string())
        .filter(|s| !s.is_empty())
        .collect()
}

#[test]
fn bt_list_matches_manifest() {
    let from_manifest: BTreeSet<String> = manifest().into_iter().map(|r| r.0).collect();
    let mut from_bt = bt_list();
    for (known, _reason) in KNOWN_DRIFT {
        assert!(
            from_bt.remove(*known) && !from_manifest.contains(*known),
            "KNOWN_DRIFT entry `{known}` is no longer drift: remove it from KNOWN_DRIFT"
        );
    }
    let only_bt: Vec<_> = from_bt.difference(&from_manifest).collect();
    let only_manifest: Vec<_> = from_manifest.difference(&from_bt).collect();
    assert!(
        only_bt.is_empty() && only_manifest.is_empty(),
        "runtimeCalledSelectors drifted from runtime/runtime-called-selectors.tsv.\n\
         only in selector_audit.bt (no runtime call site listed): {only_bt:?}\n\
         only in the manifest (missing from selector_audit.bt): {only_manifest:?}"
    );
}

#[test]
fn manifest_call_sites_exist() {
    let stale: Vec<String> = manifest()
        .into_iter()
        .filter(|(_, file, needle)| !read(file).contains(needle.as_str()))
        .map(|(sel, file, needle)| format!("{sel}: {needle:?} not found in {file}"))
        .collect();
    assert!(
        stale.is_empty(),
        "stale runtime call sites:\n{}",
        stale.join("\n")
    );
}
