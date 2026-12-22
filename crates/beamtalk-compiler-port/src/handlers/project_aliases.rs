// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! `project_alias_declarations` request handler.

use std::collections::HashMap;
use std::path::PathBuf;
use std::sync::{LazyLock, Mutex};

use beamtalk_core::semantic_analysis::AliasDeclaration;
use beamtalk_etf::{atom, binary_from_str as binary, map_get, term_to_string};
use eetf::{List, Map, Term};

use crate::project_context::{Fingerprint, fingerprint};
use crate::respond::error_response;

/// The alias rows of one project and the file fingerprint they were derived
/// from (BT-6625).
struct CachedAliases {
    fingerprint: Vec<Fingerprint>,
    declarations: Vec<AliasDeclaration>,
}

/// Bound on remembered projects, as for the project scope cache: overflow
/// evicts everything and costs a rescan.
const MAX_CACHED_ROOTS: usize = 64;

static ALIAS_CACHE: LazyLock<Mutex<HashMap<PathBuf, CachedAliases>>> =
    LazyLock::new(|| Mutex::new(HashMap::new()));

/// The alias rows for `files` of the project at `root`, re-derived with
/// `scan` only when the file set or any file's `(mtime, length)` differs from
/// the last answer for `root`. A `:help` miss asks on every call, and the scan
/// reads and parses every project file, so an unchanged project must not pay
/// it twice. The cost that remains is one `stat` per file (BT-6625).
fn cached_declarations(
    root: &camino::Utf8Path,
    files: &[camino::Utf8PathBuf],
    scan: impl FnOnce() -> Vec<AliasDeclaration>,
) -> Vec<AliasDeclaration> {
    let stamp = fingerprint(files);
    let key = root.as_std_path().to_path_buf();
    let mut cache = ALIAS_CACHE
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner);
    if let Some(hit) = cache.get(&key).filter(|c| c.fingerprint == stamp) {
        return hit.declarations.clone();
    }
    let declarations = scan();
    if cache.len() >= MAX_CACHED_ROOTS {
        cache.clear();
    }
    cache.insert(
        key,
        CachedAliases {
            fingerprint: stamp,
            declarations: declarations.clone(),
        },
    );
    declarations
}

/// Handle a `project_alias_declarations` request (BT-6589).
///
/// The `type` aliases declared by the source files of the project at
/// `project_root`: what `:help <Alias>` shows for an alias that lives in a
/// loaded file, which the session's own alias table never sees (aliases
/// erase at compile time, so no loaded module records them).
///
/// Request fields:
/// - `project_root` (binary): the package root (the directory of `beamtalk.toml`)
///
/// Response: `#{status => ok, aliases => [Row]}` where each `Row` is
/// `#{name, params, recursive, expansion, doc, source_file, internal}` from
/// [`beamtalk_core::semantic_analysis::alias_declarations`], the same
/// derivation `beamtalk build` writes into the `.app` file. `doc` is absent
/// when the alias has none. The files are the build's own walk
/// ([`collect_project_source_files`](beamtalk_core::file_walker::collect_project_source_files));
/// an unreadable file contributes nothing, a file with parse errors
/// contributes whatever parsed, and a project whose files cannot be listed
/// answers no aliases.
pub(crate) fn handle_project_alias_declarations(request: &Map) -> Term {
    let Some(root) = map_get(request, "project_root").and_then(term_to_string) else {
        return error_response(&["Missing or invalid 'project_root' field".to_string()]);
    };
    let root = camino::Utf8PathBuf::from(root);
    // A walk failure (the directory is gone, say) degrades to no aliases, as
    // the compile path's project alias scan does, rather than an error reply
    // the caller would log at error level on every `:help` miss.
    let files = match beamtalk_core::file_walker::collect_project_source_files(&root) {
        Ok(files) => files,
        Err(error) => {
            tracing::warn!(root = %root, %error, "project alias scan: cannot list source files");
            Vec::new()
        }
    };
    let declarations = cached_declarations(&root, &files, || {
        beamtalk_core::semantic_analysis::alias_declarations_in_files(&files, Some(&root))
    });

    let rows: Vec<Term> = declarations
        .iter()
        .map(|d| {
            let mut row = vec![
                (atom("name"), binary(&d.name)),
                (
                    atom("params"),
                    Term::from(List::from(
                        d.params.iter().map(|p| binary(p)).collect::<Vec<_>>(),
                    )),
                ),
                (
                    atom("recursive"),
                    atom(if d.recursive { "true" } else { "false" }),
                ),
                (atom("expansion"), binary(&d.expansion)),
                (atom("source_file"), binary(&d.source_file)),
                (
                    atom("internal"),
                    atom(if d.internal { "true" } else { "false" }),
                ),
            ];
            if let Some(doc) = &d.doc {
                row.push((atom("doc"), binary(doc)));
            }
            Term::from(Map::from(
                row.into_iter()
                    .collect::<std::collections::HashMap<Term, Term>>(),
            ))
        })
        .collect();

    Term::from(Map::from([
        (atom("status"), atom("ok")),
        (atom("aliases"), Term::from(List::from(rows))),
    ]))
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::cell::Cell;

    fn write(dir: &std::path::Path, name: &str, text: &str) {
        std::fs::write(dir.join(name), text).unwrap();
    }

    fn files_of(root: &camino::Utf8Path) -> Vec<camino::Utf8PathBuf> {
        beamtalk_core::file_walker::collect_project_source_files(root).unwrap()
    }

    /// A second lookup over unchanged files must not rescan; an edit (a size
    /// change, so the stamp differs even within one mtime tick) or a new file
    /// must (BT-6625).
    #[test]
    fn unchanged_project_is_not_rescanned_and_a_change_is() {
        let tmp = tempfile::tempdir().unwrap();
        let dir = tmp.path();
        write(dir, "a.bt", "type A = Integer\n");
        let root = camino::Utf8PathBuf::from_path_buf(dir.to_path_buf()).unwrap();
        let scans = Cell::new(0);
        let lookup = || {
            let files = files_of(&root);
            cached_declarations(&root, &files, || {
                scans.set(scans.get() + 1);
                beamtalk_core::semantic_analysis::alias_declarations_in_files(&files, Some(&root))
            })
        };

        assert_eq!(lookup().len(), 1);
        assert_eq!(lookup().len(), 1);
        assert_eq!(scans.get(), 1, "an unchanged project must not be rescanned");

        write(dir, "a.bt", "type A = Integer\ntype Bb = String\n");
        assert_eq!(lookup().len(), 2, "an edited file must be re-read");
        assert_eq!(scans.get(), 2);

        write(dir, "c.bt", "type Cc = Float\n");
        assert_eq!(lookup().len(), 3, "a new file must be picked up");
        assert_eq!(scans.get(), 3);
    }
}
