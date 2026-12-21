// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! `project_alias_declarations` request handler.

use beamtalk_etf::{atom, binary_from_str as binary, map_get, term_to_string};
use eetf::{List, Map, Term};

use crate::respond::error_response;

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
    let declarations =
        beamtalk_core::semantic_analysis::alias_declarations_in_files(&files, Some(&root));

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
