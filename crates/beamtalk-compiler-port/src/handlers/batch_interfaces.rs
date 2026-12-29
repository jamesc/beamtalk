// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! `batch_interfaces` and `batch_known` request handlers.

use beamtalk_etf::{atom, map_get, term_to_bool, term_to_string};
use eetf::{Map, Term};

use crate::batch::{self, SourceFile};
use crate::project_context::RequestScope;
use crate::respond::error_response;

/// Handle a `batch_interfaces` request (BT-7240): read the files that a project load is about to
/// compile, so that each is compiled against the new version of the others.
///
/// Request fields:
/// - `project_batch` (binary): the token that the `compile` requests of the load carry
/// - `files` (list of maps): `path` (binary), and `source` (binary) and `module_name` (binary)
///   where the load has them. Without `source` the file is read; one that can't be read is left
///   out. `other_module` (`true`) where that is not the module of the path
///   ([`SourceFile::other_module`]).
///
/// Response: `#{status => ok}`.
pub(crate) fn handle_batch_interfaces(request: &Map) -> Term {
    let Some(token) = map_get(request, "project_batch").and_then(term_to_string) else {
        return error_response(&["Missing or invalid 'project_batch' field".to_string()]);
    };
    let Some(Term::List(files)) = map_get(request, "files") else {
        return error_response(&["Missing or invalid 'files' field".to_string()]);
    };
    let files: Vec<SourceFile> = files.elements.iter().filter_map(source_file).collect();
    // They are all of the project that is loaded.
    let package = files
        .first()
        .and_then(|file| RequestScope::package_of_file(&file.path));
    batch::begin(token, package, files);
    Term::from(Map::from([(atom("status"), atom("ok"))]))
}

/// Handle a `batch_known` request (BT-7374): whether the port still has the files of the load.
///
/// Request field: `project_batch` (binary). Response: `#{status => ok, known => Boolean}`.
pub(crate) fn handle_batch_known(request: &Map) -> Term {
    let Some(token) = map_get(request, "project_batch").and_then(term_to_string) else {
        return error_response(&["Missing or invalid 'project_batch' field".to_string()]);
    };
    let known = batch::is_known(&token);
    Term::from(Map::from([
        (atom("status"), atom("ok")),
        (atom("known"), atom(if known { "true" } else { "false" })),
    ]))
}

fn source_file(entry: &Term) -> Option<SourceFile> {
    let Term::Map(entry) = entry else {
        return None;
    };
    let field = |key| map_get(entry, key).and_then(term_to_string);
    let path = field("path")?;
    let source = match field("source") {
        Some(source) => source,
        None => std::fs::read_to_string(&path).ok()?,
    };
    Some(SourceFile {
        path,
        source,
        module_name: field("module_name"),
        other_module: map_get(entry, "other_module").and_then(term_to_bool) == Some(true),
    })
}
