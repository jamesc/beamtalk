// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! `dependency_state` request handler.

use beamtalk_etf::{atom, binary_from_str as binary, map_get, term_to_string};
use beamtalk_project::dependency_inputs;
use eetf::{List, Map, Term};

use crate::respond::error_response;

/// Handle a `dependency_state` request (BT-6888): whether the compiled
/// dependencies of the project at `project_root` were built from what is on disk
/// now, asked by the workspace on every `:sync`. Compares file sizes and times;
/// reads no source and starts no process.
///
/// Request fields:
/// - `project_root` (binary): the package root (the directory of `beamtalk.toml`)
///
/// Response: `#{status => ok, current => true | false, dependencies => [#{name =>
/// Name, native_modules => [Module]}], packages => [Package]}`, each dependency after
/// those it depends on; `packages` are the rebar3 packages of the lockfile.
pub(crate) fn handle_dependency_state(request: &Map) -> Term {
    let Some(root) = map_get(request, "project_root").and_then(term_to_string) else {
        return error_response(&["Missing or invalid 'project_root' field".to_string()]);
    };
    let root = camino::Utf8Path::new(&root);
    let inputs = dependency_inputs::scan(root);
    let current = dependency_inputs::is_current(root, &inputs);
    let dependencies: Vec<Term> = inputs
        .dependencies
        .iter()
        .map(|dependency| {
            let modules: Vec<Term> = dependency
                .native_modules
                .iter()
                .map(|module| binary(module))
                .collect();
            Term::from(Map::from([
                (atom("name"), binary(&dependency.name)),
                (atom("native_modules"), Term::from(List::from(modules))),
            ]))
        })
        .collect();
    Term::from(Map::from([
        (atom("status"), atom("ok")),
        (
            atom("current"),
            atom(if current { "true" } else { "false" }),
        ),
        (atom("dependencies"), Term::from(List::from(dependencies))),
        (
            atom("packages"),
            Term::from(List::from(
                inputs
                    .native_packages
                    .iter()
                    .map(|name| binary(name))
                    .collect::<Vec<_>>(),
            )),
        ),
    ]))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn answers_whether_the_build_is_current_and_the_build_order() {
        let dir = tempfile::tempdir().unwrap();
        let write = |path: &str, text: &str| {
            let path = dir.path().join(path);
            std::fs::create_dir_all(path.parent().unwrap()).unwrap();
            std::fs::write(path, text).unwrap();
        };
        write(
            "app/beamtalk.toml",
            "[package]\nname = \"app\"\nversion = \"0.1.0\"\n\n\
             [dependencies]\nlib = { path = \"../lib\" }\n",
        );
        write(
            "lib/beamtalk.toml",
            "[package]\nname = \"lib\"\nversion = \"0.1.0\"\n",
        );
        write("lib/native/lib_native.erl", "-module(lib_native).\n");

        let ask = |project: &str| {
            let root = dir.path().join(project);
            let request = Map::from([(atom("project_root"), binary(&root.to_string_lossy()))]);
            let Term::Map(response) = handle_dependency_state(&request) else {
                panic!("expected a map");
            };
            response
        };
        let response = ask("app");
        assert_eq!(map_get(&response, "current"), Some(&atom("false")));
        assert_eq!(
            map_get(&response, "dependencies"),
            Some(&Term::from(List::from(vec![Term::from(Map::from([
                (atom("name"), binary("lib")),
                (
                    atom("native_modules"),
                    Term::from(List::from(vec![binary("lib_native")]))
                ),
            ]))])))
        );
        // Nothing to build, so nothing can be out of date.
        assert_eq!(map_get(&ask("lib"), "current"), Some(&atom("true")));
    }

    #[test]
    fn a_request_without_a_project_root_is_an_error() {
        let Term::Map(response) = handle_dependency_state(&Map::from([])) else {
            panic!("expected a map");
        };
        assert_eq!(map_get(&response, "status"), Some(&atom("error")));
    }
}
