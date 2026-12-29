// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! `unaffected_files` request handler.

use beamtalk_etf::term_to_string_list_checked as string_list;
use beamtalk_etf::{atom, binary_from_str as binary, map_get, term_to_string, term_to_usize};
use beamtalk_project::build_record::{Changed, unaffected};
use camino::Utf8PathBuf;
use eetf::{List, Map, Term};

use crate::respond::error_response;

/// Handle an `unaffected_files` request (BT-7365): which files of a project a change of its
/// dependencies cannot have reached, by the record of the last build. A project load leaves
/// those alone.
///
/// Request fields:
/// - `build_dir` (binary): where the project's `.beam` files are
/// - `since` (integer): the Unix time from which on `names` tells every change; an older
///   record is not used
/// - `names` (list of binaries): the classes, protocols and `type` aliases that changed since then
/// - `sources` (list of binaries): the text of each file that is new, gone or another one in
///   the dependencies now, before and after. What they declare counts as changed too.
/// - `files` (list of maps): `path` and `module_name` (binaries)
///
/// Response: `#{status => ok, files => [Path], names => [Name]}`, the names with what `sources`
/// declare. An error when a source does not parse.
pub(crate) fn handle_unaffected_files(request: &Map) -> Term {
    match answer(request) {
        Ok(response) => response,
        Err(message) => error_response(&[message]),
    }
}

fn answer(request: &Map) -> Result<Term, String> {
    let field = |key: &str| {
        map_get(request, key).ok_or_else(|| format!("Missing or invalid '{key}' field"))
    };
    let invalid = |key: &str| format!("Missing or invalid '{key}' field");
    let build_dir = term_to_string(field("build_dir")?).ok_or_else(|| invalid("build_dir"))?;
    let since = term_to_usize(field("since")?).ok_or_else(|| invalid("since"))? as u64;
    let mut changed = Changed {
        names: string_list(field("names")?, "names")?.into_iter().collect(),
    };
    for source in string_list(field("sources")?, "sources")? {
        if !changed.add_source(&source) {
            return Err("A changed source does not parse".to_string());
        }
    }
    let Term::List(files) = field("files")? else {
        return Err(invalid("files"));
    };
    let files = files
        .elements
        .iter()
        .map(source_file)
        .collect::<Option<Vec<_>>>()
        .ok_or_else(|| invalid("files"))?;

    let unaffected = unaffected(
        &Utf8PathBuf::from(build_dir),
        env!("BEAMTALK_VERSION"),
        since,
        &changed,
        files,
    );
    let texts = |texts: Vec<Term>| Term::from(List::from(texts));
    Ok(Term::from(Map::from([
        (atom("status"), atom("ok")),
        (
            atom("files"),
            texts(
                unaffected
                    .iter()
                    .map(|path| binary(path.as_str()))
                    .collect(),
            ),
        ),
        (
            atom("names"),
            texts(changed.names.iter().map(|name| binary(name)).collect()),
        ),
    ])))
}

fn source_file(entry: &Term) -> Option<(Utf8PathBuf, String)> {
    let Term::Map(entry) = entry else {
        return None;
    };
    let field = |key| map_get(entry, key).and_then(term_to_string);
    Some((Utf8PathBuf::from(field("path")?), field("module_name")?))
}

#[cfg(test)]
mod tests {
    use super::*;

    fn request(source: &str) -> Map {
        let texts = |texts: &[&str]| {
            Term::from(List::from(
                texts.iter().map(|text| binary(text)).collect::<Vec<_>>(),
            ))
        };
        Map::from([
            (atom("build_dir"), binary("bt7365_no_build")),
            (atom("since"), beamtalk_etf::int_term(1_700_000_000)),
            (atom("names"), texts(&["Before"])),
            (atom("sources"), texts(&[source])),
            (
                atom("files"),
                Term::from(List::from(vec![Term::from(Map::from([
                    (atom("path"), binary("a.bt")),
                    (atom("module_name"), binary("bt@a")),
                ]))])),
            ),
        ])
    }

    /// Which files are unaffected is [`unaffected`]'s, tested there.
    #[test]
    fn answers_the_names_so_far_with_those_of_the_sources() {
        let source = "type Size = Integer\n\nObject subclass: Low\n";
        let Term::Map(response) = handle_unaffected_files(&request(source)) else {
            panic!("expected a map");
        };
        let names = map_get(&response, "names").map(|names| string_list(names, "names"));
        let expected = ["Before", "Low", "Size"].map(String::from).to_vec();
        assert_eq!(names, Some(Ok(expected)));
        // Without a record of a build every file may be affected.
        assert_eq!(
            map_get(&response, "files"),
            Some(&Term::from(List::from(Vec::<Term>::new())))
        );
    }

    #[test]
    fn a_source_that_does_not_parse_or_a_missing_field_is_an_error() {
        for request in [
            request("Object subclass: Low\n  one => (\n"),
            Map::from([(atom("build_dir"), binary("bt7365_no_build"))]),
        ] {
            let Term::Map(response) = handle_unaffected_files(&request) else {
                panic!("expected a map");
            };
            assert_eq!(map_get(&response, "status"), Some(&atom("error")));
        }
    }
}
