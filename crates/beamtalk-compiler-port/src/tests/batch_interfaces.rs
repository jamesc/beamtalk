// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-7240: `compile` requests of a project load see the new version of all its files.

use super::*;
use crate::handlers::handle_batch_interfaces;

const WALK: &str = "typed Object subclass: Walk\n  class go -> String => (Outcome from: 1) label\n";
const OUTCOME: &str = "typed Value subclass: Outcome\n  field: n :: Integer = 0\n  \
     class from: n :: Integer -> Outcome => self n: n\n  label -> String => \"r\"\n";

fn file(entry: &[(&str, &str)]) -> Term {
    let fields: std::collections::HashMap<Term, Term> = entry
        .iter()
        .map(|(key, value)| (atom(key), binary(value)))
        .collect();
    Term::from(Map { map: fields })
}

fn begin(token: &str, files: Vec<Term>) -> Term {
    handle_batch_interfaces(&Map::from([
        (atom("command"), atom("batch_interfaces")),
        (atom("project_batch"), binary(token)),
        (atom("files"), Term::from(eetf::List::from(files))),
    ]))
}

/// The warnings of `source`, compiled as a file of the load `token`.
fn warnings(token: &str, source: &str) -> Vec<String> {
    let mut request = compile_request(source);
    request.map.insert(atom("project_batch"), binary(token));
    let compiled = handle_compile(&request);
    assert_eq!(response_status(&compiled).as_deref(), Some("ok"));
    response_warning_messages(&compiled)
}

/// One test, since the port has one load at a time.
#[test]
fn compile_sees_the_files_of_its_own_load() {
    let dir = tempfile::tempdir().expect("tempdir");
    let on_disk = dir.path().join("outcome.bt");
    std::fs::write(&on_disk, OUTCOME).expect("fixture");
    let on_disk = on_disk.to_str().expect("utf-8 path");
    let missing = dir.path().join("missing.bt");
    for outcome in [
        file(&[("path", on_disk)]),
        file(&[("path", "gone.bt"), ("source", OUTCOME)]),
    ] {
        let unreadable = file(&[("path", missing.to_str().expect("utf-8 path"))]);
        let walk = file(&[("path", "walk.bt"), ("source", WALK)]);
        assert_eq!(
            response_status(&begin("this", vec![unreadable, walk, outcome])).as_deref(),
            Some("ok")
        );
        assert_eq!(warnings("this", WALK), Vec::<String>::new());
        let mistake = WALK.replace("from: 1", "form: 1");
        let found = warnings("this", &mistake);
        assert!(
            found
                .iter()
                .any(|warning| warning.contains("does not understand 'form:'")),
            "{found:?}"
        );
        // A request of another load, or of one that ended, has only the image, which is empty here.
        assert_eq!(warnings("other", &mistake), Vec::<String>::new());
    }
    // Ahead of the first load, only what is known of the load tells what will be there.
    for (token, path, status) in [
        ("this", "walk.bt", "ok"),
        ("other", "walk.bt", "error"),
        ("this", "else.bt", "error"),
    ] {
        let mut request = compile_request(WALK);
        request.map.insert(atom("project_batch"), binary(token));
        request.map.insert(atom("source_path"), binary(path));
        request.map.insert(atom("batch_ahead"), atom("true"));
        let answer = response_status(&handle_compile(&request));
        assert_eq!(answer.as_deref(), Some(status), "{token} {path}");
    }
}

#[test]
fn a_request_without_its_fields_is_refused() {
    for request in [
        Map::from([(atom("project_batch"), binary("token"))]),
        Map::from([(atom("files"), Term::from(eetf::List::nil()))]),
    ] {
        assert_eq!(
            response_status(&handle_batch_interfaces(&request)).as_deref(),
            Some("error")
        );
    }
}
