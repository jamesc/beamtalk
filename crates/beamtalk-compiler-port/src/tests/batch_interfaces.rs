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
                .any(|warning| warning.contains("has no `form:`.")),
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

/// BT-7464: a load takes out what is gone at its end, so the image still has it. Its files are
/// compiled for the time after that.
#[test]
fn compile_does_not_see_what_the_load_takes_out() {
    let texts = |texts: &[&str]| {
        let texts: Vec<Term> = texts.iter().map(|text| binary(text)).collect();
        Term::from(eetf::List::from(texts))
    };
    let compiled = |source: &str, classes: &[&str], files: &[&str]| {
        let mut request = compile_request(source);
        let protocol = Term::from(Map::from([
            (atom("name"), binary("Ranked")),
            (
                atom("text"),
                binary("Protocol define: Ranked\n  < other -> Boolean\n\n  one -> Integer => 1\n"),
            ),
            (atom("path"), binary("ranked.bt")),
        ]));
        for (key, value) in [
            ("project_batch", binary("gone")),
            (
                "class_superclass_index",
                Term::from(Map::from([(binary("Base"), binary("Object"))])),
            ),
            (
                "class_module_index",
                Term::from(Map::from([(binary("Base"), binary("bt@base"))])),
            ),
            (
                "protocol_sources",
                Term::from(eetf::List::from(vec![protocol])),
            ),
            ("batch_gone_classes", texts(classes)),
            ("batch_gone_files", texts(files)),
        ] {
            request.map.insert(atom(key), value);
        }
        handle_compile(&request)
    };
    // A superclass that is not there makes the class an actor, with a warning.
    let below = "Base subclass: Low\n  low => 1\n";
    let warnings = |classes: &[&str]| {
        let answer = compiled(below, classes, &["ranked.bt"]);
        assert_eq!(response_status(&answer).as_deref(), Some("ok"));
        response_warning_messages(&answer).join("\n")
    };
    assert_eq!(warnings(&["Other"]), "");
    assert!(warnings(&["Base"]).contains("Superclass `Base` is not loaded"));
    let user = "Value subclass: User\n  uses: Ranked\n\n  < other => true\n";
    for (file, status) in [("other.bt", "ok"), ("ranked.bt", "error")] {
        let answer = compiled(user, &["Base"], &[file]);
        assert_eq!(response_status(&answer).as_deref(), Some(status), "{file}");
    }
}
