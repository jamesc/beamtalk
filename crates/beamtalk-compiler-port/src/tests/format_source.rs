// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! `format_source` (BT-7486): a class file laid out like `beamtalk fmt`.

use super::*;

fn field(reply: &Term, key: &str) -> String {
    let Term::Map(m) = reply else {
        panic!("Expected map response");
    };
    match map_get(m, key) {
        Some(Term::Atom(a)) => a.name.clone(),
        Some(term) => term_to_string(term).expect("text"),
        None => panic!("no {key} in {reply:?}"),
    }
}

fn format(source: &str, was: Option<&str>, path: Option<&str>) -> Term {
    let mut entries = vec![
        (atom("command"), atom("format_source")),
        (atom("source"), binary(source)),
    ];
    entries.extend(was.map(|was| (atom("was"), binary(was))));
    entries.extend(path.map(|path| (atom("source_path"), binary(path))));
    handle_request(&Term::from(Map::from(
        entries
            .into_iter()
            .collect::<std::collections::HashMap<_, _>>(),
    )))
}

const LAID_OUT: &str = "Value subclass: A\n\n  one => 1\n";

#[test]
fn a_new_text_is_laid_out() {
    let reply = format("Value   subclass: A\n one=>1", None, None);
    assert_eq!(field(&reply, "source"), LAID_OUT);
}

#[test]
fn a_file_that_was_not_formatted_gets_the_text_as_it_is() {
    let edited = "Value subclass: A\n\n\n  one=>2\n";
    let reply = format(edited, Some("Value subclass: A\n\n\n  one=>1\n"), None);
    assert_eq!(field(&reply, "source"), edited);

    let reply = format(edited, Some(LAID_OUT), None);
    assert_eq!(field(&reply, "source"), LAID_OUT.replace('1', "2"));
}

#[test]
fn an_empty_new_text_stays_empty() {
    assert_eq!(field(&format("", None, None), "source"), "");
}

#[test]
fn a_refusal_says_why_and_gives_no_text() {
    let reply = format("Value subclass: A\n  one => ((1\n", None, None);
    assert_eq!(field(&reply, "reason"), "parse_errors");

    let reply = format(
        "Value subclass: A\n  one => \"a{1 // why\n}\"\n",
        Some(LAID_OUT),
        None,
    );
    assert_eq!(field(&reply, "reason"), "refused");
    let message = field(&reply, "message");
    assert!(message.contains("// why on line 2"), "{message}");
    assert!(!message.contains("the file was left"), "{message}");
}

#[test]
fn the_line_length_is_that_of_the_project_of_a_file_that_does_not_exist_yet() {
    let project = tempfile::tempdir().expect("temp dir");
    std::fs::write(
        project.path().join("beamtalk.toml"),
        "[package]\nname = \"w\"\nversion = \"0.1.0\"\n\n[format]\nline-length = 40\n",
    )
    .expect("write manifest");
    let source = "Value subclass: A\n\n  one => #firstSymbol printString ++ #second\n";
    let path = project.path().join("src").join("new").join("A.bt");
    let reply = format(source, None, path.to_str());
    assert_eq!(
        field(&reply, "source"),
        "Value subclass: A\n\n  one =>\n    #firstSymbol printString ++ #second\n"
    );
    assert_eq!(field(&format(source, None, None), "source"), source);
}
