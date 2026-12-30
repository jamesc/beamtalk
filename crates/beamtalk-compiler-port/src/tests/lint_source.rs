// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! `lint_source` (BT-7491): the findings that an edit of a class adds.

use super::*;

/// `(rule, line, in the method)` of each finding, and the number of those from before.
fn lint(
    source: &str,
    was: Option<&str>,
    selector: Option<&str>,
    path: Option<&str>,
) -> (Vec<(String, i32, bool)>, i32) {
    let mut entries = vec![
        (atom("command"), atom("lint_source")),
        (atom("source"), binary(source)),
        (atom("class_name"), binary("A")),
    ];
    entries.extend(was.map(|was| (atom("was"), binary(was))));
    entries.extend(selector.map(|selector| (atom("selector"), binary(selector))));
    entries.extend(path.map(|path| (atom("source_path"), binary(path))));
    let reply = handle_request(&Term::from(Map::from(
        entries
            .into_iter()
            .collect::<std::collections::HashMap<_, _>>(),
    )));
    let Term::Map(reply) = &reply else {
        panic!("Expected map response");
    };
    let number = |term: Option<&Term>| match term {
        Some(Term::FixInteger(n)) => n.value,
        other => panic!("no number: {other:?}"),
    };
    let Some(Term::List(lints)) = map_get(reply, "lints") else {
        panic!("no lints in {reply:?}");
    };
    let lints = lints
        .elements
        .iter()
        .map(|lint| {
            let Term::Map(lint) = lint else {
                panic!("Expected a map");
            };
            assert!(map_get(lint, "message").and_then(term_to_string).is_some());
            (
                map_get(lint, "rule")
                    .and_then(term_to_string)
                    .unwrap_or_default(),
                number(map_get(lint, "line")),
                map_get(lint, "in_method").and_then(term_to_bool).unwrap(),
            )
        })
        .collect();
    (lints, number(map_get(reply, "before")))
}

const CLEAN: &str = "Value subclass: A\n\n  one => 1\n";
/// The literal without effect is on line 4, the second line of the method.
const NO_EFFECT: &str = "Value subclass: A\n\n  one =>\n    2\n    1\n";

fn finding(line: i32, in_method: bool) -> (String, i32, bool) {
    (String::new(), line, in_method)
}

#[test]
fn a_new_class_has_all_its_findings_with_the_lines_of_the_class() {
    assert_eq!(lint(CLEAN, None, None, None), (vec![], 0));
    assert_eq!(
        lint(NO_EFFECT, None, None, None),
        (vec![finding(4, false)], 0)
    );
}

#[test]
fn a_changed_method_has_its_findings_with_the_lines_of_the_method() {
    let answer = lint(NO_EFFECT, Some(CLEAN), Some("one"), None);
    assert_eq!(answer, (vec![finding(2, true)], 0));
}

#[test]
fn what_stood_in_the_method_before_is_only_counted() {
    let edited = NO_EFFECT.replace("    1\n", "    3\n");
    assert_eq!(
        lint(&edited, Some(NO_EFFECT), Some("one"), None),
        (vec![], 1)
    );
    // Another one beside it is new.
    let edited = NO_EFFECT.replace("    1\n", "    5 // new\n    1\n");
    let answer = lint(&edited, Some(NO_EFFECT), Some("one"), None);
    assert_eq!(answer, (vec![finding(3, true)], 1));
}

#[test]
fn what_stood_in_another_method_before_is_not_mentioned() {
    let before = format!("{NO_EFFECT}\n  two => 2\n");
    let edited = format!("{NO_EFFECT}\n  two => 3\n");
    assert_eq!(lint(&edited, Some(&before), Some("two"), None), (vec![], 0));
    // The same finding in the changed method is the new one, also when it comes first.
    let two = "  two =>\n    2\n    2\n";
    for edited in [
        format!("{NO_EFFECT}\n{two}"),
        NO_EFFECT.replace("  one =>", &format!("{two}\n  one =>")),
    ] {
        let answer = lint(&edited, Some(&before), Some("two"), None);
        assert_eq!(answer, (vec![finding(2, true)], 0), "{edited}");
    }
}

#[test]
fn an_expect_in_the_code_applies() {
    let expected = NO_EFFECT.replace("    2", "    @expect all\n    2");
    assert_eq!(lint(&expected, None, None, None), (vec![], 0));
}

#[test]
fn the_settings_of_the_project_apply() {
    let project = tempfile::tempdir().expect("temp dir");
    let manifest = |tables: &str| {
        std::fs::write(
            project.path().join("beamtalk.toml"),
            format!("[package]\nname = \"w\"\nversion = \"0.1.0\"\n\n{tables}"),
        )
        .expect("write manifest");
    };
    let path = project.path().join("src").join("A.bt");
    let long =
        "Value subclass: A\n\n  // A comment that has more than forty columns.\n  one => 1\n";
    manifest("");
    assert_eq!(lint(long, None, None, path.to_str()).0, vec![]);
    manifest("[format]\nline-length = 40\n");
    assert_eq!(
        lint(long, None, None, path.to_str()).0,
        vec![("LongLine".to_string(), 3, false)]
    );
    manifest("[format]\nline-length = 40\n\n[diagnostics]\nlong-line = \"off\"\n");
    assert_eq!(lint(long, None, None, path.to_str()).0, vec![]);
}

#[test]
fn what_the_compiler_reports_is_left_out() {
    // An unused variable is a warning of every compile.
    let source = "Value subclass: A\n\n  one =>\n    x := 2\n    1\n";
    assert_eq!(lint(source, None, None, None), (vec![], 0));
    // Text that doesn't parse gives no panic.
    lint(
        "Value subclass: A\n  one => ((",
        Some("=> 3"),
        Some("one"),
        None,
    );
    lint("", None, None, None);
}
