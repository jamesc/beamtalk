// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-7144: the project index records the package of every file's classes, so
//! a `pkg@Class` of another package is reported as `beamtalk build` reports it.

use super::common::*;
use beamtalk_core::source_analysis::Severity;

const USER: &str = "app/src/user.bt";
const CTR: &str = "app/src/ctr.bt";
const DEP_CTR: &str = "app/_build/deps/json/src/ctr.bt";

fn ctr(name: &str) -> String {
    format!("Object subclass: {name}\n  class make => 1\n")
}

fn user(reference: &str) -> String {
    format!("Object subclass: User\n  class run => {reference} make\n")
}

fn roots(service: &mut SimpleLanguageService) {
    let root = Utf8PathBuf::from("app");
    service.set_root_packages(vec![(root.clone(), "app".into())]);
    let known = ["app", "json", "stdlib"].map(String::from).into();
    service.set_root_qualifier_packages(vec![(root, known)]);
}

fn not_found(service: &SimpleLanguageService) -> Vec<String> {
    service
        .diagnostics(&Utf8PathBuf::from(USER))
        .into_iter()
        .map(|d| d.message.to_string())
        .filter(|m| m.starts_with("No class is called ") && m.contains('@'))
        .collect()
}

fn update(service: &mut SimpleLanguageService, file: &str, text: String) {
    service.update_file(Utf8PathBuf::from(file), text);
}

#[test]
fn a_class_of_the_project_itself_is_not_another_packages() {
    let mut service = SimpleLanguageService::new();
    roots(&mut service);
    update(&mut service, CTR, ctr("Ctr"));
    update(&mut service, USER, user("json@Ctr"));
    assert_eq!(not_found(&service), ["No class is called `json@Ctr`."]);

    update(&mut service, USER, user("app@Ctr"));
    assert_eq!(not_found(&service), Vec::<String>::new());
}

#[test]
fn a_dependencys_class_is_not_the_projects() {
    let mut service = SimpleLanguageService::new();
    roots(&mut service);
    update(&mut service, DEP_CTR, ctr("Ctr"));
    update(&mut service, USER, user("app@Ctr"));
    assert_eq!(not_found(&service), ["No class is called `app@Ctr`."]);

    update(&mut service, USER, user("json@Ctr"));
    assert_eq!(not_found(&service), Vec::<String>::new());
}

#[test]
fn the_report_follows_the_other_file() {
    let mut service = SimpleLanguageService::new();
    roots(&mut service);
    update(&mut service, CTR, ctr("Other"));
    update(&mut service, USER, user("app@Ctr"));
    assert_eq!(not_found(&service), ["No class is called `app@Ctr`."]);

    update(&mut service, CTR, ctr("Ctr"));
    assert_eq!(not_found(&service), Vec::<String>::new());

    update(&mut service, CTR, ctr("Other"));
    assert_eq!(not_found(&service), ["No class is called `app@Ctr`."]);
}

// BT-7434: whether an unknown class of a known package is an error depends on
// how much of the project the editor has read.
#[test]
fn an_unknown_class_is_an_error_once_the_whole_project_is_read() {
    let mut service = SimpleLanguageService::new();
    roots(&mut service);
    update(&mut service, CTR, ctr("Other"));
    update(&mut service, USER, user("json@Ctr"));
    let severities = |service: &SimpleLanguageService| -> Vec<Severity> {
        service
            .diagnostics(&Utf8PathBuf::from(USER))
            .into_iter()
            .filter(|d| d.message == "No class is called `json@Ctr`.")
            .map(|d| d.severity)
            .collect()
    };
    assert_eq!(severities(&service), [Severity::Warning]);

    let root = Utf8PathBuf::from("app");
    service.set_project_complete(true);
    service.set_package_roots(vec![(root.clone(), false)]);
    assert_eq!(severities(&service), []);

    service.set_package_roots(vec![(root, true)]);
    assert_eq!(severities(&service), [Severity::Error]);
}

#[test]
fn a_file_indexed_before_the_roots_are_known_gets_its_package_from_them() {
    let mut service = SimpleLanguageService::new();
    update(&mut service, CTR, ctr("Ctr"));
    update(&mut service, USER, user("json@Ctr"));
    roots(&mut service);
    assert_eq!(not_found(&service), ["No class is called `json@Ctr`."]);
}

#[test]
fn a_nested_root_registered_later_takes_its_files_over() {
    let mut service = SimpleLanguageService::new();
    let outer = (Utf8PathBuf::from("app"), "outer".into());
    service.set_root_packages(vec![outer.clone()]);
    update(&mut service, CTR, ctr("Ctr"));
    update(&mut service, USER, user("json@Ctr"));

    service.set_root_packages(vec![outer, (Utf8PathBuf::from("app/src"), "app".into())]);
    let known = ["app", "json", "stdlib"].map(String::from).into();
    service.set_root_qualifier_packages(vec![(Utf8PathBuf::from("app"), known)]);

    assert_eq!(not_found(&service), ["No class is called `json@Ctr`."]);
    update(&mut service, USER, user("app@Ctr"));
    assert_eq!(not_found(&service), Vec::<String>::new());
}

#[test]
fn a_file_marked_as_stdlib_after_indexing_gets_its_package() {
    let mut service = SimpleLanguageService::new();
    roots(&mut service);
    update(&mut service, CTR, ctr("Ctr"));
    update(&mut service, USER, user("app@Ctr"));
    service.mark_stdlib_file(Utf8PathBuf::from(CTR));
    assert_eq!(not_found(&service), ["No class is called `app@Ctr`."]);
}

// BT-7398: `pkg@Class` as a type.

fn messages(service: &SimpleLanguageService) -> Vec<String> {
    service
        .diagnostics(&Utf8PathBuf::from(USER))
        .into_iter()
        .filter(|d| d.severity == beamtalk_core::source_analysis::Severity::Error)
        .map(|d| d.message.to_string())
        .collect()
}

fn typed_user(ty: &str) -> String {
    format!("Object subclass: User\n  run: x :: {ty} -> Integer => x size\n")
}

/// The 0-based position of `needle` in the second line of [`typed_user`].
fn on(text: &str, needle: &str) -> Position {
    let line = text.lines().nth(1).unwrap();
    Position::new(1, u32::try_from(line.find(needle).unwrap()).unwrap())
}

fn typed_service() -> SimpleLanguageService {
    let mut service = SimpleLanguageService::new();
    roots(&mut service);
    update(&mut service, CTR, ctr("Mine"));
    update(
        &mut service,
        DEP_CTR,
        "Object subclass: Ctr\n  size -> Integer => 1\n".into(),
    );
    service
}

#[test]
fn a_qualified_type_is_checked_as_the_build_checks_it() {
    let mut service = typed_service();
    for (ty, expected) in [
        ("json@Ctr", &[][..]),
        ("app@Ctr", &["No class is called `app@Ctr`."]),
        ("json@Mine", &["No class is called `json@Mine`."]),
        ("xml@Ctr", &["Unknown package 'xml' in type 'xml@Ctr'"]),
    ] {
        update(&mut service, USER, typed_user(ty));
        assert_eq!(messages(&service), expected, "{ty}");
    }
}

/// A protocol's package is known wherever it is declared: in the stdlib, in a
/// dependency fetched to `_build/deps` or given by a path, or in the project.
#[test]
fn a_qualified_protocol_is_checked_as_the_build_checks_it() {
    let protocol = |name: &str| format!("Protocol define: {name}\n  size -> Integer\n");
    let files = [
        ("stdlib/src/sized.bt", "Sized"),
        ("app/_build/deps/json/src/readable.bt", "Readable"),
        ("shared/xml/src/tagged.bt", "Tagged"),
        ("app/src/own.bt", "Own"),
    ];
    let known_roots = |service: &mut SimpleLanguageService| {
        let app = Utf8PathBuf::from("app");
        service.set_root_packages(vec![
            (app.clone(), "app".into()),
            (Utf8PathBuf::from("shared/xml"), "xml".into()),
        ]);
        let known = ["app", "json", "xml", "stdlib"].map(String::from).into();
        service.set_root_qualifier_packages(vec![(app, known)]);
        service.mark_stdlib_file(Utf8PathBuf::from("stdlib/src/sized.bt"));
    };
    let index_files = |service: &mut SimpleLanguageService| {
        for (file, name) in files {
            update(service, file, protocol(name));
        }
    };

    let mut before = SimpleLanguageService::new();
    known_roots(&mut before);
    index_files(&mut before);
    let mut after = SimpleLanguageService::new();
    index_files(&mut after);
    known_roots(&mut after);

    for service in [&mut before, &mut after] {
        for (package, name) in [
            ("stdlib", "Comparable"),
            ("stdlib", "Sized"),
            ("json", "Readable"),
            ("xml", "Tagged"),
            ("app", "Own"),
        ] {
            for named in ["app", "json", "xml", "stdlib"] {
                let ty = format!("{named}@{name}");
                update(
                    service,
                    USER,
                    format!("Object subclass: User\n  run: x :: {ty} -> Integer => 1\n"),
                );
                let expected = if named == package {
                    vec![]
                } else {
                    vec![format!("No class is called `{ty}`.")]
                };
                assert_eq!(messages(service), expected, "{ty}");
            }
        }
    }
}

/// Without a `beamtalk.toml` nothing tells the project's package, so a qualified
/// type isn't refused, as `beamtalk check` of a file outside a package doesn't.
#[test]
fn a_qualified_type_is_not_refused_where_the_package_is_unknown() {
    let mut service = SimpleLanguageService::new();
    update(&mut service, CTR, ctr("Ctr"));
    update(
        &mut service,
        "app/src/own.bt",
        "Protocol define: Own\n  size -> Integer\n\ntype Size = Integer | Nil\n".into(),
    );
    for ty in ["app@Ctr", "app@Own", "app@Size"] {
        update(
            &mut service,
            USER,
            format!("Object subclass: User\n  run: x :: {ty} -> Integer => 1\n"),
        );
        assert_eq!(messages(&service), Vec::<String>::new(), "{ty}");
    }
}

#[test]
fn a_qualified_type_can_be_followed_hovered_and_renamed() {
    let mut service = typed_service();
    let text = typed_user("json@Ctr");
    update(&mut service, USER, text.clone());
    let user = Utf8PathBuf::from(USER);
    let at = on(&text, "Ctr");

    let target = service.goto_definition(&user, at).expect("a definition");
    assert_eq!(target.file, Utf8PathBuf::from(DEP_CTR));

    let hover = service.hover(&user, at).expect("a hover");
    assert!(hover.contents.contains("Ctr"), "{hover:?}");

    let references = service.find_references(&user, at);
    let files: Vec<_> = references.iter().map(|l| l.file.as_str()).collect();
    assert!(files.contains(&USER), "{files:?}");
    assert!(files.contains(&DEP_CTR), "{files:?}");
}

#[test]
fn after_a_package_only_its_names_are_completed() {
    let mut service = typed_service();
    let text = "Object subclass: User\n  run: x :: json@ -> Integer => 1\n";
    update(&mut service, USER, text.into());
    let mut at = on(text, "json@");
    at.column += 5;
    let labels: Vec<_> = service
        .completions(&Utf8PathBuf::from(USER), at)
        .into_iter()
        .map(|c| c.label.to_string())
        .collect();
    assert_eq!(labels, ["Ctr"]);
}

/// BT-7390: a test file may name an internal class of its package in a signature,
/// or in a public alias; a file in `src/` may not. As in `beamtalk lint`.
#[test]
fn only_a_test_file_may_leak_an_internal_class() {
    let mut service = SimpleLanguageService::new();
    roots(&mut service);
    update(
        &mut service,
        CTR,
        "internal Object subclass: Ctr\n  one => 1\n".into(),
    );
    let mut leaks = |file: &str| {
        let text =
            "type MaybeCtr = Ctr | Nil\n\nObject subclass: Helper\n  ctr -> Ctr => Ctr new\n";
        update(&mut service, file, text.into());
        service
            .diagnostics(&Utf8PathBuf::from(file))
            .iter()
            .filter(|d| d.message.contains("Internal class 'Ctr' appears"))
            .count()
    };
    assert_eq!(leaks("app/test/helper.bt"), 0);
    assert_eq!(leaks("app/src/helper.bt"), 2);
}
