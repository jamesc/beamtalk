// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-7144: the project index records the package of every file's classes, so
//! a `pkg@Class` of another package is reported as `beamtalk build` reports it.

use super::common::*;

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
    update(&mut service, USER, user("json@Ctr"));
    assert_eq!(not_found(&service), Vec::<String>::new());

    update(&mut service, CTR, ctr("Ctr"));
    assert_eq!(not_found(&service), ["No class is called `json@Ctr`."]);

    update(&mut service, CTR, ctr("Other"));
    assert_eq!(not_found(&service), Vec::<String>::new());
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
