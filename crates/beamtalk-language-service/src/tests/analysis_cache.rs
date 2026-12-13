// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-6041: the per-file type pass is cached per (text version, project index
//! generation), shared by every provider, and never served stale.

use super::common::*;
use std::sync::{Arc, Weak};

fn service_with(files: &[(&str, &str)]) -> SimpleLanguageService {
    let mut service = SimpleLanguageService::new();
    for (name, text) in files {
        service.update_file(Utf8PathBuf::from(*name), (*text).to_string());
    }
    service
}

const USER: &str = "user.bt";
// `x`'s type depends on whether another file defines `Widget`.
const USER_TEXT: &str = "x := Widget new\nx\n";

fn hover_at_x_use(service: &SimpleLanguageService) -> String {
    service
        .hover(&Utf8PathBuf::from(USER), Position::new(1, 0))
        .map(|h| h.contents.to_string())
        .unwrap_or_default()
}

#[test]
fn every_provider_reads_the_one_cached_analysis() {
    let service = service_with(&[(USER, USER_TEXT)]);
    let file = Utf8PathBuf::from(USER);
    let first = service.cached_analysis_for_test(&file);

    let _ = service.hover(&file, Position::new(1, 0));
    let _ = service.completions(&file, Position::new(1, 1));
    let _ = service.signature_help(&file, Position::new(0, 12));
    let _ = service.goto_definition(&file, Position::new(0, 10));

    assert!(
        Arc::ptr_eq(&first, &service.cached_analysis_for_test(&file)),
        "requests on an unchanged file and index reuse one analysis"
    );
}

#[test]
fn editing_the_file_never_serves_the_old_text_analysis() {
    let mut service = service_with(&[
        ("widget.bt", "Object subclass: Widget\n"),
        (USER, USER_TEXT),
    ]);
    let file = Utf8PathBuf::from(USER);
    let before = service.cached_analysis_for_test(&file);
    assert!(hover_at_x_use(&service).contains("Widget"));

    service.update_file(file.clone(), "x := 42\nx\n".to_string());

    assert!(!Arc::ptr_eq(
        &before,
        &service.cached_analysis_for_test(&file)
    ));
    let hover = hover_at_x_use(&service);
    assert!(
        hover.contains("Integer") && !hover.contains("Widget"),
        "{hover}"
    );
}

#[test]
fn updating_another_file_never_serves_the_old_index_analysis() {
    let mut service = service_with(&[(USER, USER_TEXT)]);
    let file = Utf8PathBuf::from(USER);
    let before = service.cached_analysis_for_test(&file);
    assert!(!hover_at_x_use(&service).contains("Widget"));

    service.update_file(
        Utf8PathBuf::from("widget.bt"),
        "Object subclass: Widget\n".to_string(),
    );

    assert!(!Arc::ptr_eq(
        &before,
        &service.cached_analysis_for_test(&file)
    ));
    assert!(hover_at_x_use(&service).contains("Widget"));
}

#[test]
fn removing_another_file_never_serves_the_old_index_analysis() {
    let mut service = service_with(&[
        ("widget.bt", "Object subclass: Widget\n"),
        (USER, USER_TEXT),
    ]);
    let file = Utf8PathBuf::from(USER);
    let before = service.cached_analysis_for_test(&file);
    assert!(hover_at_x_use(&service).contains("Widget"));

    service.remove_file(&Utf8PathBuf::from("widget.bt"));

    assert!(!Arc::ptr_eq(
        &before,
        &service.cached_analysis_for_test(&file)
    ));
    assert!(!hover_at_x_use(&service).contains("Widget"));
}

#[test]
fn updating_another_files_aliases_never_serves_the_old_alias_registry() {
    let mut service = service_with(&[(
        "supervisor.bt",
        "Object subclass: Supervisor\n  restart: policy :: RestartStrategy => policy\n",
    )]);
    let file = Utf8PathBuf::from("supervisor.bt");
    let before = service.cached_analysis_for_test(&file);
    let hover = |s: &SimpleLanguageService| {
        s.hover(&file, Position::new(1, 40))
            .map(|h| h.contents.to_string())
            .unwrap_or_default()
    };
    assert!(!hover(&service).contains("RestartStrategy (#"));

    service.update_file(
        Utf8PathBuf::from("aliases.bt"),
        "type RestartStrategy = #temporary | #transient | #permanent\n".to_string(),
    );

    assert!(!Arc::ptr_eq(
        &before,
        &service.cached_analysis_for_test(&file)
    ));
    assert!(hover(&service).contains("RestartStrategy (#temporary"));
}

#[test]
fn set_native_types_never_serves_an_analysis_from_the_old_registry() {
    let mut service = service_with(&[(USER, USER_TEXT)]);
    let file = Utf8PathBuf::from(USER);
    let before = service.cached_analysis_for_test(&file);

    service.set_native_types(
        beamtalk_core::semantic_analysis::type_checker::NativeTypeRegistry::new(),
    );

    assert!(!Arc::ptr_eq(
        &before,
        &service.cached_analysis_for_test(&file)
    ));
}

#[test]
fn set_root_packages_never_serves_an_analysis_from_the_old_roots() {
    let mut service = service_with(&[(USER, USER_TEXT)]);
    let file = Utf8PathBuf::from(USER);
    let before = service.cached_analysis_for_test(&file);

    service.set_root_packages(vec![(Utf8PathBuf::from("."), "app".into())]);

    assert!(!Arc::ptr_eq(
        &before,
        &service.cached_analysis_for_test(&file)
    ));
}

#[test]
fn marking_a_stdlib_file_never_serves_an_analysis_from_before_the_mark() {
    let mut service = service_with(&[(USER, USER_TEXT)]);
    let file = Utf8PathBuf::from(USER);
    let before = service.cached_analysis_for_test(&file);

    service.mark_stdlib_file(Utf8PathBuf::from("stdlib/src/other.bt"));

    assert!(!Arc::ptr_eq(
        &before,
        &service.cached_analysis_for_test(&file)
    ));
}

#[test]
fn closing_a_file_drops_its_cached_analysis() {
    let mut service = service_with(&[(USER, USER_TEXT)]);
    let file = Utf8PathBuf::from(USER);
    let cached: Weak<_> = Arc::downgrade(&service.cached_analysis_for_test(&file));
    assert!(cached.upgrade().is_some(), "held by the service");

    service.remove_file(&file);

    assert!(cached.upgrade().is_none(), "dropped with the file");
}

#[test]
fn replacing_a_files_text_drops_the_previous_analysis() {
    let mut service = service_with(&[(USER, USER_TEXT)]);
    let file = Utf8PathBuf::from(USER);
    let old: Weak<_> = Arc::downgrade(&service.cached_analysis_for_test(&file));

    service.update_file(file.clone(), "y := 1\n".to_string());

    assert!(old.upgrade().is_none());
}

#[test]
fn a_cloned_service_does_not_share_cached_analyses() {
    let service = service_with(&[(USER, USER_TEXT)]);
    let file = Utf8PathBuf::from(USER);
    let original = service.cached_analysis_for_test(&file);
    let cloned = service.clone();
    assert!(!Arc::ptr_eq(
        &original,
        &cloned.cached_analysis_for_test(&file)
    ));
}

#[test]
fn go_to_definition_does_not_run_the_registry_aware_pass() {
    let service = service_with(&[(USER, "x := 1\nx printString\n")]);
    let file = Utf8PathBuf::from(USER);

    let _ = service.goto_definition(&file, Position::new(1, 3));

    let entry = service.analysis_entry(service.get_file(&file).unwrap());
    assert!(
        entry.bare_type_map.get().is_some(),
        "an expression receiver is typed by the registry-blind pass"
    );
    assert!(
        entry.analysis.get().is_none(),
        "and it does not also pay for the hover/completion pass"
    );
}
