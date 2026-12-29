// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-4449: a warning's diagnostic hint reaches the REPL as its own field.
//! Every warning in a response's `warnings` list is a `#{message => Bin}`
//! map, with `hint => Bin` only when the diagnostic carried a hint — on the
//! expression path and the file-compile path alike.

use super::*;

/// A cascade that drops a result gets a hint.
const HINTED_EXPR: &str = "0 max: 1; max: 2";
const HINTED: &str = "the result of `max:` is discarded";

/// The warning whose message mentions `needle`, or a panic listing them all.
fn warning_containing(response: &Term, needle: &str) -> crate::diagnostics::Warning {
    let warnings = response_warnings(response);
    warnings
        .iter()
        .find(|w| w.message.contains(needle))
        .cloned()
        .unwrap_or_else(|| panic!("no warning containing {needle:?}: {warnings:?}"))
}

#[test]
fn expression_warning_carries_its_hint() {
    let response = handle_compile_expression(&compile_expression_request(HINTED_EXPR));
    assert_eq!(
        response_status(&response).as_deref(),
        Some("ok"),
        "{response:?}"
    );
    let w = warning_containing(&response, HINTED);
    let hint = w.hint.as_deref().expect("a hint");
    assert!(hint.contains("use a pipeline"), "{hint}");
    assert!(
        !w.message.contains("pipeline"),
        "the hint is not folded into the message: {w:?}"
    );
}

#[test]
fn expression_warning_without_hint_has_no_hint_key() {
    // A selector with no near miss to suggest: the warning has no hint.
    let source = "Object subclass: Bt4449A\n  foo => \"abc\" zzqxwv\n";
    let response = handle_compile_expression(&compile_expression_request(source));
    let w = warning_containing(&response, "has no `zzqxwv`.");
    assert_eq!(w.hint, None);
}

#[test]
fn file_compile_warning_carries_its_hint() {
    let source = "Object subclass: Bt4449B\n  run => 0 max: 1; max: 2\n";
    let response = handle_compile(&compile_request(source));
    assert_eq!(response_status(&response).as_deref(), Some("ok"));
    let w = warning_containing(&response, HINTED);
    let hint = w.hint.as_deref().expect("a hint");
    assert!(hint.contains("use a pipeline"), "{hint}");
    assert!(
        !w.message.contains("pipeline"),
        "the hint is not folded into the message: {w:?}"
    );
}

#[test]
fn file_compile_warning_without_hint_has_no_hint_key() {
    let source = "Object subclass: Bt4449C\n  run => \"abc\" zzqxwv\n";
    let response = handle_compile(&compile_request(source));
    let w = warning_containing(&response, "has no `zzqxwv`.");
    assert_eq!(w.hint, None);
}

/// BT-7377: near names are part of the message, so no surface leaves them out.
#[test]
fn near_names_are_in_the_message() {
    let response = handle_compile_expression(&compile_expression_request("\"abc\" sizee"));
    let w = warning_containing(&response, "sizee");
    assert_eq!(w.message, "String has no `sizee`. Did you mean `size`?");
    assert_eq!(w.hint, None);
}

/// BT-6983: a caller that compiles many files names the place of each warning.
#[test]
fn file_compile_warning_carries_its_line() {
    let source = "Object subclass: Bt6983A\n\n  run => \"abc\" zzqxwv\n";
    let w = warning_containing(
        &handle_compile(&compile_request(source)),
        "has no `zzqxwv`.",
    );
    assert_eq!((w.line, w.file), (Some(3), None));
}

#[test]
fn expression_warning_has_no_line() {
    let response = handle_compile_expression(&compile_expression_request(HINTED_EXPR));
    let w = warning_containing(&response, HINTED);
    assert_eq!((w.line, w.file), (None, None));
}

/// BT-7377: the REPL knows by it that the error the code then raises says the same.
#[test]
fn warning_term_carries_its_subject() {
    use beamtalk_core::source_analysis::DiagnosticSubject;
    let subject = |subject| {
        let terms = crate::respond::build_warning_terms(&[crate::diagnostics::Warning {
            subject,
            ..crate::diagnostics::Warning::message_only("m")
        }]);
        let Term::Map(warning) = &terms[0] else {
            panic!("expected map: {:?}", terms[0]);
        };
        map_get(warning, "subject").cloned()
    };
    assert_eq!(subject(None), None);
    let Some(Term::Map(unknown)) = subject(Some(DiagnosticSubject::UnknownSelector {
        selector: "sizee".into(),
    })) else {
        panic!("a subject map");
    };
    assert_eq!(map_get(&unknown, "kind"), Some(&atom("unknown_selector")));
    assert_eq!(map_get(&unknown, "selector"), Some(&binary("sizee")));
}

#[test]
fn warning_term_omits_hint_key_when_absent() {
    let terms = crate::respond::build_warning_terms(&[
        crate::diagnostics::Warning::message_only("plain"),
        crate::diagnostics::Warning {
            message: "hinted".to_string(),
            hint: Some("try this".to_string()),
            ..Default::default()
        },
    ]);
    let Term::Map(plain) = &terms[0] else {
        panic!("expected map: {:?}", terms[0]);
    };
    assert_eq!(
        map_get(plain, "message")
            .and_then(term_to_string)
            .as_deref(),
        Some("plain")
    );
    assert!(map_get(plain, "hint").is_none());
    let Term::Map(hinted) = &terms[1] else {
        panic!("expected map: {:?}", terms[1]);
    };
    assert_eq!(
        map_get(hinted, "hint").and_then(term_to_string).as_deref(),
        Some("try this")
    );
}
