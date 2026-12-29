// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-4449: a warning's diagnostic hint reaches the REPL as its own field.
//! Every warning in a response's `warnings` list is a `#{message => Bin}`
//! map, with `hint => Bin` only when the diagnostic carried a hint — on the
//! expression path and the file-compile path alike.

use super::*;

/// A DNU near a real selector gets a "Did you mean" hint.
const HINTED_EXPR: &str = "\"abc\" sizee";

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
    let w = warning_containing(&response, "has no sizee.");
    assert_eq!(w.hint.as_deref(), Some("Did you mean 'size'?"));
    assert!(
        !w.message.contains("Did you mean"),
        "the hint is not folded into the message: {w:?}"
    );
}

#[test]
fn expression_warning_without_hint_has_no_hint_key() {
    // A selector with no near miss to suggest: the warning has no hint.
    let source = "Object subclass: Bt4449A\n  foo => \"abc\" zzqxwv\n";
    let response = handle_compile_expression(&compile_expression_request(source));
    let w = warning_containing(&response, "has no zzqxwv.");
    assert_eq!(w.hint, None);
}

#[test]
fn file_compile_warning_carries_its_hint() {
    let source = "Object subclass: Bt4449B\n  run => \"abc\" sizee\n";
    let response = handle_compile(&compile_request(source));
    assert_eq!(response_status(&response).as_deref(), Some("ok"));
    let w = warning_containing(&response, "has no sizee.");
    assert_eq!(w.hint.as_deref(), Some("Did you mean 'size'?"));
}

#[test]
fn file_compile_warning_without_hint_has_no_hint_key() {
    let source = "Object subclass: Bt4449C\n  run => \"abc\" zzqxwv\n";
    let response = handle_compile(&compile_request(source));
    let w = warning_containing(&response, "has no zzqxwv.");
    assert_eq!(w.hint, None);
}

/// BT-6983: a caller that compiles many files names the place of each warning.
#[test]
fn file_compile_warning_carries_its_line() {
    let source = "Object subclass: Bt6983A\n\n  run => \"abc\" zzqxwv\n";
    let w = warning_containing(&handle_compile(&compile_request(source)), "has no zzqxwv.");
    assert_eq!((w.line, w.file), (Some(3), None));
}

#[test]
fn expression_warning_has_no_line() {
    let response = handle_compile_expression(&compile_expression_request(HINTED_EXPR));
    let w = warning_containing(&response, "has no sizee.");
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
