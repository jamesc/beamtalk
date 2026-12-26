// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Native-delegate/FFI-call detection and `code_actions` (annotation
//! suggestions, range filtering, cursor-boundary matching).

use super::common::*;
use crate::queries::definition_provider::{erlang_source_text, native_delegate_line};

// ── native delegate tests ────────────────────────────────────

#[test]
fn check_native_delegate_on_self_delegate_method() {
    let mut service = SimpleLanguageService::new();
    let file_def = Utf8PathBuf::from("native.bt");
    service.update_file(
        file_def.clone(),
        "Actor subclass: Proc native: beamtalk_proc\n  run => self delegate".to_string(),
    );
    let file_call = Utf8PathBuf::from("caller.bt");
    service.update_file(file_call.clone(), "p := Proc spawn\np run".to_string());

    // Go-to-definition on the `run` call navigates to the method definition
    let def = service.goto_definition(&file_call, Position::new(1, 2));
    assert!(def.is_some(), "should find the method definition");
    let loc = def.unwrap();
    assert_eq!(loc.file, file_def);

    let delegate_info = service.check_native_delegate(&loc);
    assert!(delegate_info.is_some(), "should detect native delegate");
    assert_eq!(delegate_info.unwrap().backing_module, "beamtalk_proc");
}

#[test]
fn check_native_delegate_returns_none_for_normal_method() {
    let mut service = SimpleLanguageService::new();
    let file_def = Utf8PathBuf::from("normal.bt");
    service.update_file(
        file_def.clone(),
        "Object subclass: Foo\n  bar => 42".to_string(),
    );
    let file_call = Utf8PathBuf::from("caller.bt");
    service.update_file(file_call.clone(), "f := Foo new\nf bar".to_string());

    let def = service.goto_definition(&file_call, Position::new(1, 2));
    assert!(def.is_some());
    let loc = def.unwrap();
    let delegate_info = service.check_native_delegate(&loc);
    assert!(delegate_info.is_none());
}

/// What go-to-definition on the send in `caller` finds in `module`, the backing
/// module's text: the delegate's target line.
fn delegate_line(definitions: &str, caller: &str, at: Position, module: &str) -> Option<u32> {
    let mut service = SimpleLanguageService::new();
    let file_def = Utf8PathBuf::from("native.bt");
    service.update_file(file_def, definitions.to_string());
    let file_call = Utf8PathBuf::from("caller.bt");
    service.update_file(file_call.clone(), caller.to_string());
    let location = service
        .goto_definition(&file_call, at)
        .expect("the method definition");
    let delegate = service
        .check_native_delegate(&location)
        .expect("a native delegate");
    native_delegate_line(module, &delegate)
}

/// A module that has both a function and a `handle_call` clause of the name.
const BACKING: &str = "-module(foo_server).\n\
    flush(Self) -> gen_server:call(?MODULE, {flush, Self}).\n\
    handle_call({flush, []}, _From, S) -> {reply, ok, S}.\n\
    put(Self, Key, Value) -> ok.\n";

/// BT-7126: a class that is no actor calls the function, so the jump does not
/// go to a clause the method never runs.
#[test]
fn a_delegate_of_a_class_that_is_no_actor_goes_to_the_function() {
    let definitions = "Object subclass: Foo native: foo_server\n  flush => self delegate\n  put: k at: v => self delegate\n";
    for (caller, at, line) in [
        ("f := Foo new\nf flush", Position::new(1, 2), 2),
        ("f := Foo new\nf put: 1 at: 2", Position::new(1, 2), 4),
    ] {
        assert_eq!(delegate_line(definitions, caller, at, BACKING), Some(line));
    }
}

/// An actor's instance method goes to its clause, also through another actor
/// class; its class side calls a function.
#[test]
fn a_delegate_of_an_actor_goes_to_its_clause() {
    let definitions = "Actor subclass: Base\n\nBase subclass: Foo native: foo_server\n  flush => self delegate\n  class flush => self delegate\n";
    let instance = delegate_line(
        definitions,
        "f := Foo spawn\nf flush",
        Position::new(1, 2),
        BACKING,
    );
    assert_eq!(instance, Some(3));
    let class_side = delegate_line(
        definitions,
        "Foo flush",
        Position::new(0, 4),
        "flush() -> ok.\nhandle_call({flush, []}, _From, S) -> {reply, ok, S}.\n",
    );
    assert_eq!(class_side, Some(1));
}

/// A Latin-1 file is read, and the clause found.
#[test]
fn a_latin_1_backing_module_is_read() {
    let bytes = b"%% -*- coding: latin-1 -*-\n%% caf\xe9\nhandle_call({run, []}, _F, S) -> ok.\n";
    let text = erlang_source_text(bytes.to_vec());
    assert!(text.contains("caf\u{e9}"));
    let definitions = "Actor subclass: Proc native: beamtalk_proc\n  run => self delegate";
    let line = delegate_line(
        definitions,
        "p := Proc spawn\np run",
        Position::new(1, 2),
        &text,
    );
    assert_eq!(line, Some(3));
}

// ── FFI goto-definition tests ─────────────────────────────────────────

#[test]
fn check_ffi_call_on_selector() {
    let mut service = SimpleLanguageService::new();
    let file = Utf8PathBuf::from("ffi.bt");
    service.update_file(file.clone(), "Erlang lists reverse: items".to_string());

    // Cursor on `reverse:` — should detect FFI call
    let ffi = service.check_ffi_call(&file, Position::new(0, 20));
    assert!(ffi.is_some(), "should detect FFI call on selector");
    let info = ffi.unwrap();
    assert_eq!(info.module_name, "lists");
    assert_eq!(info.function_name, "reverse");
}

#[test]
fn check_ffi_call_on_module_name() {
    let mut service = SimpleLanguageService::new();
    let file = Utf8PathBuf::from("ffi.bt");
    service.update_file(file.clone(), "Erlang lists reverse: items".to_string());

    // Cursor on `lists` — should detect FFI call with module but no function
    let ffi = service.check_ffi_call(&file, Position::new(0, 8));
    assert!(ffi.is_some(), "should detect FFI call on module name");
    let info = ffi.unwrap();
    assert_eq!(info.module_name, "lists");
    assert!(info.function_name.is_empty());
}

#[test]
fn check_ffi_call_returns_none_for_normal_send() {
    let mut service = SimpleLanguageService::new();
    let file = Utf8PathBuf::from("normal.bt");
    service.update_file(file.clone(), "items reverse".to_string());

    let ffi = service.check_ffi_call(&file, Position::new(0, 7));
    assert!(
        ffi.is_none(),
        "should not detect FFI on normal message send"
    );
}

#[test]
fn check_ffi_call_in_method_body() {
    let mut service = SimpleLanguageService::new();
    let file = Utf8PathBuf::from("method.bt");
    service.update_file(
        file.clone(),
        "Object subclass: Foo\n  bar => Erlang io format: \"hello\"".to_string(),
    );

    // Cursor on `format:` inside method body
    let ffi = service.check_ffi_call(&file, Position::new(1, 20));
    assert!(ffi.is_some(), "should detect FFI in method body");
    let info = ffi.unwrap();
    assert_eq!(info.module_name, "io");
    assert_eq!(info.function_name, "format");
}

#[test]
fn check_ffi_call_enriches_line_from_registry() {
    use beamtalk_core::semantic_analysis::InferredType;
    use beamtalk_core::semantic_analysis::type_checker::{
        FunctionSignature, NativeTypeRegistry, ParamType, TypeProvenance,
    };

    let mut service = SimpleLanguageService::new();
    let file = Utf8PathBuf::from("ffi.bt");
    service.update_file(file.clone(), "Erlang lists reverse: items".to_string());

    // Set up registry with a line number for lists:reverse/1
    let mut registry = NativeTypeRegistry::new();
    registry.register_module(
        "lists",
        vec![FunctionSignature {
            name: "reverse".to_string(),
            arity: 1,
            params: vec![ParamType {
                keyword: Some(ecow::EcoString::from("list")),
                type_: InferredType::known("List"),
            }],
            return_type: InferredType::known("List"),
            provenance: TypeProvenance::Extracted,
            line: Some(42),
            declared: None,
        }],
    );
    service.set_native_types(registry);

    let ffi = service.check_ffi_call(&file, Position::new(0, 20));
    assert!(ffi.is_some());
    let info = ffi.unwrap();
    assert_eq!(info.module_name, "lists");
    assert_eq!(info.function_name, "reverse");
    assert_eq!(info.line, Some(42));
}

#[test]
fn check_ffi_call_line_is_none_without_registry() {
    let mut service = SimpleLanguageService::new();
    let file = Utf8PathBuf::from("ffi.bt");
    service.update_file(file.clone(), "Erlang lists reverse: items".to_string());

    // No registry set — line should be None
    let ffi = service.check_ffi_call(&file, Position::new(0, 20));
    assert!(ffi.is_some());
    assert!(ffi.unwrap().line.is_none());
}

// ── code_actions tests ────────────────────────────────────────

/// Helper: byte length of a source string as `u32` (test-only).
#[expect(
    clippy::cast_possible_truncation,
    reason = "test strings are trivially small"
)]
fn len32(s: &str) -> u32 {
    s.len() as u32
}

#[test]
fn code_actions_returns_annotation_suggestion_for_unary_method() {
    // `count => 42` — inferred Integer; action inserts `-> Integer ` before `=>`
    let mut service = SimpleLanguageService::new();
    let file = Utf8PathBuf::from("test.bt");
    let source = "Object subclass: Counter\n  count => 42";
    service.update_file(file.clone(), source.to_string());

    // Request code actions spanning the whole file
    let actions = service.code_actions(&file, 0, len32(source));
    assert_eq!(actions.len(), 1, "expected exactly one code action");

    let action = &actions[0];
    assert!(
        action.title.contains("Integer"),
        "title should mention inferred type: {title}",
        title = action.title
    );
    assert_eq!(
        action.edits[0].new_text, "-> Integer ",
        "wrong inserted text"
    );

    // Verify insertion point is at the `=>` of the method
    let before_body = &source[..action.edits[0].span.start() as usize];
    assert!(
        before_body.ends_with("count "),
        "insertion should be before `=>`, got prefix: {before_body:?}"
    );
}

#[test]
fn code_actions_returns_annotation_suggestion_for_early_return_method() {
    // `count => ^ 42` — inferred Integer via early return; same insertion logic
    let mut service = SimpleLanguageService::new();
    let file = Utf8PathBuf::from("test.bt");
    let source = "Object subclass: Counter\n  count => ^ 42";
    service.update_file(file.clone(), source.to_string());

    let actions = service.code_actions(&file, 0, len32(source));
    assert_eq!(actions.len(), 1, "expected exactly one code action");

    let action = &actions[0];
    assert!(action.title.contains("Integer"));
    assert_eq!(action.edits[0].new_text, "-> Integer ");
}

#[test]
fn code_actions_skips_already_annotated_methods() {
    // Explicit annotation — no code action expected
    let mut service = SimpleLanguageService::new();
    let file = Utf8PathBuf::from("test.bt");
    let source = "Object subclass: Counter\n  count -> Integer => 42";
    service.update_file(file.clone(), source.to_string());

    let actions = service.code_actions(&file, 0, len32(source));
    assert!(
        actions.is_empty(),
        "annotated method should produce no action"
    );
}

#[test]
fn code_actions_skips_methods_outside_requested_range() {
    let mut service = SimpleLanguageService::new();
    let file = Utf8PathBuf::from("test.bt");
    let source = "Object subclass: Counter\n  count => 42";
    service.update_file(file.clone(), source.to_string());

    // Request code actions for a range that doesn't overlap the method
    let actions = service.code_actions(&file, 0, 5);
    assert!(
        actions.is_empty(),
        "method outside range should produce no action"
    );
}

#[test]
fn code_actions_cursor_at_method_span_start_matches() {
    // Cursor (start == end) placed exactly at the first byte of the method should match.
    let mut service = SimpleLanguageService::new();
    let file = Utf8PathBuf::from("test.bt");
    let source = "Object subclass: Counter\n  count => 42";
    service.update_file(file.clone(), source.to_string());

    // "  count => 42" starts at byte 27 (after "Object subclass: Counter\n")
    let method_start = len32("Object subclass: Counter\n  "); // 27
    let actions = service.code_actions(&file, method_start, method_start);
    assert!(
        !actions.is_empty(),
        "cursor at method span start should match (start == end boundary)"
    );
}

#[test]
fn code_actions_cursor_at_method_span_end_does_not_match() {
    // Cursor placed exactly at span.end() (exclusive) should NOT match.
    let mut service = SimpleLanguageService::new();
    let file = Utf8PathBuf::from("test.bt");
    let source = "Object subclass: Counter\n  count => 42";
    service.update_file(file.clone(), source.to_string());

    let method_end = len32(source); // end of source == end of method span
    let actions = service.code_actions(&file, method_end, method_end);
    assert!(
        actions.is_empty(),
        "cursor at exclusive span end should NOT match"
    );
}

#[test]
fn code_actions_empty_for_unknown_file() {
    let service = SimpleLanguageService::new();
    let file = Utf8PathBuf::from("nonexistent.bt");
    let actions = service.code_actions(&file, 0, 100);
    assert!(
        actions.is_empty(),
        "unknown file should return empty actions"
    );
}

#[test]
fn code_actions_returns_annotation_for_keyword_method() {
    // `greet: name => "hello"` — keyword method with known String return
    let mut service = SimpleLanguageService::new();
    let file = Utf8PathBuf::from("test.bt");
    let source = "Object subclass: Calc\n  greet: name => \"hello\"";
    service.update_file(file.clone(), source.to_string());

    let actions = service.code_actions(&file, 0, len32(source));
    assert_eq!(
        actions.len(),
        1,
        "expected one code action for keyword method"
    );
    assert!(actions[0].title.contains("String"));
    assert_eq!(actions[0].edits[0].new_text, "-> String ");
}

#[test]
fn code_actions_returns_annotation_for_class_method() {
    // `class answer => 42` — class-side method inferred Integer
    let mut service = SimpleLanguageService::new();
    let file = Utf8PathBuf::from("test.bt");
    let source = "Object subclass: Calc\n  class answer => 42";
    service.update_file(file.clone(), source.to_string());

    let actions = service.code_actions(&file, 0, len32(source));
    assert_eq!(
        actions.len(),
        1,
        "expected one code action for class method"
    );
    assert!(actions[0].title.contains("Integer"));
}

#[test]
fn find_body_open_offset_finds_fat_arrow() {
    use beamtalk_core::source_analysis::Span;
    // `count => 42` — the `=>` is at byte 6 within "count => 42"
    let source = "count => 42";
    let span = Span::new(0, len32(source));
    let offset = find_body_open_offset(source, span).expect("should find `=>`");
    assert_eq!(offset, 6, "should point to `=>`");
}

#[test]
fn find_body_open_offset_with_keyword_selector() {
    use beamtalk_core::source_analysis::Span;
    // keyword method: `add: x => x + 1`
    let source = "add: x => x + 1";
    let span = Span::new(0, len32(source));
    let offset = find_body_open_offset(source, span).expect("should find `=>`");
    assert_eq!(offset, 7, "should point to `=>`");
}

#[test]
fn find_body_open_offset_returns_none_without_fat_arrow() {
    use beamtalk_core::source_analysis::Span;
    let source = "no body opener here";
    let span = Span::new(0, len32(source));
    assert!(find_body_open_offset(source, span).is_none());
}

#[test]
fn find_references_selector_cross_file_unary() {
    let mut service = SimpleLanguageService::new();
    let file_a = Utf8PathBuf::from("a.bt");
    let file_b = Utf8PathBuf::from("b.bt");

    service.update_file(
        file_a.clone(),
        "Object subclass: Foo\n  bar => 1".to_string(),
    );
    // Cursor on unary selector "bar"
    service.update_file(file_b.clone(), "x bar".to_string());

    let refs = service.find_references(&file_b, Position::new(0, 2));
    assert!(refs.len() >= 2);
    assert!(refs.iter().any(|r| r.file == file_a));
    assert!(refs.iter().any(|r| r.file == file_b));
}

// ── ADR 0133 "return the value instead" (BT-3914) ────────────

/// The escaping-block diagnostic's quick-fix: the block answers the new value
/// and the statement sending it assigns it, which clears the diagnostic.
#[test]
fn code_actions_return_value_instead_on_escaping_block() {
    use beamtalk_core::source_analysis::DiagnosticCategory;

    let mut service = SimpleLanguageService::new();
    let file = Utf8PathBuf::from("src/Twice.bt");
    let source = "Object subclass: Twice\n  class twice: b => b value. b value\n\n  \
                  class run =>\n    t := 0\n    Twice twice: [t := t + 1]\n    t\n";
    service.update_file(file.clone(), source.to_string());
    let escaping = |diagnostics: &[crate::Diagnostic]| {
        diagnostics
            .iter()
            .filter(|d| d.category == Some(DiagnosticCategory::Tier2BlockNoReturnChannel))
            .count()
    };
    assert_eq!(escaping(&service.diagnostics(&file)), 1);

    let at = len32(&source[..source.find("t + 1]").unwrap()]);
    let actions = service.code_actions(&file, at, at);
    let fix = actions
        .iter()
        .find(|a| a.title.starts_with("Assign the result of"))
        .unwrap_or_else(|| panic!("no return-value action: {actions:?}"));
    assert_eq!(
        fix.title,
        "Assign the result of `twice:` to `t` (check `twice:` answers the block's value)"
    );

    let mut fixed = source.to_string();
    for edit in fix.edits.iter().rev() {
        fixed.replace_range(edit.span.as_range(), &edit.new_text);
    }
    assert!(
        fixed.contains("    t := Twice twice: [t + 1]\n"),
        "unexpected rewrite: {fixed}"
    );
    service.update_file(file.clone(), fixed);
    assert_eq!(escaping(&service.diagnostics(&file)), 0);
}

/// Not offered when the block assigns more than one captured local: the
/// diagnostic keeps its message and no rewrite is suggested.
#[test]
fn code_actions_return_value_not_offered_for_two_locals() {
    let mut service = SimpleLanguageService::new();
    let file = Utf8PathBuf::from("src/Twice.bt");
    let source = "Object subclass: Twice\n  class twice: b => b value. b value\n\n  \
                  class run =>\n    t := 0\n    u := 0\n    \
                  Twice twice: [u := u + 1. t := t + 1]\n    t + u\n";
    service.update_file(file.clone(), source.to_string());
    assert!(service.diagnostics(&file).iter().any(|d| d.category
        == Some(beamtalk_core::source_analysis::DiagnosticCategory::Tier2BlockNoReturnChannel)));
    let at = len32(&source[..source.find("t := t + 1]").unwrap()]);
    let actions = service.code_actions(&file, at, at);
    assert!(
        !actions
            .iter()
            .any(|a| a.title.starts_with("Assign the result of")),
        "{actions:?}"
    );
}

/// The bot-review examples (`do:`, `ifTrue:`) never reach the action: they
/// are threading constructs, which carry the block's assignment back
/// themselves, so the escaping-block diagnostic does not fire on them and no
/// "assign the result" rewrite (which would assign the receiver or the
/// branch's value) is offered.
#[test]
fn code_actions_return_value_not_offered_on_threading_constructs() {
    use beamtalk_core::source_analysis::DiagnosticCategory;

    let mut service = SimpleLanguageService::new();
    let file = Utf8PathBuf::from("src/Sums.bt");
    let source = "Object subclass: Sums\n  class run: c =>\n    t := 0\n    \
                  #(1, 2, 3) do: [:x | t := t + x]\n    \
                  c ifTrue: [t := t + 1]\n    t\n";
    service.update_file(file.clone(), source.to_string());
    let diagnostics = service.diagnostics(&file);
    assert!(
        !diagnostics
            .iter()
            .any(|d| d.category == Some(DiagnosticCategory::Tier2BlockNoReturnChannel)),
        "{diagnostics:?}"
    );
    for write in ["t := t + x", "t := t + 1"] {
        let at = len32(&source[..source.find(write).unwrap()]);
        let actions = service.code_actions(&file, at, at);
        assert!(
            !actions
                .iter()
                .any(|a| a.title.starts_with("Assign the result of")),
            "{write}: {actions:?}"
        );
    }
}

#[test]
fn duplicate_class_in_two_files_reports_diagnostic() {
    // BT-5080: same class in two project files => deterministic winner + diagnostic.
    let mut service = SimpleLanguageService::new();
    let (a, b) = (Utf8PathBuf::from("a.bt"), Utf8PathBuf::from("b.bt"));
    service.update_file(a.clone(), "Object subclass: Dup\n  one => 1".to_string());
    service.update_file(b.clone(), "Object subclass: Dup\n  two => 2".to_string());
    for file in [&a, &b] {
        let diags = service.diagnostics(file);
        assert!(
            diags
                .iter()
                .any(|d| d.message.contains("class `Dup` is also defined in")),
            "{file}: expected duplicate-class diagnostic, got {diags:?}"
        );
    }
    let diags = service.diagnostics(&b);
    let d = diags
        .iter()
        .find(|d| d.message.contains("also defined"))
        .unwrap();
    assert!(
        d.hint.as_deref().is_some_and(|h| h.contains("a.bt")),
        "hint names the winner: {d:?}"
    );
}
