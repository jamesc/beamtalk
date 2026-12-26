// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-7111: a value that does not conform to a protocol is reported wherever
//! the protocol is named. Three positions reported nothing: an argument of a
//! send to `self` or `super` in a class method (looked up on the instance
//! side), a method's return value and a `P | Nil` parameter (judged without
//! the protocol registry, so `P` was an unknown class that anything fits).

use super::super::native_types::load_native_declarations;
use super::common::*;
use crate::semantic_analysis::class_hierarchy::ClassInfo;
use crate::semantic_analysis::protocol_registry::ProtocolRegistry;
use crate::semantic_analysis::{AnalysisContext, PackageContext, analyse_full};

/// The files of the package the diagnostic parity suite checks end to end.
macro_rules! fixture {
    ($file:literal) => {
        include_str!(concat!(
            env!("CARGO_MANIFEST_DIR"),
            "/../../tests/parity/diagnostics/protocol_nonconformance/",
            $file
        ))
    };
}

const OTHER_FILES: [&str; 6] = [
    fixture!("src/engine.bt"),
    fixture!("src/good.bt"),
    fixture!("src/bad.bt"),
    fixture!("src/proxy.bt"),
    fixture!("src/other.bt"),
    fixture!("src/engine_holder.bt"),
];
const ENGINE_USER: &str = fixture!("src/engine_user.bt");
const ENGINE_STUB: &str = fixture!("stubs/parity_engine_ffi.bt");

/// The types a `declare native:` `stub` gives Erlang functions.
pub(super) fn natives(stub: &str) -> NativeTypeRegistry {
    let mut natives = NativeTypeRegistry::new();
    let skipped = load_native_declarations(&parse_ok(stub).native_declarations, &mut natives);
    assert!(skipped.is_empty(), "{skipped:?}");
    natives
}

/// The type diagnostics of `source` in a package that also holds `others`. As
/// `beamtalk build` hands them in: classes and protocols apart; with
/// `protocol_entries`, each protocol also as a class entry, as the language
/// server hands them in.
pub(super) fn diags_beside(
    others: &[&str],
    source: &str,
    protocol_entries: bool,
) -> Vec<Diagnostic> {
    diags_with_natives(others, NativeTypeRegistry::new(), source, protocol_entries)
}

/// [`diags_beside`], with the types of Erlang functions in view.
pub(super) fn diags_with_natives(
    others: &[&str],
    natives: NativeTypeRegistry,
    source: &str,
    protocol_entries: bool,
) -> Vec<Diagnostic> {
    let mut classes: Vec<ClassInfo> = Vec::new();
    let mut protocols = Vec::new();
    for other in others {
        let module = parse_ok(other);
        classes.extend(ClassHierarchy::extract_class_infos(&module));
        protocols.extend(ProtocolRegistry::extract_protocol_infos(&module));
        if protocol_entries {
            let mut entries = ClassHierarchy::with_builtins();
            entries.register_protocol_classes(&module);
            classes.extend(
                module
                    .protocols
                    .iter()
                    .filter_map(|protocol| entries.get_class(&protocol.name.name).cloned()),
            );
        }
    }
    let package = PackageContext::new()
        .with_classes(classes)
        .with_protocols(protocols);
    analyse_full(
        &parse_ok(source),
        AnalysisContext::default()
            .with_package(&package)
            .with_native_type_registry(Some(std::sync::Arc::new(natives))),
    )
    .result
    .diagnostics
    .into_iter()
    .filter(|d| d.category == Some(DiagnosticCategory::Type))
    .collect()
}

/// The 1-based lines of `source` that `diags` start on.
fn lines_of(source: &str, diags: &[Diagnostic]) -> Vec<usize> {
    let mut lines: Vec<usize> = diags
        .iter()
        .map(|d| source[..d.span.start() as usize].lines().count().max(1))
        .collect();
    lines.sort_unstable();
    lines
}

/// The 1-based lines of `source` marked `// reported`.
fn marked_lines(source: &str) -> Vec<usize> {
    source
        .lines()
        .zip(1..)
        .filter_map(|(line, number)| line.ends_with("// reported").then_some(number))
        .collect()
}

/// Exactly the marked lines of `source` are reported, each once.
#[track_caller]
pub(super) fn assert_marked_lines(source: &str, diags: &[Diagnostic]) {
    assert_eq!(
        lines_of(source, diags),
        marked_lines(source),
        "got: {diags:#?}"
    );
}

/// [`assert_marked_lines`], and each report names the method `Bad` lacks.
#[track_caller]
pub(super) fn assert_marked_lines_reported(source: &str, diags: &[Diagnostic]) {
    assert_marked_lines(source, diags);
    for diag in diags {
        let hint = diag.hint.as_deref().unwrap_or_default();
        assert!(
            hint.contains("Missing required method(s)") && hint.contains("'start:'"),
            "the missing method is not named: {diag:#?}"
        );
    }
}

#[test]
fn a_protocol_of_another_file_is_checked_in_every_position() {
    let diags = diags_with_natives(&OTHER_FILES, natives(ENGINE_STUB), ENGINE_USER, false);
    assert_marked_lines_reported(ENGINE_USER, &diags);
}

#[test]
fn the_language_server_view_of_the_package_gives_the_same_reports() {
    let diags = diags_with_natives(&OTHER_FILES, natives(ENGINE_STUB), ENGINE_USER, true);
    assert_marked_lines_reported(ENGINE_USER, &diags);
}

#[test]
fn a_protocol_of_the_same_file_is_checked_in_every_position() {
    let source = format!("{}\n{ENGINE_USER}", OTHER_FILES.join("\n"));
    let diags = diags_with_natives(&[], natives(ENGINE_STUB), &source, false);
    assert_marked_lines_reported(&source, &diags);
}

const ENGINE: &str = "Protocol define: Engine\n  start: n :: Integer -> Integer\n";
const BAD: &str = "Value subclass: Bad\n  other => 1\n";

/// A selector on both sides of the class: `self` in a class method reaches the
/// class method, whose parameter is no protocol.
#[test]
fn a_class_side_self_send_is_not_judged_by_the_instance_method() {
    let source = "Value subclass: User\n  \
                    take: e :: Engine => e\n  \
                    class take: n :: Integer => n\n  \
                    class go => self take: 3\n";
    let diags = diags_beside(&[ENGINE], source, false);
    assert!(diags.is_empty(), "got: {diags:#?}");
}

#[test]
fn a_class_side_super_send_is_checked() {
    let source = "Value subclass: Base\n  \
                    class take: e :: Engine => e\n\
                  Base subclass: User\n  \
                    class take: e :: Engine => super take: Bad new // reported\n";
    let diags = diags_beside(&[ENGINE, BAD], source, false);
    assert_marked_lines_reported(source, &diags);
}

#[test]
fn a_method_added_with_an_extension_checks_its_own_side() {
    let source = "Value subclass: User\n  \
                    take: n :: Integer => n\n\
                  User class >> take: e :: Engine => e\n\
                  User class >> go => self take: Bad new // reported\n";
    let diags = diags_beside(&[ENGINE, BAD], source, false);
    assert_marked_lines_reported(source, &diags);
}

/// The parameter types of a protocol-typed receiver come from the protocol.
#[test]
fn a_send_to_a_protocol_typed_receiver_is_checked() {
    let garage = "Protocol define: Garage\n  park: e :: Engine -> Object\n";
    let source = "Value subclass: User\n  \
                    go: g :: Garage => g park: Bad new // reported\n";
    let diags = diags_beside(&[ENGINE, BAD, garage], source, false);
    assert_marked_lines_reported(source, &diags);
}

#[test]
fn a_send_in_a_slot_default_is_checked() {
    let taker = "Value subclass: Taker\n  class take: e :: Engine -> Integer => 1\n";
    let source = "Value subclass: User\n  \
                    field: n :: Integer = (Taker take: Bad new) // reported\n";
    let diags = diags_beside(&[ENGINE, BAD, taker], source, false);
    assert_marked_lines_reported(source, &diags);
}

/// A union argument for a `P | Nil` parameter, judged member by member.
#[test]
fn a_union_argument_for_a_nilable_protocol_parameter_is_checked() {
    let good = "Value subclass: Good\n  start: n :: Integer -> Integer => n\n";
    let source = "Value subclass: User\n  \
                    take: e :: Engine | Nil => e\n  \
                    ok: g :: Good | Nil => self take: g\n  \
                    no: b :: Bad | Nil => self take: b // reported\n";
    let diags = diags_beside(&[ENGINE, BAD, good], source, false);
    assert_marked_lines_reported(source, &diags);
}

/// An actor's `spawnWith:` value is judged by conformance, as an assignment to
/// the slot is: a conforming value is accepted.
#[test]
fn a_spawn_with_value_for_a_protocol_typed_slot_is_judged_by_conformance() {
    let good = "Value subclass: Good\n  start: n :: Integer -> Integer => n\n";
    let car = "Actor subclass: Car\n  \
                 state: engine :: Engine\n  \
                 state: spare :: Engine | Nil = nil\n";
    let source = "Value subclass: User\n  \
                    ok => Car spawnWith: #{#engine => Good new, #spare => Good new}\n  \
                    okNil: g :: Good | Nil =>\n    \
                      Car spawnWith: #{#engine => Good new, #spare => g}\n  \
                    no =>\n    \
                      Car spawnWith: #{#engine => Bad new} // reported\n  \
                    noSpare: b :: Bad | Nil =>\n    \
                      Car spawnWith: #{#engine => Good new, #spare => b} // reported\n";
    for protocol_entries in [false, true] {
        let diags = diags_beside(&[ENGINE, BAD, good, car], source, protocol_entries);
        assert_marked_lines_reported(source, &diags);
    }
}

/// A stub (`declare native:`) can name a protocol, so an argument of a typed
/// Erlang call is judged by conformance too.
#[test]
fn an_argument_of_a_typed_erlang_call_is_judged_by_conformance() {
    let good = "Value subclass: Good\n  start: n :: Integer -> Integer => n\n";
    let stub = parse_ok("declare native: my_native\n  drive: e :: Engine -> Integer\n");
    let source = "Value subclass: User\n  \
                    ok => Erlang my_native drive: Good new\n  \
                    okEngine: e :: Engine => Erlang my_native drive: e\n  \
                    no => Erlang my_native drive: Bad new // reported\n  \
                    noUnion: b :: Good | Bad => Erlang my_native drive: b // reported\n";
    for protocol_entries in [false, true] {
        let mut natives = NativeTypeRegistry::new();
        assert!(load_native_declarations(&stub.native_declarations, &mut natives).is_empty());
        let diags = diags_with_natives(&[ENGINE, BAD, good], natives, source, protocol_entries);
        assert_marked_lines_reported(source, &diags);
    }
}

/// A symbol can be the value of a protocol symbols conform to, and of no other:
/// the comparison is reported as always false only there, and the branch where
/// it holds sees the symbol.
#[test]
fn a_symbol_may_equal_a_value_of_a_protocol_symbols_conform_to() {
    let named = "Protocol define: Named\n  asString -> String\n";
    let source = "Value subclass: User\n  \
                    ok: p :: Named | Nil => p =:= #foo\n  \
                    no: p :: Integer | Nil => p =:= #foo\n  \
                    noEngine: p :: Engine | Nil => p =:= #foo\n  \
                    take: n :: Integer => n\n  \
                    held: p :: Named | Nil =>\n    \
                      (p =:= #foo) ifTrue: [self take: p]\n";
    for protocol_entries in [false, true] {
        let diags = diags_beside(&[ENGINE, named], source, protocol_entries);
        assert_eq!(lines_of(source, &diags), vec![3, 4, 7], "got: {diags:#?}");
    }
}

/// The hint lists what the offending member lacks, not what a member that fits
/// another way (`Nil`) lacks.
#[test]
fn the_hint_names_only_methods_the_offending_class_lacks() {
    let engine = "Protocol define: Engine\n  start -> Integer\n  stop -> Integer\n";
    let half = "Value subclass: Half\n  start -> Integer => 1\n";
    let source = "Value subclass: User\n  \
                    take: e :: Engine | Nil => e\n  \
                    go: h :: Half | Nil => self take: h\n";
    let diags = diags_beside(&[engine, half], source, false);
    assert_eq!(diags.len(), 1, "got: {diags:#?}");
    let hint = diags[0].hint.as_deref().unwrap_or_default();
    assert!(
        hint.ends_with("Missing required method(s) of Engine: 'stop'"),
        "got: {hint}"
    );
}

/// A class whose parent is not in view may inherit the method.
#[test]
fn a_class_with_an_unknown_parent_is_not_reported() {
    let child = "Elsewhere subclass: Child\n  other => 1\n";
    let source = "typed Value subclass: User\n  \
                    class take: e :: Engine | Nil -> Boolean => e isNil\n  \
                    class go: c :: Child -> Boolean => self take: c\n  \
                    class result: c :: Child -> Engine => c\n";
    let diags = diags_beside(&[ENGINE, child], source, false);
    assert!(diags.is_empty(), "got: {diags:#?}");
}
