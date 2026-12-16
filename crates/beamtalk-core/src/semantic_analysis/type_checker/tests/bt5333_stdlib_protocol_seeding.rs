// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-5333: the stdlib protocols (`Comparable`, `Enumerable`, ...) user compiles
//! seed into the protocol registry are enforced at annotation sites, and
//! seeding them changes nothing else (selector narrowing, visibility).
//!
//! (The bound-enforcement half of this file went with bounded type parameters,
//! BT-5347.)

use super::common::*;

#[test]
fn stdlib_protocol_annotation_is_enforced() {
    let source = r"
Value subclass: Plain
  field: n :: Integer = 0

Object subclass: H
  smaller: a :: Comparable => a
  go => self smaller: Plain new
";
    let msgs = messages(source);
    assert!(
        msgs.iter()
            .any(|m| m.contains("Plain") && m.contains("Comparable")),
        "{msgs:?}"
    );
}

#[test]
fn enumerable_annotation_accepts_stdlib_collections() {
    // Seeding `Enumerable` must not make the stdlib's own collections fail it.
    let source = r"
Object subclass: H
  total: xs :: Enumerable(Integer) => xs
  go =>
    self total: #(1, 2).
    self total: (Set new).
    self total: (1 to: 3).
    self total: #{#a => 1}
";
    let msgs: Vec<_> = analyse_diags(source)
        .iter()
        .map(|d| d.message.to_string())
        .filter(|m| m.contains("conform"))
        .collect();
    assert!(msgs.is_empty(), "{msgs:?}");
}

#[test]
fn seeded_stdlib_protocols_do_not_change_selector_narrowing() {
    // A package protocol that is the only *package* protocol requiring `<`
    // must stay the unique answer even though the seeded `Comparable` also
    // requires it.
    use crate::semantic_analysis::protocol_registry::ProtocolRegistry;
    let module = parse_ok("Protocol define: Orderly\n  < other :: Self -> Boolean\n");
    let hierarchy = ClassHierarchy::with_builtins();
    let mut registry = ProtocolRegistry::new();
    let _ = registry.seed_and_register_module(&module, Vec::new(), &hierarchy, None);
    assert!(
        registry.has_protocol("Comparable"),
        "stdlib protocol is seeded"
    );
    assert_eq!(
        registry
            .find_unique_protocol_for_selector("<")
            .map(ecow::EcoString::as_str),
        Some("Orderly")
    );
}

#[test]
fn seeded_stdlib_protocols_do_not_trigger_visibility_errors() {
    let source = r"
Object subclass: Bag
  internal elements -> List(Integer) => #()
";
    let msgs: Vec<_> = analyse_diags(source)
        .iter()
        .map(|d| d.message.to_string())
        .filter(|m| m.contains("declared 'internal'"))
        .collect();
    assert!(msgs.is_empty(), "{msgs:?}");
}

#[test]
fn enumerable_annotation_flags_lazy_stream() {
    // `Stream` is lazy and has no `elements`: it is not `Enumerable`
    // (language features, "Eager vs Lazy — The Boundary").
    let source = r"
Object subclass: H
  total: xs :: Enumerable(Integer) => xs
  go => self total: #(1, 2) stream
";
    let msgs: Vec<_> = analyse_diags(source)
        .iter()
        .map(|d| d.message.to_string())
        .filter(|m| m.contains("conform"))
        .collect();
    assert_eq!(msgs, vec!["Stream does not conform to protocol Enumerable"]);
}

#[test]
fn printable_annotation_is_enforced() {
    let source = r"
ProtoObject subclass: Bare
  ping => 1

Object subclass: H
  show: a :: Printable => a
  go => self show: Bare new
";
    let msgs = messages(source);
    assert!(
        msgs.iter()
            .any(|m| m.contains("Bare") && m.contains("Printable")),
        "{msgs:?}"
    );
}

#[test]
fn typed_pattern_binding_cannot_carry_type_arguments() {
    // BT-5343: a typed *pattern* binding (`b :: T`) names a bare class only —
    // generic arguments there are a parse error (ADR 0107).
    let source = "Value subclass: Plain\n  field: n :: Integer = 0\n\nValue subclass: Boxed(T)\n  field: item :: T = 0\n\nObject subclass: H\n  go: v =>\n    v match: [\n      b :: Boxed(Plain) -> b;\n      _ -> 0\n    ]\n";
    let (_, diags) = crate::source_analysis::parse(crate::source_analysis::lex_with_eof(source));
    assert!(
        diags.iter().any(|d| d
            .message
            .contains("generic type arguments are not supported")),
        "{diags:?}"
    );
    // A parseable typed pattern parses clean.
    let ok = "Object subclass: H\n  go: v =>\n    v match: [\n      {#ok, n :: Integer} -> n;\n      _ -> 0\n    ]\n";
    let (_, ok_diags) = crate::source_analysis::parse(crate::source_analysis::lex_with_eof(ok));
    assert!(ok_diags.is_empty(), "fixture must parse: {ok_diags:?}");
}
