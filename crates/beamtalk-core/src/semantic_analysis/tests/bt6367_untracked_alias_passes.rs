// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-6367: the passes that resolve a declared type outside the type checker
//! (sendability tiering, definite-assignment nil admission, the alias
//! registry's own tooling entry point) must report the aliases they expand
//! through `referenced_aliases`, like the checker does (BT-6330). A class that
//! uses an alias only in one of them is otherwise missing from
//! `beamtalk_alias_xref`, and a live redefinition of the alias never rechecks
//! it.

use super::*;

fn referenced(src: &str) -> Vec<String> {
    let tokens = crate::source_analysis::lex_with_eof(src);
    let (module, _) = crate::source_analysis::parse(tokens);
    analyse(&module)
        .referenced_aliases
        .iter()
        .map(ToString::to_string)
        .collect()
}

#[test]
fn late_slot_nil_admission_records_the_slots_alias() {
    // `Maybe` is used only in the `late` slot's annotation, which the type
    // checker never resolves; only the nil-admission check expands it.
    let got = referenced(
        "type Maybe = Integer | Nil\n\n\
         Actor subclass: Holder\n  late state: x :: Maybe\n",
    );
    assert_eq!(got, vec!["Maybe".to_string()]);
}

#[test]
fn block_capture_tiering_records_a_value_fields_alias() {
    // `Handle` is used only as `V`'s field type, which the tiering of the
    // captured `v` expands; the checker resolves neither the field nor `v`'s
    // fields.
    let got = referenced(
        "type Handle = Port\n\n\
         Value subclass: V\n  field: h :: Handle\n\n\
         Actor subclass: Worker\n  schedule: aBlock => aBlock value\n\n\
         Object subclass: Main\n  \
         run: v :: V with: worker :: Worker =>\n    worker schedule: [v printString]\n",
    );
    assert_eq!(got, vec!["Handle".to_string()]);
}

#[test]
fn argument_tiering_records_a_value_fields_alias() {
    // The checker's own `tier_of` callers (argument sendability) record too.
    let got = referenced(
        "type Handle = Port\n\n\
         Value subclass: V\n  field: h :: Handle\n\n\
         Actor subclass: Worker\n  take: x => x\n\n\
         Object subclass: Main\n  \
         run: v :: V with: worker :: Worker =>\n    worker take: v\n",
    );
    assert!(
        got.contains(&"Handle".to_string()),
        "expected Handle in {got:?}"
    );
}

#[test]
fn alias_registry_tooling_resolution_reports_its_dependencies() {
    use crate::semantic_analysis::alias_registry::{AliasInfo, AliasRegistry};
    let mut registry = AliasRegistry::new();
    for (name, target) in [("Outer", "Inner"), ("Inner", "Integer")] {
        registry.register_test_alias(AliasInfo {
            name: name.into(),
            params: vec![],
            annotation: TypeAnnotation::simple(target, Span::default()),
            is_internal: false,
            package: None,
            span: Span::default(),
            file: None,
        });
    }
    let declared = crate::semantic_analysis::class_hierarchy::DeclaredType::parse("Outer");
    let (_, deps) = registry.resolve_declared_with_deps(&declared);
    assert_eq!(
        deps,
        vec![EcoString::from("Inner"), EcoString::from("Outer")]
    );
}

#[test]
fn construction_site_nil_admission_records_the_missing_fields_alias() {
    // `M` only constructs a `P`; the alias is `P`'s field type, expanded by
    // the definite-assignment check for the field `new` leaves unassigned.
    let got = referenced(
        "type Req = Integer\n\n\
         Value subclass: P\n  field: n :: Req\n\n\
         Object subclass: M\n  make => P new\n",
    );
    assert!(got.contains(&"Req".to_string()), "got {got:?}");
}

// BT-6370: whether a field is in the class's list of fields an actor's start
// checks for a value depends on its alias, so the class must be recorded as
// depending on it. Only the class that declares the field: a start reads the lists
// of the superclasses from their own metadata (BT-7119).

#[test]
fn init_nil_check_records_an_eager_fields_alias() {
    // `Maybe` appears only as an eager, default-less field's type; the type
    // checker never resolves a field annotation nobody reads or constructs.
    let got = referenced(
        "type Maybe = Integer | Nil\n\n\
         Actor subclass: Holder\n  state: x :: Maybe\n",
    );
    assert_eq!(got, vec!["Maybe".to_string()]);
}

#[test]
fn init_nil_check_leaves_a_superclass_alias_to_the_superclass() {
    use crate::semantic_analysis::class_hierarchy::{ClassInfo, DeclaredType};
    let mut base = ClassInfo::test("Base", Some("Actor"));
    base.state = vec!["x".into()];
    base.state_types
        .insert("x".into(), DeclaredType::Simple("Maybe".into()));
    base.state_has_default.insert("x".into(), false);
    let src = "type Maybe = Integer | Nil\n\nBase subclass: Derived\n  go => 1\n";
    let tokens = crate::source_analysis::lex_with_eof(src);
    let (module, _) = crate::source_analysis::parse(tokens);
    let package = crate::semantic_analysis::PackageContext::new().with_classes(vec![base]);
    let result = analyse_full(&module, AnalysisContext::default().with_package(&package));
    assert!(
        result.referenced_aliases.is_empty(),
        "got {:?}",
        result.referenced_aliases
    );
}
