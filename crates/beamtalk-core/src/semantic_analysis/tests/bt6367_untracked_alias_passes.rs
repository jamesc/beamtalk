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

// BT-6370: codegen's init-time nil check (`typed_no_default_fields`) decides whether a field joins the generated
// `init`'s definite-assignment check by expanding the field's alias, so the
// class must be recorded as depending on it.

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
fn init_nil_check_records_an_inherited_fields_alias() {
    // The subclass declares no field of its own; the nil check codegen runs
    // for it walks the superclass chain, so the parent's alias counts.
    let got = referenced(
        "type Maybe = Integer | Nil\n\n\
         Actor subclass: Base\n  state: x :: Maybe\n\n\
         Base subclass: Derived\n  go => 1\n",
    );
    assert_eq!(got, vec!["Maybe".to_string()]);
}

// A cross-file ancestor's slot types are structured `DeclaredType`s in
// `ClassInfo`; the nil check must read them as such, not re-parse their text.

fn cross_file_base(
    state_type: crate::semantic_analysis::class_hierarchy::DeclaredType,
) -> Vec<String> {
    use crate::semantic_analysis::class_hierarchy::ClassInfo;
    let mut base = ClassInfo::test("Base", Some("Actor"));
    base.state = vec!["x".into()];
    base.state_types.insert("x".into(), state_type);
    base.state_has_default.insert("x".into(), false);
    let src = "type Maybe = Integer | Nil\n\nBase subclass: Derived\n  go => 1\n";
    let tokens = crate::source_analysis::lex_with_eof(src);
    let (module, _) = crate::source_analysis::parse(tokens);
    let package = crate::semantic_analysis::PackageContext::new().with_classes(vec![base]);
    analyse_full(&module, AnalysisContext::default().with_package(&package))
        .referenced_aliases
        .iter()
        .map(ToString::to_string)
        .collect()
}

#[test]
fn init_nil_check_records_a_cross_file_ancestors_alias() {
    use crate::semantic_analysis::class_hierarchy::DeclaredType;
    assert_eq!(
        cross_file_base(DeclaredType::Simple("Maybe".into())),
        vec!["Maybe".to_string()]
    );
}

#[test]
fn init_nil_check_reads_a_cross_file_type_structurally() {
    use crate::semantic_analysis::class_hierarchy::DeclaredType;
    use crate::semantic_analysis::definite_assignment::typed_no_default_fields;
    // A class whose *name* is `Maybe | Nil` is one opaque nominal type, not the
    // union its text spells; re-parsing the rendered string would read it as
    // `Maybe | Nil`, expand the alias and wrongly treat the slot as nilable.
    let mut base =
        crate::semantic_analysis::class_hierarchy::ClassInfo::test("Base", Some("Actor"));
    base.state = vec!["x".into()];
    base.state_types
        .insert("x".into(), DeclaredType::Simple("Maybe | Nil".into()));
    base.state_has_default.insert("x".into(), false);
    let src = "type Maybe = Integer | Nil\n\nBase subclass: Derived\n  go => 1\n";
    let tokens = crate::source_analysis::lex_with_eof(src);
    let (module, _) = crate::source_analysis::parse(tokens);
    let package = crate::semantic_analysis::PackageContext::new().with_classes(vec![base]);
    let result = analyse_full(&module, AnalysisContext::default().with_package(&package));
    let mut deps = Vec::new();
    let fields = typed_no_default_fields(
        &module,
        Some(&result.class_hierarchy),
        "Derived",
        &result.alias_registry,
        &mut deps,
    );
    assert_eq!(fields.len(), 1, "got {fields:?}");
    assert!(deps.is_empty(), "no alias is expanded: got {deps:?}");
}
