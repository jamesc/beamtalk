// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-6330: every place the type checker resolves a declared type through an
//! alias registry must record the aliases it touched in `referenced_aliases`
//! (ADR 0108's hot-reload re-check trigger: `beamtalk_alias_xref` is fed from
//! it, and `beamtalk_recheck` re-checks exactly the classes it names when an
//! alias is redefined).
//!
//! Module `B` is the only module checked. The hierarchy is built over the
//! other module's classes too, so an alias reaches `B` only through a field
//! type, a method return type or a generic superclass, the three ways the
//! recording used to be missed.

use super::common::*;
use crate::semantic_analysis::alias_registry::{AliasInfo, AliasRegistry};
use crate::semantic_analysis::protocol_registry::ProtocolRegistry;

fn referenced_by_checking(other: &str, b: &str) -> Vec<String> {
    let mut alias_registry = AliasRegistry::new();
    alias_registry.register_test_alias(AliasInfo {
        name: "Small".into(),
        params: vec![],
        annotation: TypeAnnotation::simple("Integer", span()),
        is_internal: false,
        package: None,
        span: span(),
        file: None,
    });
    let combined = parse_ok(&format!("{other}\n{b}"));
    let hierarchy = ClassHierarchy::build(&combined).0;
    let b_module = parse_ok(b);
    let protocols = ProtocolRegistry::new();
    let mut checker = TypeChecker::new();
    checker.set_alias_registry(alias_registry.clone());
    checker.check_type_arguments_in_module(&b_module, &hierarchy, &protocols);
    checker.check_module_with_protocols_and_aliases(
        &b_module,
        &hierarchy,
        &protocols,
        &alias_registry,
    );
    let mut referenced: Vec<String> = checker
        .take_referenced_aliases()
        .into_iter()
        .map(|n| n.to_string())
        .collect();
    referenced.sort();
    referenced
}

fn small() -> Vec<String> {
    vec!["Small".to_string()]
}

#[test]
fn self_field_read_records_the_fields_alias() {
    let got = referenced_by_checking(
        "",
        "Object subclass: B\n  state: n :: Small\n  get => self.n\n",
    );
    assert_eq!(got, small());
}

#[test]
fn bare_field_read_records_the_fields_alias() {
    let got = referenced_by_checking(
        "Object subclass: C\n  state: n :: Small\n  n => self.n\n",
        "C subclass: B\n  get => n\n",
    );
    assert_eq!(got, small());
}

#[test]
fn inherited_return_type_alias_is_recorded_at_the_call_site() {
    let got = referenced_by_checking(
        "Object subclass: C\n  make -> Small => 1\n",
        "Object subclass: B\n  run: c :: C => c make\n",
    );
    assert_eq!(got, small());
}

#[test]
fn class_side_return_type_alias_is_recorded_at_the_call_site() {
    let got = referenced_by_checking(
        "Object subclass: C\n  class make -> Small => 1\n",
        "Object subclass: B\n  run => C make\n",
    );
    assert_eq!(got, small());
}

#[test]
fn generic_superclass_alias_argument_is_recorded() {
    let got = referenced_by_checking(
        "Object subclass: Box(T)\n  state: item :: T = nil\n",
        "Box(Small) subclass: B\n",
    );
    assert_eq!(got, small());
}
