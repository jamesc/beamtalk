// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-6351 review: the type-argument walk records the aliases a generic
//! annotation names (ADR 0108's hot-reload re-check trigger), including at
//! sites no other pass resolves: a default-less `state:` field and a
//! superclass type argument.

use super::common::*;
use crate::semantic_analysis::alias_registry::{AliasInfo, AliasRegistry};

fn referenced_by(source: &str) -> Vec<String> {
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
    let module = parse_ok(source);
    let hierarchy = ClassHierarchy::build(&module).0;
    let mut checker = TypeChecker::new();
    checker.set_alias_registry(alias_registry);
    checker.check_type_arguments_in_module(&module, &hierarchy, &ProtocolRegistry::new());
    checker
        .take_referenced_aliases()
        .into_iter()
        .map(|n| n.to_string())
        .collect()
}

#[test]
fn default_less_generic_state_field_records_its_alias() {
    let referenced = referenced_by("Object subclass: Holder\n  state: items :: List(Small)\n");
    assert_eq!(referenced, vec!["Small".to_string()]);
}

#[test]
fn generic_superclass_type_argument_records_its_alias() {
    let referenced = referenced_by(
        "Object subclass: Box(T)\n  state: item :: T = nil\n\nBox(List(Small)) subclass: Foo\n",
    );
    assert_eq!(referenced, vec!["Small".to_string()]);
}
