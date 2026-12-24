// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-6602: two aliases of one module whose generated Erlang `-type` names
//! are equal are a compile-time error at the second alias, not an erlc error.

use super::*;
use crate::source_analysis::Severity;

fn errors(src: &str) -> Vec<String> {
    let tokens = crate::source_analysis::lex_with_eof(src);
    let (module, parse_diags) = crate::source_analysis::parse(tokens);
    assert!(parse_diags.is_empty(), "parse diagnostics: {parse_diags:?}");
    analyse(&module)
        .diagnostics
        .iter()
        .filter(|d| d.severity == Severity::Error)
        .map(|d| d.message.to_string())
        .collect()
}

#[test]
fn camel_and_underscore_spellings_collide() {
    let errs = errors("type MyType = Integer\ntype My_type = String\n");
    assert_eq!(errs.len(), 1, "{errs:?}");
    assert!(
        errs[0].contains("`My_type`")
            && errs[0].contains("`my_type()`")
            && errs[0].contains("`MyType`"),
        "{errs:?}"
    );
}

#[test]
fn mangled_builtin_and_plain_name_collide() {
    let errs = errors("type Timeout = Integer\ntype BT__Timeout = String\n");
    assert_eq!(errs.len(), 1, "{errs:?}");
    assert!(
        errs[0].contains("`BT__Timeout`")
            && errs[0].contains("`bt__timeout()`")
            && errs[0].contains("`Timeout`"),
        "{errs:?}"
    );
}

#[test]
fn distinct_names_do_not_collide() {
    let errs = errors("type MyType = Integer\ntype Timeout = String\ntype Other = Integer\n");
    assert!(errs.is_empty(), "{errs:?}");
}

#[test]
fn collision_has_a_hint() {
    let tokens =
        crate::source_analysis::lex_with_eof("type MyType = Integer\ntype My_type = String\n");
    let (module, _) = crate::source_analysis::parse(tokens);
    let analysis = analyse(&module);
    let error = analysis
        .diagnostics
        .iter()
        .find(|d| d.severity == Severity::Error)
        .expect("a collision");
    assert!(
        error
            .hint
            .as_ref()
            .is_some_and(|hint| hint.contains("Rename one")),
        "{error:?}"
    );
}

#[test]
fn different_numbers_of_parameters_do_not_collide() {
    let errs = errors("type MyType = Integer\ntype My_type(T) = List(T)\n");
    assert!(errs.is_empty(), "{errs:?}");
}

/// BT-6671: a live declaration is compared with every loaded alias.
#[test]
fn live_redefinition_colliding_with_a_loaded_alias_is_rejected() {
    use crate::semantic_analysis::protocol_registry::ProtocolRegistry;

    let (hierarchy, protocols) = (ClassHierarchy::with_builtins(), ProtocolRegistry::new());
    let mut loaded = AliasRegistry::from_source_text("type MyType = Integer").expect("an alias");
    loaded.file = Some("a.bt".into());
    let mut registry = AliasRegistry::new();
    registry.register_test_alias(loaded);
    let mut redefine = |src: &str| {
        let (module, _) = crate::source_analysis::parse(crate::source_analysis::lex_with_eof(src));
        let diagnostics = registry.redefine_alias(&module.type_aliases[0], &hierarchy, &protocols);
        (diagnostics, registry.get("My_type").is_some())
    };

    let (diagnostics, committed) = redefine("type My_type = String");
    assert_eq!(diagnostics.len(), 1, "{diagnostics:?}");
    assert!(
        diagnostics[0].message.contains("`MyType` (a.bt)"),
        "{diagnostics:?}"
    );
    assert!(!committed, "a rejected redefinition must not commit");
    // The loaded alias itself can be redefined.
    assert!(redefine("type MyType = String").0.is_empty());
}
