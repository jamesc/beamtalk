// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-6371: a method's block parameter typed with an alias (or a `Block(...)`
//! whose type arguments are aliases) must expand before the call site's block
//! literal parameters are inferred, so `[:x | x + 1]` is typed like it is for
//! the spelled-out `Block(Integer, Integer)`.

use super::common::*;

fn unannotated(source: &str) -> Vec<String> {
    analyse_diags(source)
        .iter()
        .filter(|d| d.message.contains("unannotated parameter"))
        .map(|d| d.message.to_string())
        .collect()
}

#[test]
fn direct_block_type_is_clean() {
    let src = r"
type Step = Block(Integer, Integer)

typed Object subclass: Walker
  class direct: n :: Integer do: aBlock :: Block(Integer, Integer) -> Integer =>
    aBlock value: n

  class callDirect -> Integer =>
    self direct: 3 do: [:x | x + 1]
";
    assert_eq!(unannotated(src), Vec::<String>::new());
}

#[test]
fn alias_of_block_type_infers_block_params() {
    let src = r"
type Step = Block(Integer, Integer)

typed Object subclass: Walker
  class viaAlias: n :: Integer do: aBlock :: Step -> Integer =>
    aBlock value: n

  class callViaAlias -> Integer =>
    self viaAlias: 3 do: [:x | x + 1]
";
    assert_eq!(unannotated(src), Vec::<String>::new());
}

#[test]
fn alias_as_block_type_argument_infers_block_params() {
    let src = r"
type Rows = List(Integer)

typed Object subclass: Walker2
  class viaArgAlias: rows :: Rows do: aBlock :: Block(Rows, Integer, Rows) -> Rows =>
    aBlock value: rows value: 1

  class callViaArgAlias -> Rows =>
    self viaArgAlias: #(1, 2) do: [:acc :n | acc add: n]
";
    assert_eq!(unannotated(src), Vec::<String>::new());
}

/// Smoke check that both aliases are reported. The callee signatures already
/// reference them, so this does not isolate the call-site expansion's own
/// recording; the pushdown tests above are what prove the expansion.
#[test]
fn expansion_records_the_aliases_it_touched() {
    let src = r"
type Step = Block(Integer, Integer)
type Rows = List(Integer)

typed Object subclass: Walker
  class viaAlias: n :: Integer do: aBlock :: Step -> Integer =>
    aBlock value: n

  class viaArg: rows :: Integer do: aBlock :: Block(Rows, Integer) -> Integer =>
    aBlock value: #()

  class a -> Integer =>
    self viaAlias: 3 do: [:x | x + 1]

  class b -> Integer =>
    self viaArg: 3 do: [:r | r size]
";
    let tokens = crate::source_analysis::lex_with_eof(src);
    let (module, _) = crate::source_analysis::parse(tokens);
    let got: Vec<String> = crate::semantic_analysis::analyse(&module)
        .referenced_aliases
        .iter()
        .map(ToString::to_string)
        .collect();
    assert!(got.contains(&"Step".to_string()), "got {got:?}");
    assert!(got.contains(&"Rows".to_string()), "got {got:?}");
}

/// The parser rejects `type E = …` (single-letter names are reserved), but a
/// registry can still be built another way; the expansion must leave a
/// callee's type variable alone, since substitution outranks the alias table.
#[test]
fn alias_named_like_a_type_variable_is_not_expanded() {
    use crate::semantic_analysis::alias_registry::{AliasInfo, AliasRegistry};
    let mut registry = AliasRegistry::new();
    registry.register_test_alias(AliasInfo {
        name: "E".into(),
        params: vec![],
        annotation: crate::ast::TypeAnnotation::simple(
            "String",
            crate::source_analysis::Span::default(),
        ),
        is_internal: false,
        package: None,
        span: crate::source_analysis::Span::default(),
        file: None,
    });
    let hierarchy = ClassHierarchy::build(&make_module(vec![])).0;
    let mut checker = TypeChecker::new();
    checker.set_alias_registry(std::sync::Arc::new(registry));
    let dt = DeclaredType::parse("Block(E, E, Boolean)");
    assert_eq!(checker.expand_declared_aliases(&dt, &hierarchy), dt);
}

#[test]
fn union_alias_inside_a_union_still_pushes_block_params_down() {
    let src = r"
type Handler = Block(Integer, Integer) | Symbol

typed Object subclass: Walker
  class run: n :: Integer with: h :: Handler | Nil -> Integer =>
    n

  class call -> Integer =>
    self run: 3 with: [:x | x + 1]
";
    assert_eq!(unannotated(src), Vec::<String>::new());
}

/// ADR 0164 §5: a parametric alias with arguments is instantiated, so the
/// block-parameter push-down sees `Block(String, Integer)`; the bare
/// reference has every parameter `Dynamic`.
#[test]
fn parametric_alias_with_arguments_expands_to_its_instantiation() {
    use crate::semantic_analysis::alias_registry::AliasRegistry;
    let mut registry = AliasRegistry::new();
    registry.register_test_alias(
        AliasRegistry::from_source_text("type Step(A) = Block(A, Integer)").expect("an alias"),
    );
    let hierarchy = ClassHierarchy::build(&make_module(vec![])).0;
    let mut checker = TypeChecker::new();
    checker.set_alias_registry(std::sync::Arc::new(registry));
    let applied = checker.expand_declared_aliases(&DeclaredType::parse("Step(String)"), &hierarchy);
    assert_eq!(applied.to_string(), "Block(String, Integer)");
    let bare = checker.expand_declared_aliases(&DeclaredType::simple("Step"), &hierarchy);
    assert_eq!(bare.to_string(), "Block(Dynamic, Integer)");
}

/// A checker whose alias table holds `decls`, one declaration each.
fn checker_with_aliases(decls: &[&str]) -> TypeChecker {
    use crate::semantic_analysis::alias_registry::AliasRegistry;
    let mut registry = AliasRegistry::new();
    for decl in decls {
        registry.register_test_alias(AliasRegistry::from_source_text(decl).expect("an alias"));
    }
    let mut checker = TypeChecker::new();
    checker.set_alias_registry(std::sync::Arc::new(registry));
    checker
}

/// ADR 0164 §5: every alias walker reads a reference through
/// `alias_expansion`: a parametric alias with arguments is its instantiated
/// body, a bare one has `Dynamic` arguments, and a non-parametric alias given
/// arguments or a class is no alias reference.
#[test]
fn alias_expansion_instantiates_a_parametric_alias() {
    let mut checker = checker_with_aliases(&[
        "type Opt(T) = T | Nil",
        "type MyList = List",
        "type Pair(A, B) = Opt(A) | B",
    ]);
    let expand = |checker: &mut TypeChecker, ty: &str| {
        checker
            .alias_expansion(&DeclaredType::parse(ty))
            .map(|(name, body)| (name.to_string(), body.to_string()))
    };
    assert_eq!(
        expand(&mut checker, "Opt(Integer)"),
        Some(("Opt".into(), "Integer | Nil".into()))
    );
    assert_eq!(
        expand(&mut checker, "Opt"),
        Some(("Opt".into(), "Dynamic | Nil".into()))
    );
    // Simultaneous substitution: `Pair(B, Integer)` binds `A := B` and
    // `B := Integer` at once, so the argument `B` is not rewritten.
    assert_eq!(
        expand(&mut checker, "Pair(B, Integer)"),
        Some(("Pair".into(), "Opt(B) | Integer".into()))
    );
    for unchanged in ["MyList(Integer)", "List(Integer)", "Integer | Nil"] {
        assert_eq!(expand(&mut checker, unchanged), None, "{unchanged}");
    }
}

/// `Printable & Opt(Integer)` with `type Opt(T) = T | Nil` is an
/// intersection with a union operand, as `Printable & Opt` is, so the
/// conformance pass leaves it to the argument check.
#[test]
fn parametric_alias_with_arguments_is_a_union_operand_of_an_intersection() {
    let mut checker = checker_with_aliases(&["type Opt(T) = T | Nil"]);
    let with = |operand: &str| DeclaredType::Intersection {
        left: Box::new(DeclaredType::simple("Printable")),
        right: Box::new(DeclaredType::parse(operand)),
    };
    assert!(checker.intersection_has_union_operand(&with("Opt"), &mut Vec::new()));
    assert!(checker.intersection_has_union_operand(&with("Opt(Integer)"), &mut Vec::new()));
}
