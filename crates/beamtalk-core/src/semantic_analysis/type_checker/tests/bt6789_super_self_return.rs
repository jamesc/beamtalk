// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-6789: `super` runs with the live receiver, so `Self` in the return type
//! of the method a `super` send finds denotes the *sending* class, not the
//! superclass the method was looked up in.

use super::common::*;
use crate::semantic_analysis::alias_registry::{AliasInfo, AliasRegistry};

fn assert_clean(source: &str) {
    let found = diags(source);
    assert!(found.is_empty(), "expected no diagnostics, got: {found:#?}");
}

/// The one diagnostic `source` raises, which must say the body returns `body`.
fn assert_body_returns(source: &str, body: &str) {
    let found = diags(source);
    assert_eq!(found.len(), 1, "got: {found:#?}");
    assert!(
        found[0]
            .message
            .ends_with(&format!("but body returns {body}")),
        "got: {found:#?}"
    );
}

#[test]
fn instance_side_super_self_through_one_and_two_levels() {
    assert_clean(
        "typed Value subclass: PsBase
  me -> Self => self

typed PsBase subclass: PsSub
  me -> Self => super me

typed PsSub subclass: PsLeaf
  me -> Self => super me
  again -> PsLeaf => super me
",
    );
}

#[test]
fn class_side_super_self_through_one_and_two_levels() {
    assert_clean(
        "typed Object subclass: PsBase
  class make -> Self => self basicNew

typed PsBase subclass: PsSub
  class make -> Self => super make

typed PsSub subclass: PsLeaf
  class make -> Self => super make
  class again -> PsLeaf => super make
",
    );
}

#[test]
fn super_keyword_constructor_through_one_and_two_levels() {
    assert_clean(
        "typed Value subclass: PsBase
  field: a :: Integer = 0

typed PsBase subclass: PsSub
  class of: v :: Integer -> Self => super a: v

typed PsSub subclass: PsLeaf
  class of: v :: Integer -> Self => super a: v
  class again: v :: Integer -> PsLeaf => super a: v
",
    );
}

#[test]
fn super_new_answers_the_sending_class() {
    assert_clean(
        "typed Value subclass: PsBase
  field: a :: Integer = 0

typed PsBase subclass: PsSub
  class fresh -> Self => super new
  class of: v :: Integer -> Self => super new: #{#a => v}
",
    );
}

#[test]
fn generic_classes_instance_class_and_keyword_constructor() {
    assert_clean(
        "typed Value subclass: PsBase(E)
  field: item :: E | Nil = nil
  me -> Self => self
  class empty -> Self => self new

typed PsBase(R) subclass: PsSub(R)
  me -> Self => super me
  class empty -> Self => super empty
  class of: v :: R -> Self => super item: v

typed PsSub(T) subclass: PsLeaf(T)
  me -> Self => super me
  class empty -> Self => super empty
  class of: v :: T -> Self => super item: v

typed PsBase(Integer) subclass: PsInts
  me -> Self => super me
  class empty -> Self => super empty
",
    );
}

#[test]
fn self_nested_in_a_generic_and_self_class() {
    assert_clean(
        "typed Value subclass: PsBase
  wrapped -> Result(Self, Error) => Result ok: self
  kind -> Self class => self class
  class wrapped -> Result(Self, Error) => Result ok: self new

typed PsBase subclass: PsSub
  wrapped -> Result(Self, Error) => super wrapped
  again -> Result(PsSub, Error) => super wrapped
  kind -> Self class => super kind
  class wrapped -> Result(Self, Error) => super wrapped
  class again -> Result(PsSub, Error) => super wrapped
",
    );
}

#[test]
fn super_send_to_a_fixed_return_type_is_unchanged() {
    assert_clean(
        "typed Value subclass: PsBase
  count -> Integer => 1
  base -> PsBase => self

typed PsBase subclass: PsSub
  count -> Integer => super count
  base -> PsBase => super base
",
    );
    // `-> PsBase` promises no more than a `PsBase`.
    assert_body_returns(
        "typed Value subclass: PsBase
  base -> PsBase => self

typed PsBase subclass: PsSub
  me -> Self => super base
",
        "PsBase",
    );
}

#[test]
fn a_wrong_return_type_over_super_still_warns() {
    assert_body_returns(
        "typed Value subclass: PsBase
  me -> Self => self

typed PsBase subclass: PsSub
  name -> String => super me
",
        "PsSub",
    );
    assert_body_returns(
        "typed Object subclass: PsBase
  class make -> Self => self basicNew

typed PsBase subclass: PsSub
  class name -> String => super make
",
        "PsSub",
    );
}

/// The superclass method's type-parameter names are not the subclass's: a
/// binding reaches the subclass through its `superclass_type_args`.
#[test]
fn class_side_type_arguments_follow_the_superclass_mapping_not_names() {
    // `PsSub`'s `E` is unrelated to `PsBase`'s `E`, which it fixes to
    // `Integer`, so `wrap:` says nothing about it.
    assert_clean(
        "typed Value subclass: PsBase(E)
  class wrap: v :: E -> Self => self new

typed PsBase(Integer) subclass: PsSub(E)
  class wrapInt: n :: Integer -> PsSub(String) => super wrap: n
",
    );
    // `PsSub`'s `R` is `PsBase`'s `E`, so the argument binds it.
    assert_body_returns(
        "typed Value subclass: PsBase(E)
  class wrap: v :: E -> Self => self new

typed PsBase(R) subclass: PsSub(R)
  class wrapInt -> PsSub(String) => super wrap: 1
",
        "PsSub(Integer)",
    );
}

/// The same through a generated keyword constructor.
#[test]
fn keyword_constructor_type_arguments_follow_the_superclass_mapping() {
    assert_clean(
        "typed Value subclass: PsBase(E)
  field: item :: E = nil

typed PsBase(Integer) subclass: PsSub(E)
  class of: n :: Integer -> PsSub(String) => super item: n
",
    );
    assert_body_returns(
        "typed Value subclass: PsBase(E)
  field: item :: E = nil

typed PsBase(R) subclass: PsSub(R)
  class of -> PsSub(String) => super item: 1
",
        "PsSub(Integer)",
    );
}

/// A fixed return type is resolved on the superclass, aliases included
/// (`Bag(Num)` answers `Num`'s expansion, not a class named `Num`).
#[test]
fn super_send_expands_an_alias_in_a_superclass_type_argument() {
    let (module, hierarchy) = parse_and_build(
        "typed Value subclass: PsBase(E)
  first -> E => self subclassResponsibility

typed PsBase(Num) subclass: PsSub
  total -> Object => super first abs
",
    );
    let mut aliases = AliasRegistry::new();
    aliases.register_test_alias(AliasInfo {
        name: "Num".into(),
        params: vec![],
        annotation: TypeAnnotation::simple("String", Span::default()),
        is_internal: false,
        package: None,
        span: Span::default(),
        file: None,
    });
    let mut checker = TypeChecker::new();
    checker.set_alias_registry(aliases);
    checker.check_module(&module, &hierarchy);
    let found = checker.take_diagnostics();
    assert!(
        found.iter().any(|d| d.message.contains("abs")),
        "got: {found:#?}"
    );
}

/// An inherited class method sent without `super` binds the same way.
#[test]
fn inherited_class_method_type_arguments_follow_the_superclass_mapping() {
    assert_body_returns(
        "typed Value subclass: PsBase(E)
  class wrap: v :: E -> Self => self new

typed PsBase(R) subclass: PsSub(R)

typed Object subclass: PsUser
  run -> PsSub(String) => PsSub wrap: 1
",
        "PsSub(Integer)",
    );
}

/// Two superclass parameters mapped to one, bound differently: the answer
/// must not depend on which is visited first.
#[test]
fn conflicting_bindings_for_one_type_parameter_are_unknown() {
    assert_clean(
        "typed Value subclass: PsBase(A, B)
  class pair: a :: A with: b :: B -> Self => self new

typed PsBase(R, R) subclass: PsSub(R)
  class mixed -> PsSub(Symbol) => super pair: 1 with: \"x\"
",
    );
}
