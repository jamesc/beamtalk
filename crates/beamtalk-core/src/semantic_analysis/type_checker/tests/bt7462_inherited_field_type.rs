// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-7462: a field inherited from a generic class has the type that the
//! subclass gives it, wherever a value is put into it.

use super::common::*;

const CLASSES: &str = "\
typed Value subclass: Template
  render -> String => \"t\"

typed Actor subclass: Slot(T)
  state: item :: T | Nil = nil
  state: items :: List(T) = #()

typed Slot(Template) subclass: Box
typed Slot(U) subclass: Forward(U)
typed Forward(Template) subclass: Deep
typed Slot subclass: Raw

typed Value subclass: Pair(A, B)
  field: left :: A
  field: right :: B

typed Pair(Integer, B) subclass: Numbered(B)
typed Numbered(String) subclass: Label

";

/// The `Type` findings of `CLASSES` and `source`.
fn mismatches(source: &str) -> Vec<String> {
    diags_parse_ok_with_expect(&format!("{CLASSES}{source}"))
        .iter()
        .filter(|d| d.category == Some(DiagnosticCategory::Type))
        .map(|d| d.message.to_string())
        .collect()
}

#[test]
fn a_write_is_checked_against_the_type_the_subclass_gives() {
    let write = |superclass: &str, value: &str| {
        mismatches(&format!(
            "typed {superclass} subclass: Use\n  go: t :: Template -> Object => {value}\n"
        ))
    };
    let expected = "Type mismatch: field `item` declared as Template | Nil, got Integer";
    for superclass in ["Slot(Template)", "Box", "Forward(Template)", "Deep"] {
        assert_eq!(write(superclass, "self.item := 42"), [expected]);
        assert_eq!(write(superclass, "self.item := t"), [""; 0]);
        assert_eq!(write(superclass, "self.item := nil"), [""; 0]);
        assert_eq!(write(superclass, "self.items := #(t)"), [""; 0]);
    }
    assert_eq!(
        write("Box", "self.items := 1"),
        ["Type mismatch: field `items` declared as List(Template), got Integer"]
    );
    // Nothing says what `T` is.
    for superclass in ["Slot", "Raw"] {
        assert_eq!(write(superclass, "self.item := 42"), [""; 0]);
    }
}

#[test]
fn a_parameter_that_is_passed_on_stays_open() {
    for (class, value) in [("Forward2(T)", "T"), ("Forward2(V)", "V")] {
        let source = format!(
            "typed Slot({value}) subclass: {class}\n  go: x :: {value} -> Object => self.item := x\n"
        );
        assert_eq!(mismatches(&source), [""; 0], "{source}");
    }
}

#[test]
fn a_literal_constructor_map_is_checked_against_it() {
    let construct =
        |send: &str| mismatches(&format!("Object subclass: Use\n  class go => {send}\n"));
    assert_eq!(construct("Box spawnWith: #{#item => 42}").len(), 1);
    assert_eq!(
        construct("Box spawnWith: #{#item => Template new}"),
        [""; 0]
    );
    assert_eq!(construct("Raw spawnWith: #{#item => 42}"), [""; 0]);
    assert_eq!(
        construct("Label new: #{#left => \"x\", #right => \"y\"}").len(),
        1
    );
    assert_eq!(construct("Label new: #{#left => 1, #right => 2}").len(), 1);
    assert_eq!(
        construct("Label new: #{#left => 1, #right => \"y\"}"),
        [""; 0]
    );
}

#[test]
fn a_slot_without_a_default_is_missing_where_the_runtime_says_so() {
    let missing = |class: &str, send: &str| {
        let source = format!(
            "typed Actor subclass: Full(T)\n  state: item :: T\n\n\
             typed Value subclass: One(T)\n  field: item :: T\n\n\
             typed {class} subclass: Sub\n\n\
             Object subclass: Use\n  class go => Sub {send}\n"
        );
        diags_parse_ok_with_expect(&source)
            .iter()
            .filter(|d| d.category == Some(DiagnosticCategory::DefiniteAssignment))
            .count()
    };
    // An actor is checked at its start, by the type its class declares.
    assert_eq!(missing("Full(Integer)", "spawn"), 1);
    assert_eq!(missing("Full(Integer | Nil)", "spawn"), 1);
    // Nothing checks a Value, and `nil` is an `Integer | Nil`.
    assert_eq!(missing("One(Integer)", "new"), 1);
    assert_eq!(missing("One(Integer | Nil)", "new"), 0);
}

/// The parameter of each subclass has the name of another parameter of
/// `Pair(A, B)` or `Slot2(A, B)`: the type that the subclass gives must not be
/// read in the parameters of the superclass.
#[test]
fn a_parameter_with_the_name_of_another_one_above_is_not_mixed_up() {
    let construct = |header: &str, send: &str| {
        mismatches(&format!(
            "typed Actor subclass: Slot2(A, B)\n  state: left :: A | Nil = nil\n  \
             state: right :: B | Nil = nil\n\ntyped {header}\n\n\
             Object subclass: Use\n  class go => {send}\n"
        ))
    };
    let one = "Pair(Integer, A) subclass: Tagged(A)";
    let nested = "Pair(Integer, List(A)) subclass: Tagged(A)";
    let swapped = "Pair(B, A) subclass: Tagged(A, B)";
    for (header, map) in [
        (one, "#{#left => 1, #right => \"x\"}"),
        (nested, "#{#left => 1, #right => #(\"x\")}"),
        (swapped, "#{#left => 1, #right => \"x\"}"),
    ] {
        assert_eq!(
            construct(header, &format!("Tagged new: {map}")),
            [""; 0],
            "{header}"
        );
        let actor = header.replace("Pair", "Slot2");
        assert_eq!(
            construct(&actor, &format!("Tagged spawnWith: {map}")),
            [""; 0],
            "{actor}"
        );
    }
    let wrong = "Tagged new: #{#left => \"x\", #right => \"x\"}";
    assert_eq!(construct(one, wrong).len(), 1);

    let write = |value: &str, ty: &str| {
        mismatches(&format!(
            "typed Actor subclass: Slot2(A, B)\n  state: left :: A | Nil = nil\n  \
             state: right :: B | Nil = nil\n\n\
             typed Slot2(Integer, A) subclass: Tagged(A)\n  \
             go: x :: {ty} -> Object => {value}\n"
        ))
    };
    assert_eq!(write("self.right := x", "A"), [""; 0]);
    assert_eq!(write("self.left := x", "Integer"), [""; 0]);
    assert_eq!(write("self.left := x", "String").len(), 1);
}
