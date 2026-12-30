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
