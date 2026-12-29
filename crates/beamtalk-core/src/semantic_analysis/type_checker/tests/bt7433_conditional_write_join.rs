// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-7433: after a conditional whose arm writes an outer local, the local
//! has the type it had before only on the paths that don't write it, and
//! there with what the condition proves: `t isNil ifTrue: [t := "a"]` leaves
//! no `nil`. BT-4636's join kept the type from before the send in every case.

use super::common::*;

fn class(body: &str) -> String {
    format!(
        r"
typed Actor subclass: Repro
  need: s :: String -> String => s
  next -> String | Nil => nil
  mixed -> Integer | String | Nil => nil
  name -> String => 1 printString
  fetch -> Result(String, Error) => Result ok: self name
  bad: s :: String -> Boolean => s isEmpty

  go: p :: Boolean items: items :: List(String) other: other :: String | Nil -> Object =>
{body}
    0
"
    )
}

fn assert_clean(body: &str) {
    assert_parses_cleanly(&class(body));
    assert_clean_diags(&type_dnu_diags(&class(body)), body);
}

fn assert_rejected(body: &str) {
    assert_parses_cleanly(&class(body));
    assert_has_diags(&type_dnu_diags(&class(body)), body);
}

/// `t` starts as `String | Nil`, `send` runs, and a `String` is needed.
fn after(send: &str) -> String {
    format!("    t := self next\n    {send}\n    self need: t")
}

#[test]
fn an_arm_that_replaces_nil_leaves_none() {
    for send in [
        r#"t isNil ifTrue: [t := "a"]"#,
        r#"t notNil ifFalse: [t := "a"]"#,
        r#"t =:= nil ifTrue: [t := "a"]"#,
        r#"(t isNil or: [p]) ifTrue: [t := "a"]"#,
        r#"(t isNil or: [self bad: t]) ifTrue: [t := "a"]"#,
        r#"(t isNil or: [p not and: [self bad: t]]) ifTrue: [t := "a"]"#,
        r#"(t notNil and: [p]) ifFalse: [t := "a"]"#,
        r#"t ifNil: [t := "a"]"#,
        r#"t isNil ifTrue: [t := "a"] ifFalse: [p]"#,
        r#"t notNil ifTrue: [p] ifFalse: [t := "a"]"#,
        r#"t isNil ifTrue: [p ifTrue: [t := "a"] ifFalse: [t := "b"]]"#,
        r#"t ifNil: [t := "a"] ifNotNil: [:v | v size]"#,
        r#"t ifNotNil: [:v | v size] ifNil: [t := "a"]"#,
        // The condition assigns the local it tests.
        r#"(t := self next) ifNil: [t := "a"]"#,
        r#"(t := self next) isNil ifTrue: [t := "a"]"#,
    ] {
        assert_clean(&after(send));
    }
}

#[test]
fn a_local_every_arm_writes_loses_its_old_type() {
    assert_clean(&after(r#"p ifTrue: [t := "a"] ifFalse: [t := "b"]"#));
    assert_clean(&after(r#"p ifFalse: [t := "a"] ifTrue: [t := "b"]"#));
    assert_clean(&after(r#"other ifNil: [t := "a"] ifNotNil: [:o | t := o]"#));
}

#[test]
fn an_arm_that_never_comes_back_leaves_nothing() {
    assert_clean(&after(
        r#"p ifTrue: [t := "a"] ifFalse: [self error: "no"]"#,
    ));
    assert_clean(&after(r#"p ifTrue: [t := "a"] ifFalse: [^1]"#));
}

#[test]
fn a_path_that_may_leave_nil_keeps_it() {
    for send in [
        // The condition says nothing about `t`, or not enough.
        r#"p ifTrue: [t := "a"]"#,
        r#"other isNil ifTrue: [t := "a"]"#,
        r#"(t isNil and: [p]) ifTrue: [t := "a"]"#,
        r#"other ifNil: [t := "a"]"#,
        // The arm runs on the other answer.
        r#"t isNil ifFalse: [t := "a"]"#,
        r#"t notNil ifTrue: [t := "a"]"#,
        r#"t ifNotNil: [:v | t := "a"]"#,
        // An arm leaves a `nil` itself.
        "t isNil ifTrue: [t := self next]",
        r#"t isNil ifTrue: [p ifTrue: [t := "a"]]"#,
        r#"p ifTrue: [t := "a"] ifFalse: [t := nil]"#,
        r#"p ifTrue: [t := "a"] ifFalse: [p ifTrue: [^1]]"#,
        r#"p ifTrue: [t := "a"] ifFalse: [p ifTrue: [self error: "no"]]"#,
        "self fetch ifOk: [:v | t := v] ifError: [:e | nil]",
        "self fetch ifOk: [:v | t := v] ifError: [:e | t := nil]",
        "self fetch ifOk: [:v | t := v]",
        // Not a conditional: the block may not run at all.
        r#"items do: [:e | t := "a"]"#,
        r#"[t isNil and: [p]] whileTrue: [t := "a"]"#,
        r#"p match: [_ :: True -> t := "a"; _ -> 1]"#,
        // The condition writes `t` after it tested it.
        r#"(t notNil and: [t := self next. p]) ifFalse: [t := "a"]"#,
        r#"(t isNil or: [t := self next. p]) ifTrue: [t := "a"]"#,
        r#"(t notNil and: [(t := self next) isNil]) ifFalse: [t := "a"]"#,
        r#"(t isNil or: [(t := self next) notNil]) ifTrue: [t := "a"]"#,
    ] {
        assert_rejected(&after(send));
    }
}

/// The condition was tested before the earlier messages of the cascade ran.
#[test]
fn a_later_cascade_message_proves_nothing_of_the_local() {
    assert_rejected(&after(
        r#"t isNil ifFalse: [t := self next]; ifTrue: [t := "a"]"#,
    ));
}

/// Only the part of the old type the condition leaves is kept.
#[test]
fn other_members_of_the_union_stay() {
    assert_rejected("    t := self mixed\n    t isNil ifTrue: [t := \"a\"]\n    self need: t");
    assert_clean(
        "    t := self mixed\n    (t isKindOf: String) ifFalse: [t := \"a\"]\n    self need: t",
    );
}

/// A test that can't fail for the declared type adds no `nil` to it.
#[test]
fn a_test_of_a_type_without_nil_adds_none() {
    assert_clean("    t := \"x\"\n    t notNil ifTrue: [t := \"a\"]\n    self need: t");
    assert_clean("    t := \"x\"\n    t isNil ifTrue: [t := \"a\"]\n    self need: t");
}
