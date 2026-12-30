// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-7435: after a `match:` whose arms cover the scrutinee, a local has the
//! type it had before only through the arms that come back without writing it.
//! Also: a conditional's path that a `nil` test of an exact `nil` rules out
//! leaves nothing of the old type.

use super::common::*;

fn class(body: &str) -> String {
    format!(
        r"
typed Actor subclass: Repro
  need: s :: String -> String => s
  next -> String | Nil => nil
  fetch -> Result(String, Error) => Result ok: 1 printString
  direction -> #north | #south => #north

  go: p :: Boolean n: n :: Integer items: items :: List(String) other: other :: String | Nil -> Object =>
{body}
    0
"
    )
}

/// `t` starts as `String | Nil`, `send` runs, and a `String` is needed.
fn after(send: &str) -> String {
    format!("    t := self next\n    {send}\n    self need: t")
}

fn assert_clean(body: &str) {
    assert_parses_cleanly(&class(body));
    assert_clean_diags(&type_dnu_diags(&class(body)), body);
}

fn assert_rejected(body: &str) {
    assert_parses_cleanly(&class(body));
    assert_has_diags(&type_dnu_diags(&class(body)), body);
}

#[test]
fn arms_that_cover_and_all_write_leave_no_old_type() {
    for send in [
        r#"p match: [_ :: True -> t := "a"; _ -> t := "b"]"#,
        r#"p match: [_ :: True -> t := "a"; _ :: False -> t := "b"]"#,
        r#"n match: [1 -> t := "a"; x -> t := "b"]"#,
        r#"other match: [nil -> t := "a"; s :: String -> t := s]"#,
        r#"self direction match: [#north -> t := "a"; #south -> t := "b"]"#,
        r#"self direction matchExhaustive: [#north -> t := "a"; #south -> t := "b"]"#,
        r#"self fetch match: [Result ok: v -> t := v; Result error: _ -> t := "b"]"#,
        r#"self fetch match: [Result ok: v :: String -> t := v; Result error: _ -> t := "b"]"#,
        r#"items match: [#() -> t := "a"; #(h | _) -> t := h]"#,
        r#"items match: [#() -> t := "a"; #(_) -> t := "b"; #(_, _ | _) -> t := "c"]"#,
        r#"n match: [1 when: [p] -> t := "a"; _ -> t := "b"]"#,
        r#"p match: [_ :: True -> p ifTrue: [t := "a"] ifFalse: [t := "b"]; _ -> t := "c"]"#,
    ] {
        assert_clean(&after(send));
    }
    assert_clean(
        "    t := nil\n    p match: [_ :: True -> t := \"a\"; _ -> t := \"b\"]\n    self need: t",
    );
}

#[test]
fn an_arm_that_never_comes_back_leaves_nothing() {
    assert_clean(&after(r#"p match: [_ :: True -> t := "a"; _ -> ^1]"#));
    assert_clean(&after(
        r#"p match: [_ :: True -> t := "a"; _ -> self error: "no"]"#,
    ));
}

/// The arm that doesn't write the local proves it isn't `nil`.
#[test]
fn an_arm_that_keeps_the_local_keeps_what_the_pattern_proves() {
    assert_clean(&after(r#"t match: [nil -> t := "a"; _ -> 0]"#));
    assert_clean(&after(r#"t match: [_ :: String -> 0; _ -> t := "a"]"#));
}

#[test]
fn arms_that_may_not_match_keep_the_old_type() {
    for send in [
        r#"n match: [1 -> t := "a"; 2 -> t := "b"]"#,
        r#"p match: [_ :: True -> t := "a"]"#,
        r#"self direction match: [#north -> t := "a"]"#,
        "other match: [s :: String -> t := s]",
        r#"items match: [#() -> t := "a"; #(_) -> t := "b"]"#,
        r#"items match: [#() -> t := "a"; #("x" | _) -> t := "b"]"#,
        // The last guard may fail.
        r#"n match: [1 -> t := "a"; _ when: [p] -> t := "b"]"#,
        r#"p match: [_ :: True -> t := "a"; _ :: False when: [p] -> t := "b"]"#,
        r#"items match: [#() -> t := "a"; #(_ | _) when: [p] -> t := "b"]"#,
    ] {
        assert_rejected(&after(send));
    }
}

#[test]
fn an_arm_that_comes_back_without_a_write_keeps_the_old_type() {
    for send in [
        r#"p match: [_ :: True -> t := "a"; _ -> 1]"#,
        r#"p match: [_ :: True -> t := "a"; _ -> t := self next]"#,
        r#"p match: [_ :: True -> t := "a"; _ -> p ifTrue: [t := "b"]]"#,
        r#"p match: [_ :: True -> t := "a"; _ -> items do: [:e | t := e]]"#,
        r#"p match: [_ :: True -> t := "a"; _ -> p ifTrue: [^1]]"#,
        // `t` is what the first arm rules out, or not tested at all.
        r#"t match: [nil -> 0; _ -> t := "a"]"#,
        r#"other match: [nil -> t := "a"; _ -> 0]"#,
        // The second arm's `t` is its own variable.
        r#"n match: [1 -> t := "a"; t -> t + 1]"#,
        r#"other match: [nil -> t := "a"; t :: String -> t size]"#,
    ] {
        assert_rejected(&after(send));
    }
}

/// `t` is exactly `nil`, so the way around the block can't be taken.
#[test]
fn a_test_of_an_exact_nil_has_one_way_through() {
    for send in [
        r#"t ifNil: [t := "a"]"#,
        r#"t isNil ifTrue: [t := "a"]"#,
        r#"t notNil ifFalse: [t := "a"]"#,
        r#"t =:= nil ifTrue: [t := "a"]"#,
        r#"t =/= nil ifFalse: [t := "a"]"#,
        r#"(t isNil or: [p]) ifTrue: [t := "a"]"#,
        r#"t isNil ifTrue: [t := "a"] ifFalse: [p]"#,
        r#"t match: [nil -> t := "a"; _ -> 0]"#,
    ] {
        assert_clean(&format!("    t := nil\n    {send}\n    self need: t"));
    }
    assert_clean(
        "    t := nil\n    u := nil\n    c := t isNil\n    c ifTrue: [u := \"a\"]\n    self need: u",
    );
    assert_clean("    t := nil\n    u := nil\n    t ifNil: [u := \"a\"]\n    self need: u");
}

#[test]
fn the_other_answer_of_an_exact_nil_test_keeps_nil() {
    for send in [
        r#"t ifNotNil: [:v | t := "a"]"#,
        r#"t notNil ifTrue: [t := "a"]"#,
        r#"t isNil ifFalse: [t := "a"]"#,
        r#"(t isNil and: [p]) ifTrue: [t := "a"]"#,
        r#"p ifTrue: [t := "a"]"#,
        "items do: [:e | t ifNil: [p ifTrue: [t := e]]]",
        "c := t isNil\n    c ifFalse: [t := \"a\"]",
        // A block assigns the tested local, so `c` proves nothing of it.
        "c := t isNil\n    c ifTrue: [t := \"a\"]",
    ] {
        assert_rejected(&format!("    t := nil\n    {send}\n    self need: t"));
    }
}
