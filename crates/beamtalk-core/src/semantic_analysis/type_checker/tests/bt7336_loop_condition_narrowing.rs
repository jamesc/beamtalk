// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-7336: the condition of `whileTrue:` / `whileFalse:` narrows the start
//! of the body also for a variable the loop writes. The facts are applied to
//! the loop-head join (BT-5298: the type before the loop joined with what a
//! run leaves), so a later run's value is tested too; a write in the body
//! ends the narrowing from there on, and after the loop the opposite of the
//! condition holds.

use super::common::*;

fn class(body: &str) -> String {
    format!(
        r"
typed Actor subclass: Repro
  state: f :: Integer | Nil = nil

  need: n :: Integer -> Integer => n
  needNil: n :: Nil -> Nil => n
  needText: s :: String -> String => s
  next -> Integer | Nil => nil
  any -> Object => nil
  mixed -> Integer | String | Nil => nil
  fetch -> Result(Integer, Error) => Result ok: 1
  reset -> Nil => self.f := nil

  go: x :: Integer | Nil p: p :: Boolean items: items :: List(Integer) -> Object =>
{body}
    0
"
    )
}

fn assert_clean(body: &str) {
    assert_clean_diags(&type_dnu_diags(&class(body)), body);
}

fn assert_rejected(body: &str) {
    assert_has_diags(&type_dnu_diags(&class(body)), body);
}

// ---- The body starts with what the condition says -------------------------

#[test]
fn the_read_until_nil_loop() {
    assert_clean("    m := self next\n    [m notNil] whileTrue: [self need: m. m := self next]");
    assert_clean("    m := self next\n    [m isNil] whileFalse: [self need: m. m := self next]");
}

#[test]
fn every_form_the_conditionals_know() {
    for cond in [
        "m =/= nil",
        "nil =/= m",
        "m isNil not",
        "m notNil and: [p]",
        "p and: [m notNil]",
        "(p and: [m notNil]) and: [p]",
        "m isKindOf: Integer",
        "m class =:= Integer",
        "(m isNil or: [p]) not",
    ] {
        assert_clean(&format!(
            "    m := self mixed\n    m := self next\n    [{cond}] whileTrue: [self need: m. m := self next]"
        ));
    }
    for cond in ["m isNil", "m =:= nil", "m isNil or: [p]", "m notNil not"] {
        assert_clean(&format!(
            "    m := self next\n    [{cond}] whileFalse: [self need: m. m := self next]"
        ));
    }
}

#[test]
fn a_condition_that_proves_nothing_narrows_nothing() {
    for cond in ["m isNil", "p", "m notNil or: [p]", "m notNil. p"] {
        assert_rejected(&format!(
            "    m := self next\n    [{cond}] whileTrue: [self need: m. m := self next]"
        ));
    }
    assert_rejected(
        "    m := self next\n    [m notNil] whileFalse: [self need: m. m := self next]",
    );
    assert_rejected(
        "    m := self next\n    [m isNil and: [p]] whileFalse: [self need: m. m := self next]",
    );
}

/// The facts are about the value of *each* run, not only of the first.
#[test]
fn a_later_runs_value_is_part_of_the_type() {
    // `m` is `Integer` before the loop and `Integer | String | Nil` after a run.
    assert_rejected("    m := 1\n    [m notNil] whileTrue: [self need: m. m := self mixed]");
    assert_clean(
        "    m := 1\n    [m isKindOf: Integer] whileTrue: [self need: m. m := self mixed]",
    );
    // `prev` holds what `m` was one run earlier.
    assert_rejected(
        "    m := self next\n    prev := 1\n    [m notNil] whileTrue: [self need: prev. m := self next. prev := m]",
    );
    assert_clean(
        "    m := self next\n    prev := 1\n    [m notNil] whileTrue: [self need: prev. prev := m. m := self next]",
    );
}

// ---- A write in the body ends it ------------------------------------------

#[test]
fn a_write_in_the_body_ends_the_narrowing() {
    for write in [
        "m := self next",
        "p ifTrue: [m := self next]",
        "items do: [:e | m := self next]",
        "[p] whileTrue: [m := self next]",
        "{m, _} := {nil, 1}",
        "[m := self next] value",
        "[m := self next] on: Error do: [:e | nil]",
        "p ifTrue: [m := nil] ifFalse: [m := 1]",
        "p match: [true -> m := nil; _ -> 1]",
        "p match: [true -> [m := nil] value; _ -> 1]",
        "self need: (p match: [true -> (m := self next) isNil; _ -> 1])",
    ] {
        assert_rejected(&format!(
            "    m := self next\n    [m notNil] whileTrue: [{write}. self need: m]"
        ));
    }
}

#[test]
fn a_nested_block_that_runs_again_sees_its_own_write() {
    assert_rejected(
        "    m := self next\n    [m notNil] whileTrue: [items do: [:e | self need: m. m := self next]]",
    );
    assert_rejected(
        "    m := self next\n    [m notNil] whileTrue: [[p] whileTrue: [self need: m. m := self next]]",
    );
}

#[test]
fn leaving_the_body_keeps_the_narrowing_before_it() {
    assert_clean(
        "    m := self next\n    [m notNil] whileTrue: [p ifTrue: [m := nil. ^0]. self need: m. m := self next]",
    );
    assert_clean(
        "    m := self next\n    [m notNil] whileTrue: [p ifTrue: [self error: \"x\"]. self need: m. m := self next]",
    );
}

// ---- Statements and assignments in the condition --------------------------

#[test]
fn a_condition_block_with_several_statements() {
    assert_clean("    m := nil\n    [m := self next. m notNil] whileTrue: [self need: m]");
    assert_clean(
        "    m := nil\n    [m := self next. m notNil] whileTrue: [self need: m. m := nil]",
    );
}

#[test]
fn an_assignment_inside_the_test() {
    assert_clean("    m := nil\n    [(m := self next) notNil] whileTrue: [self need: m]");
    assert_clean("    m := nil\n    [(m := self next) isNil] whileFalse: [self need: m]");
    assert_clean("    m := nil\n    [(m := self next) =/= nil] whileTrue: [self need: m]");
    assert_clean(
        "    m := nil\n    [(m := self mixed) isKindOf: Integer] whileTrue: [self need: m]",
    );
    assert_clean(
        "    m := nil\n    [(m := self next) notNil and: [p]] whileTrue: [self need: m. m := nil]",
    );
    assert_rejected(
        "    m := nil\n    [(m := self next) notNil] whileTrue: [m := self next. self need: m]",
    );
    assert_rejected("    m := nil\n    [(m := self next) isNil] whileTrue: [self need: m]");
    // The write after the test decides.
    assert_rejected(
        "    m := nil\n    [m notNil and: [(m := self next) isNil]] whileTrue: [self need: m]",
    );
}

/// The same reader serves the conditionals.
#[test]
fn an_assignment_inside_the_test_of_a_conditional() {
    assert_clean("    m := nil\n    (m := self next) notNil ifTrue: [self need: m]");
    assert_clean("    m := nil\n    (m := self next) isNil ifTrue: [^0]\n    self need: m");
    assert_rejected("    m := nil\n    (m := self next) notNil ifFalse: [self need: m]");
}

// ---- Nested loops ---------------------------------------------------------

#[test]
fn nested_loops() {
    assert_clean(
        "    m := self next\n    [m notNil] whileTrue: [\n      k := self next\n      [k notNil] whileTrue: [self need: m. self need: k. k := self next]\n      self need: m\n      m := self next]",
    );
    // The inner loop writes the outer loop's variable.
    assert_rejected(
        "    m := self next\n    k := self next\n    [m notNil] whileTrue: [\n      [k notNil] whileTrue: [m := k. k := self next. m := self next]\n      self need: m]",
    );
}

/// What an inner loop leaves reaches the outer loop's head narrowed.
#[test]
fn a_narrowed_value_kept_over_an_outer_loop() {
    assert_clean(
        "    last := 0\n    m := self next\n    [p] whileTrue: [\n      self need: last\n      [m notNil] whileTrue: [last := m. m := self next]\n      m := self next]",
    );
}

/// The condition block reads what the body left, narrowed as there.
#[test]
fn the_condition_sees_the_narrowed_value_of_the_body() {
    assert_clean(
        "    last := 0\n    m := self next\n    [self need: last. m notNil] whileTrue: [last := m. m := self next]",
    );
}

// ---- After the loop -------------------------------------------------------

#[test]
fn after_the_loop_the_opposite_holds() {
    assert_clean("    m := self next\n    [m isNil] whileTrue: [m := self next]\n    self need: m");
    assert_clean(
        "    m := self next\n    [m notNil] whileFalse: [m := self next]\n    self need: m",
    );
    assert_clean(
        "    m := self next\n    [m notNil] whileTrue: [m := self next]\n    self needNil: m",
    );
    assert_clean("    m := nil\n    [(m := self next) isNil] whileTrue: [p]\n    self need: m");
    // A `^` or an error leaves the method, not only the loop.
    assert_clean(
        "    m := self next\n    [m isNil] whileTrue: [p ifTrue: [^0]. p ifFalse: [self error: \"x\"]. m := self next]\n    self need: m",
    );
}

#[test]
fn after_the_loop_only_what_its_end_proves() {
    // Either side may have ended it.
    assert_rejected(
        "    m := self next\n    [m isNil and: [p]] whileTrue: [m := self next]\n    self need: m",
    );
    assert_rejected(
        "    m := self next\n    [m notNil] whileTrue: [m := self next]\n    self need: m",
    );
    assert_rejected("    m := self next\n    [p] whileTrue: [m := self next]\n    self need: m");
    // A later write.
    assert_rejected(
        "    m := self next\n    [m isNil] whileTrue: [m := self next]\n    m := self next\n    self need: m",
    );
    // The loop did not run to its end: an `on:do:` around it, or a branch.
    assert_rejected(
        "    [[x isNil] whileTrue: [self next]] on: Error do: [:e | nil]\n    self need: x",
    );
    assert_rejected("    p ifTrue: [[x isNil] whileTrue: [self next]]\n    self need: x");
    // Another message runs the condition block again.
    assert_rejected(
        "    m := self next\n    [m := self next. m isNil] whileTrue: [p]; value\n    self need: m",
    );
}

// ---- Slots of self --------------------------------------------------------

#[test]
fn a_slot_is_narrowed_until_it_may_change() {
    assert_clean("    [self.f notNil] whileTrue: [self need: self.f. self.f := self next]");
    assert_clean("    [(self.f := self next) notNil] whileTrue: [self need: self.f]");
    for change in [
        "self.f := self next",
        "self reset",
        "p ifTrue: [self.f := nil]",
        "p ifTrue: [self reset]",
        "items do: [:e | self.f := nil]",
        "[p] whileTrue: [self.f := nil]",
        "p match: [true -> self.f := nil; _ -> 1]",
        "p match: [true -> [self.f := nil] value; _ -> 1]",
        "p ifTrue: [items do: [:e | self.f := nil]]",
        "[self.f := nil] value",
        "[self.f := nil] on: Error do: [:e | nil]",
        "p ifTrue: [1] ifFalse: [self.f := nil]",
        "p and: [self.f := nil. p]",
    ] {
        assert_rejected(&format!(
            "    [self.f notNil] whileTrue: [{change}. self need: self.f]"
        ));
        assert_rejected(&format!(
            "    self.f notNil ifTrue: [{change}. self need: self.f]"
        ));
    }
}

#[test]
fn a_slot_written_by_a_block_that_runs_again() {
    // A body that ends in `^` never hands its write to a next pass.
    assert_clean(
        "    self.f isNil ifTrue: [^0]\n    [self need: self.f. p] whileTrue: [self.f := nil. ^0]",
    );
    assert_rejected(
        "    self.f isNil ifTrue: [^0]\n    [self need: self.f. p] whileTrue: [self.f := nil]",
    );
    assert_rejected(
        "    [self.f notNil] whileTrue: [items do: [:e | self need: self.f. self.f := nil]]",
    );
    assert_rejected(
        "    self.f notNil ifTrue: [[p] whileTrue: [self need: self.f. self.f := nil]]",
    );
}

/// A nested block that ends in `^` leaves the method, so what it writes is
/// seen neither by a later run nor by the code after it.
#[test]
fn a_write_in_a_block_that_leaves_the_method() {
    for leave in [
        "p ifTrue: [self.f := nil. ^0]",
        "p match: [true -> [self.f := nil. ^0] value; _ -> 1]",
        // A raise after the write restores the slot.
        "[p ifTrue: [self.f := nil. ^0]] on: Error do: [:e | nil]",
    ] {
        assert_clean(&format!(
            "    self.f isNil ifTrue: [^0]\n    items do: [:e | {leave}. self need: self.f]"
        ));
        assert_clean(&format!(
            "    self.f isNil ifTrue: [^0]\n    items do: [:e | {leave}]\n    self need: self.f"
        ));
    }
    // The `^` belongs to another block than the write, or may not run.
    for stay in [
        "p ifTrue: [self.f := nil. p ifTrue: [^0]]",
        "p ifTrue: [self.f := nil]. p ifTrue: [^0]",
    ] {
        assert_rejected(&format!(
            "    self.f isNil ifTrue: [^0]\n    items do: [:e | {stay}. self need: self.f]"
        ));
        assert_rejected(&format!(
            "    self.f isNil ifTrue: [^0]\n    items do: [:e | {stay}]\n    self need: self.f"
        ));
    }
}

/// An `ensure:` cleanup runs while a `^` leaves the method, so it does see
/// what the protected block wrote before it.
#[test]
fn a_cleanup_sees_a_write_before_the_return() {
    for protected in [
        "self.f := nil. ^0",
        "p ifTrue: [self.f := nil. ^0]",
        "items do: [:e | p ifTrue: [self.f := nil. ^0]]",
        "self.f := nil",
        "self reset. ^0",
        "p ifTrue: [self reset. ^0]",
    ] {
        assert_rejected(&format!(
            "    self.f isNil ifTrue: [^0]\n    [{protected}] ensure: [self need: self.f]"
        ));
    }
    assert_clean("    self.f isNil ifTrue: [^0]\n    [p] ensure: [self need: self.f]");
    assert_clean("    [p] ensure: [self.f isNil ifFalse: [self need: self.f]]");
}

#[test]
fn a_slot_after_the_loop() {
    assert_clean("    [self.f isNil] whileTrue: [self.f := self next]\n    self need: self.f");
    assert_clean("    [self.f isNil] whileTrue: [self reset]\n    self need: self.f");
    assert_rejected(
        "    [self.f isNil and: [self reset. p]] whileFalse: [p]\n    self need: self.f",
    );
    assert_rejected(
        "    [self.f isNil] whileTrue: [self.f := self next]\n    self reset\n    self need: self.f",
    );
}

/// `Result` tests: the error variant holds in the body until the write.
#[test]
fn a_result_test_in_the_condition() {
    assert_clean(
        "    r := self fetch\n    [r isError] whileTrue: [r := self fetch]\n    self need: (r valueOr: 1)",
    );
}

/// A `match:` arm's direct write reaches the code after the `match:`, also
/// outside a loop; a variable of the arm's own pattern does not.
#[test]
fn a_write_in_a_match_arm_reaches_the_code_after_it() {
    assert_rejected("    m := 1\n    p match: [true -> m := nil; _ -> 1]\n    self need: m");
    assert_clean("    m := 1\n    p match: [true -> ^nil; _ -> 1]\n    self need: m");
    // The same type again, but no longer the value that was tested.
    assert_rejected(
        "    m := self next\n    c := m notNil\n    p match: [true -> m := self next; _ -> 1]\n    c ifTrue: [self need: m]",
    );
    assert_clean("    m := 1\n    self next match: [nil -> 1; m -> m := \"s\"]\n    self need: m");
}
