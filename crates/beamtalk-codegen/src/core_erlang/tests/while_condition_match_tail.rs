// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-5959 review: a carried `whileTrue:` condition whose tail is a stateful `match:` compiles.
//!
//! `control_flow_has_mutations` holds for a `match:` whose arms write a field, so the loop
//! lowers the tail as a `{Value, StateAcc}` pair; but `lower_expression` answers a `match:`
//! as a plain `Lowered::Value` (the generic `Expression::Match` arm, BT-5960). A tail that asked
//! `generate_carrier_expression` therefore failed with an `Internal` error. This pins the shape
//! until BT-5960 types that arm.

use super::{assert_compiles_through_erlc, codegen};

#[test]
fn a_stateful_match_as_the_while_condition_tail_compiles() {
    let code = codegen(
        "Actor subclass: MatchTail
  state: n = 0
  state: m = 0

  run =>
    [self.n match: [0 -> (self.n := 1); _ -> false]] whileTrue: [self.m := self.m + 1]
    self.m
",
    );
    assert_compiles_through_erlc("test", &code);
}
