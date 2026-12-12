// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-5339: a read of a `late` field may raise, so it is a racing operand.
//!
//! `last_racing_operand` treated every field read as stable: it reads a `State`
//! version, so no sibling can change what it answers. A `late` field read also
//! raises `uninitialized_state_error` while its slot is unassigned (ADR 0124
//! §3). Two of them in one list cell stayed in place, erlc evaluated the tail
//! first, and `#(self.a, self.b)` with both unassigned raised for `b` instead
//! of `a`. beamtalk-watcher's `Watcher>>configureRegistry` (an actor send whose
//! argument list held two `late` reads) failed the debug verifier with
//! `RacingOperands`. The runtime value is pinned by
//! `stdlib/test/late_field_operand_order_test.bt`; the generated grid is
//! `late_field_operand_order_corpus.rs`.

use super::{codegen_named, verifier_report};

/// The reduced beamtalk-watcher shape plus the plain list literal.
pub(super) const SRC: &str = "typed Actor subclass: LateOps
  late state: first :: Integer
  late state: second :: Integer
  state: count :: Integer = 0

  listOfBoth -> List => #(self.first, self.second)

  sendOfBoth: s :: Object => s pair: self.first with: self.second

  pair: a :: Object with: b :: Object -> Object => a

  selfSendOfBoth => self pair: self.first with: self.second

  eagerAndLate -> List => #(self.count, self.first)
";

#[test]
fn two_late_reads_in_one_operand_list_pass_the_check() {
    assert_eq!(verifier_report(SRC, None), None);
}

/// BT-5352: a `late` read the method assigned earlier on every path cannot
/// raise, so it is stable again: no `_ListLit` temp. Unassigned and
/// maybe-assigned reads keep it.
const ASSIGNED_SRC: &str = "typed Actor subclass: LateAssigned
  late state: first :: Integer
  late state: second :: Integer
  state: count :: Integer = 0
  state: other :: Object = 0

  assignedBoth -> List =>
    self.first := 1
    self.second := 2
    #(self.first, self.second)

  assignedFirstOnly -> List =>
    (self.count > 0) ifTrue: [self.first := 1. self.second := 2]
    #(self.first, self.second)

  onlyFirstAssigned -> List =>
    self.first := 1
    #(self.first, self.second)

  clearedBeforeRead -> List =>
    self.first := 1
    self.second := 2
    self clearField: #first
    #(self.first, self.second)

  clearedByBinarySelfSend -> List =>
    self.first := 1
    self.second := 2
    self + 1
    #(self.first, self.second)

  + other => self clearField: #first

  clearedByOtherBinary -> List =>
    self.first := 1
    self.second := 2
    self.other + 1
    #(self.first, self.second)

  clearedByInterpolation -> List =>
    self.first := 1
    self.second := 2
    x := \"{self.other}\"
    #(self.first, self.second)

  operandsReadBeforeTheSend -> List =>
    self.first := 1
    self.second := 2
    #(self.first + self.second, self.second)

  assignedFromParam: p :: Object -> List =>
    self.first := p
    self.second := 2
    #(self.first, self.second)

  clearedBySelfSend -> List =>
    self.first := 1
    self.second := 2
    self stop
    #(self.first, self.second)

  stop => self clearField: #first

  escapedBlock =>
    self.first := 1
    [self.first]

  readBeforeAssign -> List =>
    r := #(self.first, self.second)
    self.first := 1
    self.second := 2
    r
";

/// Source text of `selector`'s dispatch clause (up to the next selector's;
/// nested `true`/`false` case clauses do not end it).
fn function_text<'a>(code: &'a str, selector: &str) -> &'a str {
    let start = code
        .find(&format!("'{selector}'> when"))
        .unwrap_or_else(|| panic!("no function for {selector}:\n{code}"));
    let rest = &code[start..];
    let mut from = selector.len() + 2;
    while let Some(i) = rest[from..].find("'> when 'true' ->") {
        let at = from + i;
        let head = &rest[..at];
        if !(head.ends_with("<'true") || head.ends_with("<'false")) {
            return &rest[..at];
        }
        from = at + 1;
    }
    rest
}

/// Only `first` is assigned: its read is bare, `second` stays guarded and is
/// the sole racing operand, so `first` is neither hoisted nor guarded.
#[test]
fn a_partially_assigned_pair_guards_only_the_unassigned_read() {
    let code = codegen_named(ASSIGNED_SRC, "late_assigned");
    let f = function_text(&code, "onlyFirstAssigned");
    assert!(f.contains("'maps':'get'('first'"), "{f}");
    assert!(f.contains("'maps':'find'('second'"), "{f}");
    assert!(!f.contains("'maps':'find'('first'"), "{f}");
}

#[test]
fn maybe_assigned_and_unassigned_late_reads_keep_the_temp() {
    let code = codegen_named(ASSIGNED_SRC, "late_assigned");
    for sel in [
        "assignedFirstOnly",
        "readBeforeAssign",
        "clearedBeforeRead",
        "clearedBySelfSend",
        "clearedByBinarySelfSend",
        "clearedByOtherBinary",
        "clearedByInterpolation",
    ] {
        let f = function_text(&code, sel);
        assert!(
            f.contains("_Tmp@") || f.contains("_ListLit@"),
            "{sel} must keep the temp:\n{f}"
        );
    }
}

/// BT-5352: a slot can be un-assigned (`clearField:`, also through a
/// self-send), and a block can escape and read the live cell later, so none of
/// those reads loses its guard.
#[test]
fn unassignable_slots_and_escaped_blocks_keep_the_guard() {
    let code = codegen_named(ASSIGNED_SRC, "late_assigned");
    for sel in [
        "clearedBeforeRead",
        "clearedBySelfSend",
        "clearedByBinarySelfSend",
        "clearedByOtherBinary",
        "clearedByInterpolation",
    ] {
        let f = function_text(&code, sel);
        assert!(f.contains("'maps':'find'('first'"), "{sel}:\n{f}");
    }
    let f = function_text(&code, "escapedBlock");
    assert!(!f.contains("'maps':'get'('first'"), "escapedBlock:\n{f}");
}

/// The atomic operands of a statement's only send are read before it runs, so
/// `self.first + self.second` over assigned fields stays bare.
#[test]
fn atomic_operands_of_a_single_send_stay_stable() {
    let code = codegen_named(ASSIGNED_SRC, "late_assigned");
    let f = function_text(&code, "operandsReadBeforeTheSend");
    assert!(!f.contains("'maps':'find'('first'"), "{f}");
}

/// Presence, not value, is assignment (ADR 0124 §2): assigning a parameter
/// that may be `nil` still makes the slot present, so the reads stay bare.
#[test]
fn an_assignment_of_any_value_makes_the_slot_present() {
    let code = codegen_named(ASSIGNED_SRC, "late_assigned");
    let f = function_text(&code, "assignedFromParam:");
    assert!(
        !f.contains("'maps':'find'('first'"),
        "assignedFromParam:\n{f}"
    );
}
