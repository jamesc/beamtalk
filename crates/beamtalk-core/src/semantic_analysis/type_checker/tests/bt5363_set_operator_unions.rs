// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-5363 / BT-5364: follow-ups to BT-5360's `\` / `&` call-site checks.
//!
//! - BT-5363: a `\` or `&` member of a union parameter (`(Symbol \ #north) |
//!   Nil`) was judged by the name rules, which read the member as an unknown
//!   class and accepted any argument. Covers arguments, annotated locals and
//!   state slots, aliases inside the union, and `Dynamic` (BT-5345).
//! - BT-5364: a protocol alias operand of an `&` (`Animal & Noisy`, `type
//!   Noisy = Barker`) was not recognised as a protocol, so its conformance
//!   check was skipped.

use super::common::*;

const DEMO: &str = r#"
Protocol define: Barker
  bark -> String

Object subclass: Animal
  speak -> String => "x"
Animal subclass: Dog
  bark -> String => "woof"
Animal subclass: Cat

type Noisy = Barker
type NoisyPet = Animal & Noisy
type NotNorth = Symbol \ #north
type MaybeNotNorth = NotNorth | Nil
type Ord = Comparable
type MaybeBarker = Barker | Nil

Object subclass: Sink
  optNotNorth: _d :: (Symbol \ #north) | Nil -> Integer => 1
  optBoth: _n :: (Integer & Comparable) | Nil -> Integer => 1
  optAlias: _d :: MaybeNotNorth -> Integer => 1
  optInner: _d :: NotNorth | Nil -> Integer => 1
  noisy: _a :: Animal & Noisy -> Integer => 1
  noisyAlias: _a :: NoisyPet -> Integer => 1
  optNoisy: _a :: (Animal & Noisy) | Nil -> Integer => 1
  ordOrNil: _n :: Integer & (Ord | Nil) -> Integer => 1
  intOrStrCmp: _x :: (Integer | String) & Comparable -> Integer => 1
  notNorthOrMeta: _x :: (Symbol \ #north) | Barker class -> Integer => 1
  dogOrCatBarker: _x :: (Dog | Cat) & Barker -> Integer => 1
  animalMaybeBarker: _x :: Animal & (Barker | Nil) -> Integer => 1
  animalAliasMaybeBarker: _x :: Animal & MaybeBarker -> Integer => 1
  dogOrShapeBarker: _x :: (Dog | #{#a => Integer}) & Barker -> Integer => 1
  notNorthOrBarker: _x :: (Symbol \ #north) | Barker -> Integer => 1
"#;

fn diags_for(body: &str) -> Vec<String> {
    let source = format!("{DEMO}\nObject subclass: H\n{body}\n");
    analyse_diags(&source)
        .iter()
        .map(|d| d.message.to_string())
        .collect()
}

/// The argument-mismatch and conformance warnings for the sends in `body`.
fn arg_problems(body: &str) -> Vec<String> {
    diags_for(body)
        .into_iter()
        .filter(|m| m.starts_with("Argument 1 of") || m.contains("does not conform to protocol"))
        .collect()
}

fn assert_rejected(body: &str, expected_fragment: &str) {
    let msgs = arg_problems(body);
    assert!(
        msgs.iter().any(|m| m.contains(expected_fragment)),
        "expected a problem containing {expected_fragment:?} for:\n{body}\ngot: {msgs:?}"
    );
}

fn assert_accepted(body: &str) {
    let msgs = arg_problems(body);
    assert!(
        msgs.is_empty(),
        "expected no problem for:\n{body}\ngot: {msgs:?}"
    );
}

// --- BT-5363: `\` / `&` inside a union parameter ----------------------------

#[test]
fn union_with_difference_member_rejects_the_excluded_literal() {
    assert_rejected(
        "  go -> Integer => Sink new optNotNorth: #north",
        "got #north",
    );
}

#[test]
fn union_with_difference_member_accepts_other_symbols_and_nil() {
    assert_accepted("  go -> Integer => Sink new optNotNorth: #south");
    assert_accepted("  go -> Integer => Sink new optNotNorth: nil");
    assert_accepted("  go: s :: Symbol \\ #north -> Integer => Sink new optNotNorth: s");
    assert_accepted("  go: s :: #south | Nil -> Integer => Sink new optNotNorth: s");
}

#[test]
fn union_with_difference_member_rejects_a_plain_symbol_and_a_string() {
    assert_rejected(
        "  go: s :: Symbol -> Integer => Sink new optNotNorth: s",
        "got Symbol",
    );
    assert_rejected(
        "  go -> Integer => Sink new optNotNorth: \"north\"",
        "got String",
    );
}

#[test]
fn union_value_with_the_excluded_member_is_flagged() {
    assert_rejected(
        "  go: s :: #north | Nil -> Integer => Sink new optNotNorth: s",
        "got #north | Nil",
    );
}

#[test]
fn union_with_intersection_member_rejects_a_string() {
    assert_rejected(
        "  go -> Integer => Sink new optBoth: \"seven\"",
        "got String",
    );
}

#[test]
fn union_with_intersection_member_accepts_an_integer_and_nil() {
    assert_accepted("  go -> Integer => Sink new optBoth: 3");
    assert_accepted("  go -> Integer => Sink new optBoth: nil");
}

#[test]
fn alias_union_with_difference_member_is_enforced() {
    // An alias to the union, and an alias as a member of the union.
    for sel in ["optAlias:", "optInner:"] {
        assert_rejected(
            &format!("  go -> Integer => Sink new {sel} #north"),
            "got #north",
        );
        assert_accepted(&format!("  go -> Integer => Sink new {sel} #south"));
        assert_accepted(&format!("  go -> Integer => Sink new {sel} nil"));
    }
}

#[test]
fn dynamic_argument_to_a_set_operator_union_is_accepted() {
    assert_accepted("  go: v -> Integer => Sink new optNotNorth: v");
    assert_accepted("  go: v -> Integer => Sink new optBoth: v");
}

#[test]
fn dynamic_argument_to_a_set_operator_union_hits_the_typed_class_lint() {
    for send in ["optNotNorth: v", "optBoth: v"] {
        let source = format!("{DEMO}\ntyped Object subclass: H\n  go: v => Sink new {send}\n");
        let diags = analyse_diags(&source);
        assert!(
            diags
                .iter()
                .any(|d| d.message.contains("inferred as Dynamic in typed class")),
            "{send}: {diags:?}"
        );
        assert!(
            !diags.iter().any(|d| d.message.starts_with("Argument 1 of")),
            "{send}: {diags:?}"
        );
    }
}

fn type_mismatches(source: &str) -> Vec<String> {
    analyse_diags(source)
        .iter()
        .map(|d| d.message.to_string())
        .filter(|m| m.starts_with("Type mismatch"))
        .collect()
}

#[test]
fn union_local_with_difference_member_is_enforced() {
    for (rhs, rejected) in [
        ("#north", true),
        ("#south", false),
        ("nil", false),
        ("\"x\"", true),
    ] {
        let source = format!(
            "Object subclass: H\n  go -> Integer =>\n    _w :: (Symbol \\ #north) | Nil := {rhs}\n    1\n"
        );
        let msgs = type_mismatches(&source);
        assert_eq!(msgs.len(), usize::from(rejected), "{rhs}: {msgs:?}");
    }
}

#[test]
fn union_local_with_intersection_member_is_enforced() {
    for (rhs, rejected) in [("\"seven\"", true), ("3", false), ("nil", false)] {
        let source = format!(
            "Object subclass: H\n  go -> Integer =>\n    _w :: (Integer & Comparable) | Nil := {rhs}\n    1\n"
        );
        let msgs = type_mismatches(&source);
        assert_eq!(msgs.len(), usize::from(rejected), "{rhs}: {msgs:?}");
    }
}

#[test]
fn union_state_slot_with_difference_member_is_enforced() {
    let source = "Actor subclass: Heading\n  state: heading :: (Symbol \\ #north) | Nil = nil\n  east =>\n    self.heading := #east\n    1\n  north =>\n    self.heading := #north\n    1\n";
    let msgs: Vec<_> = analyse_diags(source)
        .iter()
        .map(|d| d.message.to_string())
        .filter(|m| m.starts_with("Type mismatch"))
        .collect();
    assert_eq!(msgs.len(), 1, "only `#north` is rejected: {msgs:?}");
    assert!(msgs[0].contains("got #north"), "{msgs:?}");
}

// --- BT-5364: protocol alias inside `&` -------------------------------------

#[test]
fn protocol_alias_inside_intersection_is_checked() {
    assert_rejected(
        "  go -> Integer => Sink new noisy: Cat new",
        "Cat does not conform to protocol Barker",
    );
    assert_accepted("  go -> Integer => Sink new noisy: Dog new");
}

#[test]
fn protocol_alias_inside_an_aliased_intersection_is_checked() {
    assert_rejected(
        "  go -> Integer => Sink new noisyAlias: Cat new",
        "Cat does not conform to protocol Barker",
    );
    assert_accepted("  go -> Integer => Sink new noisyAlias: Dog new");
}

// --- nested combinations ----------------------------------------------------

#[test]
fn protocol_alias_inside_an_intersection_inside_a_union_is_checked() {
    assert_rejected("  go -> Integer => Sink new optNoisy: Cat new", "Cat");
    assert_rejected("  go -> Integer => Sink new optNoisy: \"x\"", "got String");
    assert_accepted("  go -> Integer => Sink new optNoisy: Dog new");
    assert_accepted("  go -> Integer => Sink new optNoisy: nil");
    assert_accepted("  go: v -> Integer => Sink new optNoisy: v");
}

#[test]
fn alias_inside_a_union_inside_an_intersection_is_checked() {
    // `Integer & (Ord | Nil)`, `type Ord = Comparable`: an Integer is both.
    assert_accepted("  go -> Integer => Sink new ordOrNil: 3");
    assert_rejected("  go -> Integer => Sink new ordOrNil: \"x\"", "got String");
    assert_accepted("  go: v -> Integer => Sink new ordOrNil: v");
}

#[test]
fn protocol_member_beside_a_difference_member_is_judged_structurally() {
    assert_accepted("  go -> Integer => Sink new notNorthOrBarker: Dog new");
    assert_accepted("  go -> Integer => Sink new notNorthOrBarker: #south");
    assert_rejected(
        "  go -> Integer => Sink new notNorthOrBarker: Cat new",
        "got Cat",
    );
    assert_rejected(
        "  go -> Integer => Sink new notNorthOrBarker: #north",
        "got #north",
    );
}

#[test]
fn alias_cycle_through_a_union_terminates() {
    // `type Loop = Loop | Nil` is a reported error; checking a send against
    // it must still terminate.
    let source = "type Loop = Loop | Nil\nObject subclass: S\n  take: _x :: (Symbol \\ #a) | Loop -> Integer => 1\n  go -> Integer => self take: #b\n";
    let _ = analyse_diags(source);
}

#[test]
fn union_inside_an_intersection_is_enforced() {
    // `(Integer | String) & Comparable` distributes to
    // `(Integer & Comparable) | (String & Comparable)`.
    assert_accepted("  go -> Integer => Sink new intOrStrCmp: 3");
    assert_accepted("  go -> Integer => Sink new intOrStrCmp: \"s\"");
    assert_rejected("  go -> Integer => Sink new intOrStrCmp: 3.5", "got Float");
    assert_rejected(
        "  go -> Integer => Sink new intOrStrCmp: #(1, 2)",
        "got List",
    );
    assert_accepted("  go: v -> Integer => Sink new intOrStrCmp: v");
}

#[test]
fn class_object_member_does_not_accept_an_instance() {
    assert_rejected(
        "  go -> Integer => Sink new notNorthOrMeta: #north",
        "got #north",
    );
    assert_accepted("  go -> Integer => Sink new notNorthOrMeta: #south");
}

#[test]
fn distributed_intersection_reports_the_protocol_half_once() {
    // `(Dog | Cat) & Barker` distributes to a union, so the argument check
    // judges the protocol half, and the conformance pass stays out of it.
    assert_eq!(
        arg_problems("  go -> Integer => Sink new dogOrCatBarker: Cat new").len(),
        1,
        "{:?}",
        arg_problems("  go -> Integer => Sink new dogOrCatBarker: Cat new")
    );
    assert_rejected(
        "  go -> Integer => Sink new dogOrCatBarker: Cat new",
        "got Cat",
    );
    assert_accepted("  go -> Integer => Sink new dogOrCatBarker: Dog new");
}

#[test]
fn protocol_inside_a_union_operand_of_an_intersection_is_checked() {
    // `Animal & (Barker | Nil)` is `Animal & Barker` once distributed.
    for sel in ["animalMaybeBarker:", "animalAliasMaybeBarker:"] {
        assert_rejected(
            &format!("  go -> Integer => Sink new {sel} Cat new"),
            "got Cat",
        );
        assert_accepted(&format!("  go -> Integer => Sink new {sel} Dog new"));
        assert_accepted(&format!("  go: v -> Integer => Sink new {sel} v"));
    }
}

#[test]
fn class_object_argument_to_a_set_operator_union_is_judged() {
    assert_rejected(
        "  go -> Integer => Sink new optNotNorth: Integer",
        "got Integer class",
    );
    assert_accepted("  go -> Integer => Sink new notNorthOrMeta: Dog");
    assert_rejected(
        "  go -> Integer => Sink new notNorthOrMeta: Cat",
        "got Cat class",
    );
}

#[test]
fn union_local_and_slot_share_the_narrowing_escape_hatch() {
    let local = "Object subclass: H\n  go: o :: Object -> Integer =>\n    _w :: (Symbol \\ #north) | Nil := o\n    1\n";
    assert!(
        type_mismatches(local).is_empty(),
        "{:?}",
        type_mismatches(local)
    );
    let slot = "Actor subclass: S\n  state: h :: (Symbol \\ #north) | Nil = nil\n  put: o :: Object =>\n    self.h := o\n    1\n";
    // A plain `Symbol` may be `#north`: no escape hatch, as for a non-union
    // `Symbol \ #north` (BT-5360), whether or not the value is nilable.
    for value in ["Symbol", "Symbol | Nil"] {
        let local = format!(
            "Object subclass: H\n  go: s :: {value} -> Integer =>\n    _w :: (Symbol \\ #north) | Nil := s\n    1\n"
        );
        assert_eq!(
            type_mismatches(&local).len(),
            1,
            "{value}: {:?}",
            type_mismatches(&local)
        );
        let slot = format!(
            "Actor subclass: S\n  state: h :: (Symbol \\ #north) | Nil = nil\n  put: s :: {value} =>\n    self.h := s\n    1\n"
        );
        assert_eq!(
            type_mismatches(&slot).len(),
            1,
            "{value}: {:?}",
            type_mismatches(&slot)
        );
    }
    assert!(
        type_mismatches(slot).is_empty(),
        "{:?}",
        type_mismatches(slot)
    );
}

#[test]
fn branching_alias_cycles_stay_linear() {
    // Each self-reference would re-expand the alias on every branch without
    // a visited path (3^16 / 4^16 expansions).
    let source = "type Tee = Tee | Tee | Tee | Nil\ntype Ay = Ay & Ay & Ay & Ay\nObject subclass: S\n  take: _x :: (Symbol \\ #a) | Tee -> Integer => 1\n  both: _x :: Ay -> Integer => 1\n  go -> Integer =>\n    self take: #b\n    self both: 3\n";
    let _ = analyse_diags(source);
}

#[test]
fn distributed_intersection_with_a_shape_still_checks_the_protocol() {
    // The argument check leaves a shape to the shape rules, so the
    // conformance pass keeps the protocol operand.
    assert_eq!(
        arg_problems("  go -> Integer => Sink new dogOrShapeBarker: Cat new"),
        vec!["Cat does not conform to protocol Barker".to_string()]
    );
}

/// The argument-mismatch and conformance diagnostics for a send to a
/// `Box(T)` receiver bound to a shape, whose `take:` is declared `param`.
fn shape_bound_receiver_problems(param: &str) -> Vec<String> {
    let source = format!(
        "{DEMO}\nObject subclass: Box(T)\n  take: _x :: {param} -> Integer => 1\nObject subclass: H\n  go: b :: Box(#{{#a => Integer}}) -> Integer => b take: Cat new\n"
    );
    analyse_diags(&source)
        .iter()
        .map(|d| d.message.to_string())
        .filter(|m| m.contains("take:") || m.contains("does not conform to protocol"))
        .collect()
}

#[test]
fn distributed_intersection_with_a_shape_type_argument_still_checks_the_protocol() {
    // `T` is bound to a shape, so the argument check defers to the shape
    // rules and the conformance pass keeps `Barker`: reported once.
    assert_eq!(
        shape_bound_receiver_problems("(T | Dog) & Barker"),
        vec!["Cat does not conform to protocol Barker".to_string()]
    );
    // A parameter that does not mention `T` is judged by the argument check
    // alone, so the conformance pass stays out: reported once.
    let msgs = shape_bound_receiver_problems("(Dog | Cat) & Barker");
    assert_eq!(msgs.len(), 1, "{msgs:?}");
    assert!(msgs[0].contains("got Cat"), "{msgs:?}");
}
