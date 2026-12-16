// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-6375 rule 5: arrays and unions whose elements are all one token fill
//! their lines; a union that still breaks puts `type X =` alone on its line,
//! then `| member` lines.

use super::super::round_trip::ast_fingerprint;
use super::common::*;

fn formatted(source: &str) -> String {
    format_source(source).expect("source formats")
}

fn assert_round_trips(source: &str) {
    let once = formatted(source);
    assert_eq!(formatted(&once), once, "second pass changed it");
    assert_eq!(
        ast_fingerprint(&parse_source(source)),
        ast_fingerprint(&parse_source(&once)),
        "a different program:\n{once}"
    );
}

const KIND: &str = "type Kind = #does_not_understand | #arity_mismatch | #immutable_value | #runtime_error | #index_out_of_bounds | #empty_collection | #empty_queue | #not_found\n";

#[test]
fn an_atomic_union_that_does_not_fit_fills_under_a_lone_header() {
    assert_eq!(
        formatted(KIND),
        "type Kind =
  | #does_not_understand | #arity_mismatch | #immutable_value | #runtime_error
  | #index_out_of_bounds | #empty_collection | #empty_queue | #not_found
"
    );
    assert_round_trips(KIND);
}

#[test]
fn a_union_that_fits_stays_on_the_alias_line() {
    let src = "type Small = Integer | String\n";
    assert_eq!(formatted(src), src);
}

#[test]
fn a_union_of_compound_members_gets_one_member_per_line() {
    let src = "type Mixed = Result(Integer, String) | Dictionary(String, Integer) | Nil | Result(Integer, Integer) | List(String)\n";
    assert_eq!(
        formatted(src),
        "type Mixed =
  | Result(Integer, String)
  | Dictionary(String, Integer)
  | Nil
  | Result(Integer, Integer)
  | List(String)
"
    );
    assert_round_trips(src);
}

#[test]
fn a_long_array_of_atoms_fills_between_its_brackets() {
    let src = "Object subclass: Foo\n\n  sels -> List(Symbol) =>\n    #(#initialize, #terminate:, #doesNotUnderstand:args:, #printString, #displayString, #inspect, #hash, #handleInfo:, #onLinkedExit:reason:, #asJson, #childSpecs, #strategy, #maxRestarts)\n";
    assert_eq!(
        formatted(src),
        "Object subclass: Foo

  sels -> List(Symbol) =>
    #(
      #initialize, #terminate:, #doesNotUnderstand:args:, #printString, #displayString, #inspect,
      #hash, #handleInfo:, #onLinkedExit:reason:, #asJson, #childSpecs, #strategy, #maxRestarts
    )
"
    );
    assert_round_trips(src);
}

#[test]
fn an_array_that_fits_or_holds_a_compound_element_is_unchanged_in_shape() {
    let short = "Object subclass: Foo\n\n  m => #(1, 2, 3)\n";
    assert_eq!(formatted(short), short);
    // A non-atomic element keeps one element per line.
    let long = format!(
        "Object subclass: Foo\n\n  m =>\n    #({}, a foo)\n",
        (0..40)
            .map(|i| format!("elem{i}"))
            .collect::<Vec<_>>()
            .join(", ")
    );
    let out = formatted(&long);
    assert!(out.contains("\n      elem0,\n      elem1,\n"), "{out}");
}

#[test]
fn a_union_may_lead_with_its_own_bar() {
    let led = "type Kind =\n  | #a\n  | #b\n";
    let plain = "type Kind = #a | #b\n";
    assert_eq!(
        ast_fingerprint(&parse_source(led)),
        ast_fingerprint(&parse_source(plain)),
        "a leading bar is not part of the type"
    );
    assert_eq!(formatted(led), plain);
}
