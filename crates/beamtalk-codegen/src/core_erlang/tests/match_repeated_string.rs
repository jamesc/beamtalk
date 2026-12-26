// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-7135, BT-7110: `match:` arms that may match the same bytes never share a
//! `case`.
//!
//! `limit := 5. cmd match: ["list" when: [limit > 3] -> 7; "list" -> 2; _ -> 3]`
//! answered 2: `reorder_bin_ints` in OTP's `beam_core_to_ssa` sorts clauses that
//! match bytes once their guards have folded to `true`, and clauses for the same
//! string tie.
//!
//! The answers are checked by `match_arm_runs.rs`,
//! `stdlib/test/match_repeated_string_test.bt` and
//! `tests/repl-protocol/cases/match_repeated_string.btscript`.

use super::{assert_compiles_through_erlc, codegen};
use crate::core_erlang::fault::{self, Fault};

/// A class method that matches `s` against `arms`.
fn method(arms: &str) -> String {
    codegen(&format!(
        "Object subclass: Probe\n  class run: s n: n =>\n    s match: [{arms}]\n"
    ))
}

/// How many `case`s the arms of the match are spread over.
fn cases(code: &str) -> usize {
    code.matches("case _Match").count()
}

/// Arms, and how many of them repeat a string of an earlier arm at the same
/// place.
const CASES: &[(&str, usize)] = &[
    (r#""a" -> 1; "b" -> 2; _ -> 3"#, 0),
    (r#""a" when: [n > 3] -> 1; "ab" -> 2; "" -> 4; _ -> 3"#, 0),
    (r#"{"a", "a"} -> 1; {"b", _} -> 2; _ -> 3"#, 0),
    ("#a when: [n > 3] -> 1; #a -> 2; _ -> 3", 0),
    (r#""a" when: [n > 3] -> 1; "a" -> 2; _ -> 3"#, 1),
    (
        r#""a" when: [n > 3] -> 1; "b" -> 0; "a" when: [n > 2] -> 2; "a" -> 4; _ -> 3"#,
        2,
    ),
    (r#"{"a", x} when: [n > 3] -> 1; {"a", y} -> 2; _ -> 3"#, 1),
    (
        r#"#("a", x) when: [n > 3] -> 1; #("b", "a") -> 2; _ -> 3"#,
        0,
    ),
    (r#"#("a", x) when: [n > 3] -> 1; #(_, "a") -> 2; _ -> 3"#, 1),
    (
        r#"#{#k => "a"} when: [n > 3] -> 1; #{#k => "a"} -> 2; _ -> 3"#,
        1,
    ),
    (
        r#"Result ok: "a" when: [n > 3] -> 1; Result ok: "a" -> 2; _ -> 3"#,
        1,
    ),
];

#[test]
fn an_arm_that_repeats_a_string_is_a_case_of_its_own() {
    for (arms, repeated) in CASES {
        let code = method(arms);
        assert_eq!(cases(&code), 1 + *repeated, "{arms}\n{code}");
        assert_compiles_through_erlc("test", &code);
    }
}

/// An arm list without a repeated string compiles to the same code as if there
/// were no such rule.
#[test]
fn only_a_match_with_a_repeated_string_changes() {
    for (arms, repeated) in CASES {
        let fixed = method(arms);
        let before = fault::with(Fault::TyingArmsShareCase, || method(arms));
        assert_eq!(cases(&before), 1, "{arms}\n{before}");
        assert_eq!(fixed == before, *repeated == 0, "{arms}\n{fixed}");
    }
}

#[test]
fn a_large_repeated_string_compiles() {
    let text = "a".repeat(beamtalk_cerl_doc::leaf::LARGE_TEXT_BYTES);
    let code = method(&format!(
        r#""{text}" when: [n > 3] -> 1; "{text}" -> 2; _ -> 3"#
    ));
    assert_eq!(cases(&code), 2, "{code}");
    assert_compiles_through_erlc("test", &code);
}
