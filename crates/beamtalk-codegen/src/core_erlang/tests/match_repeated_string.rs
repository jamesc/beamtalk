// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-7135: a string literal that repeats one of an earlier `match:` arm is
//! compared in the arm's guard, never in its pattern.
//!
//! `limit := 5. cmd match: ["list" when: [limit > 3] -> 7; "list" -> 2; _ -> 3]`
//! answered 2: `reorder_bin_ints` in OTP's `beam_core_to_ssa` sorts clauses that
//! match bytes once their guards have folded to `true`, and clauses for the same
//! string tie.
//!
//! The answers are checked by `stdlib/test/match_repeated_string_test.bt` and
//! `tests/repl-protocol/cases/match_repeated_string.btscript`.

use super::{assert_compiles_through_erlc, codegen};
use crate::core_erlang::fault::{self, Fault};

/// A class method that matches `s` against `arms`.
fn method(arms: &str) -> String {
    codegen(&format!(
        "Object subclass: Probe\n  class run: s n: n =>\n    s match: [{arms}]\n"
    ))
}

/// How many arms compare a string in their guard.
fn guarded_strings(code: &str) -> usize {
    code.matches("call 'erlang':'=:='(_SameText").count()
}

/// Arms, and how many of their strings repeat an earlier arm's.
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
        1,
    ),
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
fn a_repeated_string_is_compared_in_the_guard() {
    for (arms, repeated) in CASES {
        let code = method(arms);
        assert_eq!(guarded_strings(&code), *repeated, "{arms}\n{code}");
        assert_compiles_through_erlc("test", &code);
    }
}

/// Before the fix every string stayed in its pattern. An arm list without a
/// repeated string compiles to the same code either way.
#[test]
fn only_a_match_with_a_repeated_string_changes() {
    for (arms, repeated) in CASES {
        let fixed = method(arms);
        let before = fault::with(Fault::RepeatedStringInPattern, || method(arms));
        assert_eq!(guarded_strings(&before), 0, "{arms}\n{before}");
        assert_eq!(fixed == before, *repeated == 0, "{arms}\n{fixed}");
    }
}

/// A large string is written as a call, which a guard doesn't allow, so the
/// comparison reads it from a variable bound ahead of the `match:`.
#[test]
fn a_large_repeated_string_is_bound_ahead_of_the_match() {
    let text = "a".repeat(beamtalk_cerl_doc::leaf::LARGE_TEXT_BYTES);
    let code = method(&format!(
        r#""{text}" when: [n > 3] -> 1; "{text}" -> 2; _ -> 3"#
    ));
    assert_eq!(guarded_strings(&code), 1, "{code}");
    assert!(code.contains("let _GuardText"), "{code}");
    assert_compiles_through_erlc("test", &code);
}
