// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-6660: `Block>>repeat` and constant-condition loops were typed `Nil`.

use super::common::*;
use crate::semantic_analysis::type_checker::InferredType;

/// Wraps `body` as the body of a method declared `-> ret`.
fn method(ret: &str, body: &str) -> String {
    format!("typed Object subclass: Repro\n  class go: i :: Integer -> {ret} =>\n{body}\n")
}

/// (declared return, body) rows the checker must accept.
const CLEAN: &[(&str, &str)] = &[
    // A loop with no exit but `^` or an exception.
    ("Integer", "    [i > 0 ifTrue: [^i]] repeat"),
    ("Integer", "    [^1] repeat"),
    ("Integer", "    [true] whileTrue: [^1]"),
    ("Integer", "    [false] whileFalse: [^1]"),
    // A stored block reaches `Block>>repeat` itself.
    ("Integer", "    b := [^1]\n    b repeat"),
];

/// Rows that must still be rejected: only a constant condition loops for ever.
const REJECTED: &[(&str, &str)] = &[
    ("Integer", "    [i > 0] whileTrue: [^1]"),
    ("Integer", "    [false] whileTrue: [^1]"),
];

#[test]
fn endless_loops_accepted() {
    for (ret, body) in CLEAN {
        assert_clean_diags(
            &diags_parse_ok_with_expect(&method(ret, body)),
            &format!("{ret}: {body}"),
        );
    }
}

#[test]
fn conditional_loops_rejected() {
    for (ret, body) in REJECTED {
        assert_has_diags(
            &diags_parse_ok_with_expect(&method(ret, body)),
            &format!("{ret}: {body}"),
        );
    }
}

#[test]
fn an_undeclared_method_that_answers_by_return_is_not_never() {
    let source = "typed Object subclass: Repro\n  \
                  class found => [^42] repeat\n  \
                  class failed: b :: Boolean =>\n    b ifTrue: [^\"x\"]\n    self error: \"no\"\n  \
                  class forever => [1 + 1] repeat\n";
    let (types, _) = return_types_and_diags(source);
    let of = |selector: &str| types.get(&("Repro".into(), selector.into(), true)).cloned();
    assert_eq!(of("found"), Some(InferredType::known("Integer")));
    assert_eq!(of("failed:"), Some(InferredType::known("String")));
    assert_eq!(of("forever"), Some(InferredType::Never));
}
