// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-6660: `Integer>>max:`/`min:` were typed `Number`, and `Block>>repeat`
//! was typed `Nil`.

use super::common::*;
use crate::semantic_analysis::type_checker::InferredType;

/// Wraps `body` as the body of a method declared `-> ret`.
fn method(ret: &str, body: &str) -> String {
    format!(
        "typed Object subclass: Repro\n  class go: i :: Integer f: f :: Float n: n :: Number d: d :: Dynamic -> {ret} =>\n{body}\n"
    )
}

/// (declared return, body) rows the checker must accept.
const CLEAN: &[(&str, &str)] = &[
    ("Integer", "    3 max: 5"),
    ("Integer", "    3 min: 5"),
    ("Integer", "    i max: i"),
    ("Integer", "    (i max: 5) bitAnd: 1"),
    ("Float", "    f min: 2.5"),
    ("Integer | Float", "    i max: f"),
    ("Integer | Float", "    f min: i"),
    ("Number", "    i max: n"),
    ("Number", "    n min: i"),
    ("Number", "    i max: d"),
    // `repeat` only leaves by `^` or an exception.
    ("Integer", "    [i > 0 ifTrue: [^i]] repeat"),
    ("Integer", "    [^1] repeat"),
    ("Integer", "    [true] whileTrue: [^1]"),
    ("Integer", "    [false] whileFalse: [^1]"),
    // A stored block reaches `Block>>repeat` itself.
    ("Integer", "    b := [^1]\n    b repeat"),
];

/// Rows that must still be rejected.
const REJECTED: &[(&str, &str)] = &[
    // A mixed send is not an `Integer`, nor a `Float`.
    ("Integer", "    3 max: 2.5"),
    ("Float", "    3 max: 2.5"),
    ("Integer", "    i min: f"),
    ("Integer", "    i max: n"),
    // Only a constant condition loops for ever.
    ("Integer", "    [i > 0] whileTrue: [^1]"),
    ("Integer", "    [false] whileTrue: [^1]"),
    // The `Number` parameter check is kept.
    ("Number", "    3 max: \"a\""),
];

#[test]
fn min_max_and_repeat_accepted() {
    for (ret, body) in CLEAN {
        assert_clean_diags(
            &diags_parse_ok_with_expect(&method(ret, body)),
            &format!("{ret}: {body}"),
        );
    }
}

#[test]
fn mixed_min_max_and_bad_argument_rejected() {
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
