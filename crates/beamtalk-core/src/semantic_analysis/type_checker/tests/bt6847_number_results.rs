// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-6847: the result type of `+ - * / min: max:` follows from both operands.
//! `3 + 2.5` was typed `Integer`, and `3 max: 5` `Number`.

use super::common::*;

/// The type inferred for `body`, over parameters of every operand kind.
fn type_of(body: &str) -> String {
    let src = format!(
        "typed Value subclass: Money
  field: cents :: Integer = 0
  plusFromNumber: n :: Number -> Money => self
  minusFromNumber: n => self

Number subclass: Exact
  max: other :: Number -> String => \"mine\"
  + other :: Number -> Exact => self

typed Object subclass: Repro
  class go: i :: Integer f: f :: Float n: n :: Number d: d :: Dynamic u: u :: Integer | Float w: w :: Integer | Money c: c :: Character e: e :: Exact m: m :: Money o: o :: Float | Nil =>
    {body}
"
    );
    let (module, hierarchy) = parse_and_build(&src);
    let checker = check(&module, &hierarchy);
    let method = &module.classes.last().expect("Repro").class_methods[0];
    let send = &method.body.last().expect("a body").expression;
    checker
        .type_map()
        .get(send.span())
        .map_or_else(|| "none".to_string(), |ty| ty.display_name().to_string())
}

fn assert_types(rows: &[(&str, &str)]) {
    for (body, expected) in rows {
        assert_eq!(type_of(body), *expected, "{body}");
    }
}

#[test]
fn arithmetic_is_widened_by_the_argument() {
    for op in ["+", "-", "*"] {
        for (left, right, expected) in [
            ("3", "5", "Integer"),
            ("i", "i", "Integer"),
            ("i", "c", "Integer"),
            ("c", "c", "Integer"),
            ("3", "2.5", "Float"),
            ("i", "f", "Float"),
            ("f", "i", "Float"),
            ("f", "f", "Float"),
            ("i", "n", "Number"),
            ("n", "i", "Number"),
            ("n", "n", "Number"),
            ("n", "f", "Float"),
            ("f", "n", "Float"),
            ("i", "u", "Integer | Float"),
            ("u", "i", "Integer | Float"),
            ("f", "u", "Float"),
            // Nothing is known of the argument: as declared.
            ("i", "d", "Integer"),
            ("f", "d", "Float"),
            ("n", "d", "Number"),
        ] {
            let body = format!("{left} {op} {right}");
            assert_eq!(type_of(&body), expected, "{body}");
        }
    }
}

#[test]
fn division_is_a_float_as_declared() {
    assert_types(&[
        ("i / i", "Float"),
        ("i / n", "Float"),
        ("n / f", "Float"),
        ("n / i", "Number"),
    ]);
}

#[test]
fn min_and_max_answer_one_of_the_operands() {
    for selector in ["min:", "max:"] {
        for (left, right, expected) in [
            ("3", "5", "Integer"),
            ("i", "i", "Integer"),
            ("c", "c", "Character"),
            ("1.5", "f", "Float"),
            ("3", "2.5", "Integer | Float"),
            ("f", "i", "Float | Integer"),
            ("i", "u", "Integer | Float"),
            ("i", "n", "Number"),
            ("n", "f", "Number"),
            ("i", "d", "Number"),
            ("i", "m", "Number"),
        ] {
            let body = format!("{left} {selector} {right}");
            assert_eq!(type_of(&body), expected, "{body}");
        }
    }
}

#[test]
fn a_nil_member_of_the_argument_adds_no_type() {
    assert_types(&[("i + o", "Float"), ("1.5 max: o", "Float")]);
}

#[test]
fn a_reflected_hook_answers_its_own_type() {
    assert_types(&[
        ("5 + m", "Money"),
        ("n + m", "Money"),
        ("i + w", "Integer | Money"),
        ("u + m", "Money"),
        // A hook with no declared type answers Dynamic.
        ("5 - m", "Dynamic (unannotated return)"),
    ]);
}

#[test]
fn an_override_keeps_its_declared_type() {
    assert_types(&[
        ("e max: i", "String"),
        ("e + f", "Exact"),
        // The rule for the built-in receiver sees only a `Number`.
        ("i + e", "Number"),
    ]);
}

#[test]
fn other_number_messages_keep_their_declared_type() {
    assert_types(&[
        ("i ** 2", "Number"),
        ("i raisedTo: 2", "Number"),
        ("i abs", "Integer"),
        ("f negated", "Float"),
    ]);
}

#[test]
fn the_declared_return_is_checked_against_the_result() {
    let diags = |body: &str| {
        diags_parse_ok_with_expect(&format!(
            "typed Object subclass: TT\n  class a -> Integer => {body}\n"
        ))
    };
    assert_has_diags(&diags("3 + 2.5"), "a Float is not an Integer");
    assert_has_diags(&diags("3 max: 2.5"), "may be a Float");
    assert_has_diags(&diags("3 max: \"a\""), "the parameter check stays");
    assert_clean_diags(&diags("3 max: 5"), "3 max: 5");
    assert_clean_diags(&diags("3 + 5"), "3 + 5");
}
