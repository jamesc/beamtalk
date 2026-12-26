// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-7113: after an arm of a `match:` without a guard, whose tuple pattern
//! matches by one element alone, the arms after it see that element without
//! what the arm matched: `{e, path}` after `{e, nil}` binds no `Nil`. An arm
//! with a guard, or with two elements that decide, narrows nothing.

use super::bt7111_package_protocol_conformance::{
    assert_marked_lines, diags_beside, diags_with_natives, natives,
};
use super::common::*;

/// The messages about `t match: [arms]` for `t :: scrutinee`.
fn messages(scrutinee: &str, arms: &str) -> Vec<String> {
    type_messages(&format!(
        "typed Object subclass: ZzMatch\n  \
         class run: t :: {scrutinee} -> Integer =>\n    t match: [\n      {arms}\n    ]\n\n  \
         class str: s :: String -> Integer => 1\n  \
         class sym: s :: Symbol -> Integer => 1\n  \
         class int: i :: Integer -> Integer => i\n  \
         class err: s :: #error -> Integer => 1\n  \
         class pair: t :: Tuple(Symbol, String) -> Integer => 1\n"
    ))
}

fn assert_silent(scrutinee: &str, arms: &str) {
    let found = messages(scrutinee, arms);
    assert!(found.is_empty(), "`{scrutinee}`, `{arms}`: {found:?}");
}

/// Exactly one message, which ends in `got`.
fn assert_got(scrutinee: &str, arms: &str, got: &str) {
    let found = messages(scrutinee, arms);
    assert!(
        matches!(found.as_slice(), [one] if one.ends_with(&format!("got {got}"))),
        "`{scrutinee}`, `{arms}`: {found:?}"
    );
}

const PAIR: &str = "Tuple(Symbol, String | Nil)";

#[test]
fn nil_is_taken_off_the_element() {
    assert_silent(PAIR, "{e, nil} -> 0; {e, path} -> self str: path");
    assert_silent(PAIR, "{_, nil} -> 0; {_, path} -> self str: path");
    // The scrutinee is the same tuple.
    assert_silent(PAIR, "{_, nil} -> 0; _ -> self pair: t");
    // Only the arms after it know: the arm before still sees `Nil`.
    assert_got(
        PAIR,
        "{e, path} when: [e =:= #a] -> self str: path; {_, nil} -> 0; {_, p} -> self str: p",
        "String | Nil",
    );
}

#[test]
fn what_is_left_is_still_checked() {
    assert_got(PAIR, "{_, nil} -> 0; {_, path} -> self int: path", "String");
    assert_got(PAIR, "{_, nil} -> 0; {e, _} -> self str: e", "Symbol");
}

#[test]
fn a_symbol_is_taken_off_the_element() {
    let status = "Tuple(#ok | #error, Integer)";
    assert_silent(status, "{#ok, n} -> n; {e, _} -> self err: e");
    assert_got(status, "{#error, n} -> n; {e, _} -> self err: e", "#ok");
}

#[test]
fn a_boolean_is_taken_off_the_element() {
    let flag = "Tuple(Integer | Boolean, Symbol)";
    assert_silent(
        flag,
        "{_ :: True, _} -> 1; {_ :: False, _} -> 0; {n, _} -> self int: n",
    );
    assert_got(
        flag,
        "{_ :: True, _} -> 1; {n, _} -> self str: n",
        "Integer | False",
    );
}

#[test]
fn a_guarded_arm_narrows_nothing() {
    assert_got(
        PAIR,
        "{e, nil} when: [e =:= #a] -> 0; {_, path} -> self str: path",
        "String | Nil",
    );
}

#[test]
fn an_arm_with_two_deciding_elements_narrows_nothing() {
    // `{#b, nil}` gets past the first arm.
    assert_got(
        PAIR,
        "{#a, nil} -> 0; {_, path} -> self str: path",
        "String | Nil",
    );
    assert_got(
        "Tuple(Integer, String | Nil)",
        "{1, nil} -> 0; {_, path} -> self str: path",
        "String | Nil",
    );
    // Nor does it for the element that is no longer the only one.
    assert_got(
        "Tuple(#ok | #error, String | Nil)",
        "{#ok, nil} -> 0; {e, _} -> self err: e",
        "#ok | #error",
    );
}

#[test]
fn an_element_its_type_already_decides_does_not_count() {
    let tagged = "Tuple(#ok, String | Nil)";
    assert_silent(tagged, "{#ok, nil} -> 0; {#ok, path} -> self str: path");
}

#[test]
fn a_covered_member_of_a_union_of_tuples_is_gone() {
    let either = "Tuple(#ok, Integer) | Tuple(#error, String)";
    assert_silent(
        either,
        "{#ok, n :: Integer} -> n; {_, why} -> self str: why",
    );
    assert_got(
        either,
        "{#ok, 1} -> 1; {_, why} -> self str: why",
        "Integer | String",
    );
}

#[test]
fn a_pattern_of_another_length_narrows_nothing() {
    assert_got(
        "Tuple(Symbol, String | Nil) | Tuple(Symbol, Integer, Nil)",
        "{_, _, nil} -> 0; {_, 1, _} -> 0; _ -> self str: t",
        "Tuple(Symbol, String | Nil)",
    );
}

#[test]
fn a_nested_tuple_is_narrowed_the_same_way() {
    let nested = "Tuple(Symbol, Tuple(Integer, String | Nil))";
    assert_silent(
        nested,
        "{_, {_, nil}} -> 0; {_, {_, path}} -> self str: path",
    );
    assert_got(
        nested,
        "{_, {1, nil}} -> 0; {_, {_, path}} -> self str: path",
        "String | Nil",
    );
}

#[test]
fn a_recursive_alias_element_is_narrowed_and_keeps_its_name() {
    let after = |arm: &str| {
        super::common::messages(&format!(
            "type Tree = Nil | Integer | List(Tree)\n\n\
             typed Object subclass: ZzMatch\n  \
             class run: t :: Tuple(Tree, Integer) -> Integer =>\n    \
             t match: [{arm} -> 0; {{rest, _}} -> self str: rest]\n\n  \
             class str: _s :: String -> Integer => 1\n"
        ))
    };
    let found = after("{nil, _}");
    assert!(
        matches!(found.as_slice(), [one] if one.ends_with("got Integer | List(Tree)")),
        "{found:?}"
    );
    let found = after("{_, 1}");
    assert!(
        matches!(found.as_slice(), [one] if one.contains("got Tree")),
        "{found:?}"
    );
}

#[test]
fn what_is_left_of_a_class_is_judged_in_a_union() {
    assert_got(
        "Tuple(Symbol | Integer, Integer)",
        "{#a, _} -> 0; {e, _} -> self str: e",
        "Symbol \\ #a | Integer",
    );
    assert_got(
        "Tuple(Symbol | Integer, Integer)",
        "{#a, _} -> 0; {e, _} -> self sym: e",
        "Symbol \\ #a | Integer",
    );
}

#[test]
fn an_arm_after_a_full_match_is_still_checked() {
    assert_got(
        PAIR,
        "{_, _} -> 0; {_, path} -> self int: path",
        "String | Nil",
    );
}

/// A `Symbol` slot may be passed where symbol literals are declared (D13). It
/// still may once an arm took a symbol off it, unless none of the declared
/// ones is left.
#[test]
fn a_symbol_slot_narrowed_by_an_arm_still_fits_symbol_literals() {
    let source = "typed Object subclass: User\n  \
           route: t :: Tuple(#b | #c, Integer) -> Integer => 1\n  \
           only: t :: Tuple(#a, Integer) -> Integer => 1\n  \
           plain: p :: Tuple(Symbol, Integer) -> Integer => self route: p\n  \
           run: p :: Tuple(Symbol, Integer) -> Integer =>\n    \
             p match: [{#a, _} -> 0; _ -> self route: p]\n  \
           part: p :: Tuple(Symbol, Integer) -> Integer =>\n    \
             p match: [{#b, _} -> 0; _ -> self route: p]\n  \
           none: p :: Tuple(Symbol, Integer) -> Integer =>\n    \
             p match: [{#a, _} -> 0; _ -> self only: p] // reported\n";
    assert_marked_lines(source, &diags_beside(&[], source, false));
}

/// What an arm leaves of a `Symbol` is a symbol still: it is reported wherever
/// a plain `Symbol` is, and nowhere else.
#[test]
fn what_is_left_of_a_symbol_is_checked_in_every_position() {
    let stub = "declare native: my_native\n  \
                  str: s :: String -> Integer\n  \
                  sym: s :: Symbol | Nil -> Integer\n";
    let engine = "Protocol define: Engine\n  start: n :: Integer -> Integer\n";
    let shown = "Protocol define: Shown\n  printString -> String\n";
    let source = |arm: &str| {
        format!(
            "typed Actor subclass: User\n  \
               state: text :: String = \"\"\n  \
               state: sym :: Symbol = #x\n  \
               str: s :: String -> Integer => 1\n  \
               sym: s :: Symbol -> Integer => 1\n  \
               some: s :: Symbol | Nil -> Integer => 1\n  \
               object: s :: Object -> Integer => 1\n  \
               engine: s :: Engine -> Integer => 1\n  \
               shown: s :: Shown -> Integer => 1\n  \
               a: t :: Tuple(Symbol, Integer) -> Integer =>\n    \
                 t match: [{arm}{{e, _}} -> self str: e] // reported\n  \
               b: t :: Tuple(Symbol, Integer) -> Integer =>\n    \
                 t match: [{arm}{{e, _}} -> self engine: e] // reported\n  \
               c: t :: Tuple(Symbol, Integer) -> Integer =>\n    \
                 t match: [{arm}{{e, _}} -> Erlang my_native str: e] // reported\n  \
               d: t :: Tuple(Symbol, Integer) -> Integer =>\n    \
                 t match: [{arm}{{e, _}} -> [self.text := e. 1] value] // reported\n  \
               e: t :: Tuple(Symbol, Integer) -> Integer =>\n    \
                 t match: [{arm}{{e, _}} -> [x :: String := e. 1] value] // reported\n  \
               f: t :: Tuple(Symbol, Integer) -> String =>\n    \
                 t match: [{arm}{{e, _}} -> ^e] // reported\n    \
                 \"\"\n  \
               g: t :: Tuple(Symbol, Integer) -> Integer =>\n    \
                 t match: [{arm}{{e, _}} -> self sym: e]\n  \
               h: t :: Tuple(Symbol, Integer) -> Integer =>\n    \
                 t match: [{arm}{{e, _}} -> self some: e]\n  \
               i: t :: Tuple(Symbol, Integer) -> Integer =>\n    \
                 t match: [{arm}{{e, _}} -> self object: e]\n  \
               j: t :: Tuple(Symbol, Integer) -> Integer =>\n    \
                 t match: [{arm}{{e, _}} -> self shown: e]\n  \
               k: t :: Tuple(Symbol, Integer) -> Integer =>\n    \
                 t match: [{arm}{{e, _}} -> Erlang my_native sym: e]\n  \
               l: t :: Tuple(Symbol, Integer) -> Integer =>\n    \
                 t match: [{arm}{{e, _}} -> [self.sym := e. 1] value]\n  \
               m: t :: Tuple(Symbol, Integer) -> Symbol =>\n    \
                 t match: [{arm}{{e, _}} -> ^e]\n    \
                 #x\n  \
               n: t :: Tuple(Symbol, Integer) -> Integer =>\n    \
                 t match: [{arm}{{e, _}} -> [1 + e. 1] value] // reported\n  \
               o: t :: Tuple(Symbol, Integer) -> Integer =>\n    \
                 t match: [{arm}{{e, _}} -> [1 < e. 1] value] // reported\n  \
               p: t :: Tuple(Symbol, Integer) -> Integer =>\n    \
                 t match: [{arm}{{e, _}} -> [User spawnWith: #{{#text => e}}. 1] value] // reported\n  \
               q: t :: Tuple(Symbol | Integer, Integer) -> String =>\n    \
                 t match: [{arm}{{e, _}} -> ^e] // reported\n    \
                 \"\"\n  \
               r: t :: Tuple(Symbol, Integer) -> Integer =>\n    \
                 t match: [{arm}{{e, _}} -> [\"x\" ++ e. 1] value]\n  \
               s: t :: Tuple(Symbol | Integer, Integer) -> Object =>\n    \
                 t match: [{arm}{{e, _}} -> ^e]\n    \
                 t\n"
        )
    };
    for arm in ["", "{#a, _} -> 0; "] {
        let source = source(arm);
        let diags = diags_with_natives(&[engine, shown], natives(stub), &source, false);
        assert_marked_lines(&source, &diags);
    }
}

/// A field compares a value by its class alone, so what is left of a generic
/// class fits where the class does.
#[test]
fn what_is_left_of_a_generic_class_fits_a_field_as_the_class_does() {
    let source = "typed Actor subclass: User\n  \
           state: xs :: Collection(String) = #()\n  \
           a: c :: Collection(Integer) -> Integer => [self.xs := c. 1] value\n  \
           b: c :: Collection(Integer) -> Integer =>\n    \
             (c isKindOf: List) ifTrue: [0] ifFalse: [self.xs := c. 1]\n  \
           d: c :: Collection(Integer) -> Integer =>\n    \
             (c isKindOf: List) ifTrue: [0] ifFalse: [x :: Integer := c. 1] // reported\n";
    let diags = diags_beside(&[], source, false);
    assert_marked_lines(source, &diags);
    assert!(
        diags.iter().any(|d| d.message.contains("\\ List")),
        "not what is left of a class: {diags:?}"
    );
}

/// A send to a union asks each member. What is left of a class answers as the
/// class, so the send is reported, and typed, with the arm as without it.
#[test]
fn what_is_left_of_a_class_answers_a_send_to_a_union() {
    for arm in ["", "{#a, _} -> 0; "] {
        let source = format!(
            "typed Object subclass: User\n  \
               int: i :: Integer -> Integer => i\n  \
               str: s :: String -> Integer => 1\n  \
               a: t :: Tuple(Symbol | Integer, Integer) -> Object =>\n    \
                 t match: [{arm}{{e, _}} -> e + 1]\n  \
               b: t :: Tuple(Symbol | Integer, Integer) -> Integer =>\n    \
                 t match: [{arm}{{e, _}} -> self int: e printString] // reported\n  \
               c: t :: Tuple(Symbol | Integer, Integer) -> Integer =>\n    \
                 t match: [{arm}{{e, _}} -> self str: e printString]\n"
        );
        assert_marked_lines(&source, &diags_beside(&[], &source, false));
        assert_eq!(
            type_dnu_messages(&source),
            [
                "Symbol does not understand '+' (in union Symbol | Integer)",
                "Argument 1 of 'int:' on User expects Integer, got String",
            ],
            "`{arm}`"
        );
    }
}

/// What a method without a declared return type answers, a type parameter's
/// binding and a block's parameter keep what is left of a class, as they keep
/// the class.
#[test]
fn what_is_left_of_a_class_is_inferred_as_the_class_is() {
    for ty in ["Symbol", "Symbol \\ #a"] {
        let source = format!(
            "Object subclass: User\n  \
               str: s :: String -> Integer => 1\n  \
               pick: s :: {ty} => s\n  \
               first: a :: A second: b :: A -> A => a\n  \
               a: s :: {ty} => self str: (self pick: s) // reported\n  \
               b: s :: {ty} with: any => self str: (self first: s second: any) // reported\n  \
               c: s :: {ty} with: any => self str: (self first: any second: s) // reported\n"
        );
        assert_marked_lines(&source, &diags_beside(&[], &source, false));
    }
    for guard in ["", "(c isKindOf: Set) ifTrue: [^0]. "] {
        let source = format!(
            "typed Value subclass: Holder(E)\n  \
               field: items :: Collection(E)\n  \
               class of: c :: Collection(E) -> Self => self new: #{{#items => c}}\n  \
               one -> E => self error: \"x\"\n\n\
             typed Object subclass: User\n  \
               str: s :: String -> Integer => 1\n  \
               firstOf: c :: Collection(A) -> A => self error: \"x\"\n  \
               a: c :: Collection(Integer) | Integer -> Integer =>\n    \
                 {guard}c do: [:each | self str: each]. // reported\n    \
                 0\n  \
               b: c :: Collection(Integer) -> Integer =>\n    \
                 {guard}self str: (self firstOf: c) // reported\n  \
               d: c :: Collection(Integer) -> Integer =>\n    \
                 {guard}self str: (Holder of: c) one // reported\n"
        );
        assert_marked_lines(&source, &diags_beside(&[], &source, false));
    }
}

/// An ordering guard that can never order its operands is reported for what is
/// left of a class too, beside the operand of the wrong kind.
#[test]
fn what_is_left_of_a_class_is_judged_in_an_ordering_guard() {
    for arm in ["", "{#a, _} -> 0; "] {
        let found = messages(
            "Tuple(Symbol, Integer)",
            &format!("{arm}{{e, _}} when: [e < 1] -> 1; _ -> 2"),
        );
        assert_eq!(found.len(), 2, "`{arm}`: {found:?}");
    }
}

/// A list literal's tail must be a list, and neither what is left of a
/// `Symbol`, a single symbol nor a map shape is one.
#[test]
fn what_is_left_of_a_class_is_judged_as_the_tail_of_a_list() {
    for arm in ["", "{#a, _} -> 0; "] {
        let source = format!(
            "typed Object subclass: User\n  \
               size: l :: List -> Integer => 1\n  \
               a: t :: Tuple(Symbol, Integer) -> Integer =>\n    \
                 t match: [{arm}{{e, _}} -> self size: #(1 | e)] // reported\n  \
               b: e :: #a -> Integer => self size: #(1 | e) // reported\n  \
               c -> Integer => self size: #(1 | #a) // reported\n  \
               d -> Integer => self size: #(1 | #{{\"a\" => 2}}) // reported\n  \
               e -> Integer => self size: #(1 | #{{#a => 2}}) // reported\n  \
               f: m :: #{{#a => Integer}} -> Integer => self size: #(1 | m) // reported\n"
        );
        assert_marked_lines(&source, &diags_beside(&[], &source, false));
    }
}
