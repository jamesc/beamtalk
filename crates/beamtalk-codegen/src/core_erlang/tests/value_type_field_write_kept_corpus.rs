// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-7162: a field that a method of a value-type object (a `TestCase`) writes inside a construct
//! is there afterwards, or the method doesn't compile.
//!
//! A construct (a loop, a fold, a conditional, `on:do:`, an evaluated block) hands the new `Self`
//! on beside its value, and not every place that reads the value reads the `Self`. Until BT-7162
//! such a place dropped it without a word: `self take: (q ifNotNil: [:e | self.m := 7])` left `m`
//! as it was. Every construct of [`CONSTRUCTS`] is put in every place of [`PLACES`]; each program
//! must be refused with one of the field-write errors, or leave the field at 7 when run.

use super::field_assignment_value_position::VT_HEADER;
use super::value_type_fold_family_corpus::run_erlang_probes;
use super::{codegen, compile};
use crate::core_erlang::fault::{self, Fault};
use crate::core_erlang::selector_mangler::method_fn_name;

/// Expressions that set `self.m` to 7, whatever their value is. `xs` is `#(1, 2)`.
const CONSTRUCTS: &[&str] = &[
    "self.m := 7",
    "[self.m := 7. 3] value",
    "[:a | self.m := a. 3] value: 7",
    "xs isEmpty ifFalse: [self.m := 7. 3]",
    "xs isEmpty ifTrue: [2] ifFalse: [self.m := 7. 3]",
    "xs isEmpty or: [self.m := 7. true]",
    "xs notNil and: [self.m := 7. true]",
    "nil ifNil: [self.m := 7. 3]",
    "xs ifNotNil: [:e | self.m := 7. 3]",
    "xs ifNil: [2] ifNotNil: [:e | self.m := 7. 3]",
    "nil ifNotNil: [:e | 2] ifNil: [self.m := 7. 3]",
    "(xs ifNotNil: [:e | self.m := 7. 3]) ifNotNil: [:e | 6]",
    "xs size timesRepeat: [self.m := 7]",
    "5 to: 7 do: [:i | self.m := i]",
    "[self.m < 7] whileTrue: [self.m := self.m + 1]",
    "[self.m := self.m + 1. self.m < 7] whileTrue",
    "xs do: [:e | self.m := 7]",
    "xs collect: [:e | self.m := 7. e]",
    "xs select: [:e | self.m := 7. true]",
    "xs inject: 0 into: [:a :e | self.m := 7. e]",
    "xs detect: [:e | self.m := 7. true]",
    "xs detect: [:e | e > 5] ifNone: [self.m := 7. 3]",
    "[self.m := 7. 3] on: Error do: [:e | 4]",
    "[self.m := 7. 3] ensure: [4]",
    "[3] ensure: [self.m := 7]",
    // With a write to a local, which puts the construct on its other lowering.
    "[t := 1. self.m := 7. 3] value",
    "xs isEmpty ifFalse: [t := 1. self.m := 7. 3]",
    "xs isEmpty ifTrue: [t := 1. 2] ifFalse: [self.m := 7. 3]",
    "xs notNil and: [t := 1. self.m := 7. true]",
    "nil ifNil: [t := 1. self.m := 7. 3]",
    "xs ifNotNil: [:e | t := 1. self.m := 7. 3]",
    "xs size timesRepeat: [t := 1. self.m := 7]",
    "xs do: [:e | t := e. self.m := 7]",
    "xs collect: [:e | t := e. self.m := 7. e]",
    "xs inject: 0 into: [:a :e | t := e. self.m := 7. e]",
    "xs detect: [:e | t := e. false] ifNone: [self.m := 7. 3]",
    "xs detect: [:e | t := e. self.m := 7. false] ifNone: [3]",
    "xs detect: [:e | e > 5] ifNone: [t := 1. self.m := 7. 3]",
    "1 match: [1 -> [t := 1. self.m := 7. 3] value; _ -> 0]",
    "[t := 1. self.m := 7. 3] on: Error do: [:e | 4]",
    "[t := 1. 3] ensure: [self.m := 7]",
    // The other list operations.
    "xs reject: [:e | self.m := 7. true]",
    "xs flatMap: [:e | self.m := 7. #(e)]",
    "xs takeWhile: [:e | self.m := 7. true]",
    "xs dropWhile: [:e | self.m := 7. true]",
    "xs partition: [:e | self.m := 7. true]",
    "xs anySatisfy: [:e | self.m := 7. true]",
    "xs allSatisfy: [:e | self.m := 7. true]",
    "xs count: [:e | self.m := 7. true]",
    "xs detectIndex: [:e | self.m := 7. true]",
    "xs eachWithIndex: [:e :i | self.m := 7]",
    "xs do: [:e | self.m := 7] separatedBy: [3]",
    "xs do: [:e | e] separatedBy: [self.m := 7]",
    "1 to: 5 by: 2 do: [:i | self.m := 7]",
    "xs reject: [:e | t := 1. self.m := 7. true]",
    "xs flatMap: [:e | t := 1. self.m := 7. #(e)]",
    "xs takeWhile: [:e | t := 1. self.m := 7. true]",
    "xs dropWhile: [:e | t := 1. self.m := 7. true]",
    "xs partition: [:e | t := 1. self.m := 7. true]",
    "xs anySatisfy: [:e | t := 1. self.m := 7. true]",
    "xs allSatisfy: [:e | t := 1. self.m := 7. true]",
    "xs count: [:e | t := 1. self.m := 7. true]",
    "xs detectIndex: [:e | t := 1. self.m := 7. true]",
    "xs eachWithIndex: [:e :i | t := 1. self.m := 7]",
    "xs do: [:e | t := 1. self.m := 7] separatedBy: [3]",
    "xs do: [:e | t := 1. e] separatedBy: [self.m := 7]",
    "xs do: [:e | e] separatedBy: [t := 1. self.m := 7]",
    "1 to: 5 by: 2 do: [:i | t := 1. self.m := 7]",
];

/// Statements that evaluate `C` once.
const PLACES: &[&str] = &[
    "C",
    "r := C. r",
    "self.n := C",
    "self take: (C)",
    "(C) isNil",
    "#(1, (C))",
    "\"a{(C)}\"",
    "{a, b} := {1, (C)}. a",
    "[C] value",
    "[C. 5] value",
    "[r := C. r] value",
    "[self take: (C)] value",
    "[:a | a] value: (C)",
    "(C) isNil ifTrue: [1] ifFalse: [2]",
    "(self take: (C)) ifNil: [1]",
    "nil ifNil: [C]",
    "nil ifNil: [C. 5]",
    "xs isEmpty ifFalse: [C. 5]",
    "1 timesRepeat: [C]",
    "#(1) do: [:i | C]",
    "#(1) collect: [:i | C. i]",
    "1 match: [1 -> (C); _ -> 0]",
    "(C) match: [_ -> 0]",
    "[C. 5] on: Error do: [:e | 6]",
    "[5] ensure: [C]",
    "#(1) detect: [:i | i > 5] ifNone: [C. 5]",
    // A block that isn't written at the call.
    "b := [:a | a]. b value: (C)",
    "b := [:a :c | a]. (b value: (C) value: 2) isNil",
    "b := [:a | a]. b valueWithArguments: #((C))",
    // A destructuring is a statement of an arm like any other.
    "[{a, b} := {1, 2}. C] value",
    "[{a, b} := {1, (C)}. a] value",
    "[{a, b} := {1, (C)}] value",
    "xs isEmpty ifFalse: [{a, b} := {1, 2}. C]",
    "xs isEmpty ifFalse: [{a, b} := {1, (C)}. a]",
    "xs isEmpty ifTrue: [2] ifFalse: [{a, b} := {1, (C)}]",
    "nil ifNil: [{a, b} := {1, 2}. C. b]",
    "xs isEmpty ifFalse: [{t, b} := {1, 2}. C]",
    "xs isEmpty ifFalse: [{a, b} := (w := {1, (C)}). w]",
    "[{a, b} := (w := {1, 2}). C] value",
    // Behind another field write.
    "[self.n := 1. C] value",
    "[:a | self.n := a. C] value: 4",
    "r := [:a | self.n := a. C] value: 4. r",
    "self.n := [:a | self.n := a. C] value: 4",
];

/// The runtime the programs call: `take:` answers its argument.
const STUBS: &[(&str, &str)] = &[
    (
        "beamtalk_collection",
        "-module(beamtalk_collection).\n-export([from_list_like/2]).\n\
         from_list_like(_Receiver, List) -> List.\n",
    ),
    (
        "beamtalk_message_dispatch",
        "-module(beamtalk_message_dispatch).\n-export([send/3]).\n\
         send(_Self, 'take:', [Value]) -> Value;\n\
         send(_Value, displayString, []) -> <<\"shown\">>.\n",
    ),
    (
        "beamtalk_primitive",
        "-module(beamtalk_primitive).\n-export([display_string/1]).\n\
         display_string(Text) -> Text.\n",
    ),
    (
        "beamtalk_class_registry",
        "-module(beamtalk_class_registry).\n-export([class_exists/1]).\n\
         class_exists(_Name) -> true.\n",
    ),
    (
        "bt@stdlib@integer",
        "-module('bt@stdlib@integer').\n-export([dispatch/3]).\n\
         dispatch(displayString, [], _Value) -> <<\"shown\">>.\n",
    ),
];

/// What a refused field write says.
const REFUSALS: &[&str] = &["Cannot assign to field", "Cannot mutate field"];

fn method(name: &str, construct: &str, place: &str) -> String {
    let statement = place.replace('C', construct);
    format!("  {name} =>\n    xs := #(1, 2).\n    t := 0.\n    {statement}.\n    self.m\n")
}

/// Every program that isn't refused, `(name, method)`, and how many are.
fn accepted() -> (Vec<(String, String)>, usize) {
    let (mut programs, mut refused, mut failed) = (Vec::new(), 0, Vec::new());
    for (c, construct) in CONSTRUCTS.iter().enumerate() {
        for (p, place) in PLACES.iter().enumerate() {
            let name = format!("probe{c}x{p}");
            let method = method(&name, construct, place);
            let source = format!("{VT_HEADER}\n{method}");
            // The verifier panics; `erlc` gets the module of all the programs below.
            match std::panic::catch_unwind(|| compile(&source)) {
                Ok(Ok(_)) => programs.push((name, method)),
                Ok(Err(error)) if REFUSALS.iter().any(|r| error.contains(r)) => refused += 1,
                Ok(Err(error)) => failed.push(format!("{error}\n{method}")),
                Err(_) => failed.push(format!("the verifier reports\n{method}")),
            }
        }
    }
    assert!(
        failed.is_empty(),
        "{} fail:\n{}",
        failed.len(),
        failed.join("\n")
    );
    (programs, refused)
}

#[test]
fn a_field_written_in_a_construct_is_kept_or_refused_in_every_place() {
    let (programs, refused) = accepted();
    assert!(
        programs.len() >= 400,
        "only {} programs compile, {refused} are refused",
        programs.len()
    );
    let methods: Vec<&str> = programs.iter().map(|(_, m)| m.as_str()).collect();
    let core = codegen(&format!("{VT_HEADER}\n{}", methods.join("\n")));
    let names: Vec<String> = programs.iter().map(|(name, _)| name.clone()).collect();
    let calls: Vec<(String, String)> = names
        .iter()
        .map(|name| {
            (
                name.clone(),
                format!("test:'{}'(Self)", method_fn_name(name)),
            )
        })
        .collect();
    let setup = "Self = #{m => 0, n => 0}";
    let Some(observed) = run_erlang_probes(&[core.as_str()], STUBS, setup, &calls) else {
        // `run_erlang_probes` already failed (CI) or noted the skip (local).
        return;
    };
    let lost: Vec<String> = programs
        .iter()
        .filter(|(name, _)| observed.get(name).is_none_or(|got| got != "7"))
        .map(|(name, method)| format!("{:?}\n{method}", observed.get(name)))
        .collect();
    assert!(
        lost.is_empty(),
        "{} lose the write:\n{}",
        lost.len(),
        lost.join("\n")
    );
}

/// Without the check these compile again, with the write bound where nothing reads it.
#[test]
fn a_write_nothing_reads_compiles_only_without_the_check() {
    for (construct, place) in [
        ("xs ifNotNil: [:e | self.m := 7. 3]", "self take: (C)"),
        ("nil ifNil: [self.m := 7. 3]", "[C. 5] value"),
        ("xs size timesRepeat: [self.m := 7]", "[r := C. r] value"),
        ("xs isEmpty or: [self.m := 7. true]", "(C) isNil"),
        (
            "xs detect: [:e | e > 5] ifNone: [self.m := 7. 3]",
            "r := C. r",
        ),
        (
            "xs detect: [:e | t := e. false] ifNone: [self.m := 7. 3]",
            "r := C. r",
        ),
    ] {
        let source = format!("{VT_HEADER}\n{}", method("probe", construct, place));
        let error = compile(&source).expect_err(&source);
        assert!(
            error.contains("Cannot assign to field `m`"),
            "{error}\n{source}"
        );
        fault::with(Fault::FieldWriteDroppedWithState, || compile(&source)).expect(&source);
    }
}
