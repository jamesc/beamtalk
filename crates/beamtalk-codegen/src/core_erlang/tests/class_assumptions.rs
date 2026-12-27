// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-7120: every fact about another class that compiled code uses without a look-up is in the
//! list that the module gives to the runtime when it loads.

use super::cross_file_abstract::{compile_against, compile_against_unsettled};
use super::{assert_has, assert_lacks};

const SHAPE: &str = "Value subclass: Shape\n  field: side :: Integer = 3\n";

/// The facts that `code` records, as text; empty when it records none.
fn recorded(code: &str) -> &str {
    let call = "call 'beamtalk_class_assumptions':'record'([";
    assert!(code.matches(call).count() <= 1, "{code}");
    code.split_once(call)
        .map_or("", |(_, rest)| rest.split_once("])").expect("a list").0)
}

/// `Caller`, with `method` on its class side, against `other`.
fn caller(method: &str, other: &str, stem: &str) -> String {
    let source = format!("Object subclass: Caller\n  {method}\n");
    compile_against(&source, other, stem).1
}

#[test]
fn a_generated_getter_is_read_in_place() {
    let code = caller("class side: s :: Shape => s side", SHAPE, "shape");
    assert_eq!(recorded(&code), "{'getter', 'Shape', 'side'}");
    assert_has(
        "the read, and the send once a class changed",
        &code,
        &[
            "'bt_class_guard@Shape':'changed'() of <'false'> when 'true' -> case _TTaggedRecv",
            "<~{'side' := _SlotValue",
            "call 'beamtalk_value_shape':'missing_field'('side', ",
            "call 'bt@xf@shape':'dispatch'('side', [], ",
        ],
    );
    let method = code
        .split_once("'class_side:'/2 = fun")
        .and_then(|(_, rest)| rest.split_once("\n\n"))
        .expect("the method")
        .0;
    assert_eq!(
        method.matches(":'changed'()").count(),
        1,
        "a node on which a class changed asks once: {method}"
    );
}

#[test]
fn any_other_method_is_called() {
    for (label, other) in [
        (
            "a written getter",
            "Value subclass: Shape\n  field: side :: Integer = 3\n  side => 4\n",
        ),
        (
            "a method of another name",
            "Value subclass: Shape\n  field: width :: Integer = 3\n  side => self.width\n",
        ),
    ] {
        let code = caller("class side: s :: Shape => s side", other, "shape");
        assert_eq!(recorded(&code), "{'module', 'Shape'}", "{label}");
        assert_lacks(label, &code, &["_SlotValue"]);
        assert_has(label, &code, &["call 'bt@xf@shape':'dispatch'('side', "]);
    }
    let code = caller("class at: s :: Shape => s withSide: 1", SHAPE, "shape");
    assert_eq!(
        recorded(&code),
        "{'module', 'Shape'}",
        "a generated copy method"
    );
}

#[test]
fn a_class_side_send_calls_its_function() {
    let other = "Object subclass: Helper\n  class twice: x => x * 2\n";
    let code = caller("class go => Helper twice: 2", other, "helper");
    assert_eq!(
        recorded(&code),
        "{'class_side', 'Helper', 'twice:', 'bt@xf@helper', 'class_twice:'}"
    );
    assert_has(
        "the class, and the look-up once a class changed",
        &code,
        &[
            "'bt_class_guard@Helper':'changed'() of <'false'> when 'true' -> \
             {'$beamtalk_class', 'Helper'}",
            "call 'persistent_term':'get'('Helper class static calls', ~{}~)",
        ],
    );
}

#[test]
fn class_arms_rely_on_the_superclasses() {
    let code = caller(
        "class kind: x => x match: [_ :: Caller -> 1; _ :: Shape -> 2; _ -> 0]",
        SHAPE,
        "shape",
    );
    assert_eq!(
        recorded(&code),
        "{'chain', 'Shape', 'Value<Object<ProtoObject'}"
    );
}

/// The facts are given before the module is current: in its `-on_load`, after its classes.
#[test]
fn the_facts_are_recorded_on_load() {
    let code = caller("class side: s :: Shape => s side", SHAPE, "shape");
    assert!(
        code.contains("'on_load' = [{'register_class', 0}]"),
        "{code}"
    );
    let on_load = code
        .split_once("'register_class'/0 = fun () ->")
        .expect("an on_load")
        .1;
    let registers = on_load.find("beamtalk_class_builder':'register'");
    let records = on_load.find("'beamtalk_class_assumptions':'record'");
    assert!(registers.is_some() && registers < records, "{on_load}");
}

/// A module that would keep a fact to itself isn't compiled.
#[test]
#[should_panic(expected = "facts that its `-on_load` doesn't record: [Getter")]
fn a_fact_that_is_not_recorded_is_an_error() {
    crate::core_erlang::fault::with(
        crate::core_erlang::fault::Fault::DropRecordedAssumptions,
        || caller("class side: s :: Shape => s side", SHAPE, "shape"),
    );
}

/// Nothing tells the runtime what such code relies on, so it looks everything up.
#[test]
fn code_without_a_class_relies_on_nothing() {
    let code = super::codegen_named("Object subclass: Lone\n  go => 1\n", "lone");
    assert_eq!(recorded(&code), "");
    let tokens = beamtalk_core::source_analysis::lex_with_eof("Integer parse: \"1\"");
    let (module, _) = beamtalk_core::source_analysis::parse(tokens);
    let code = crate::core_erlang::generate_module(
        &module,
        crate::core_erlang::CodegenOptions::new("script"),
    )
    .expect("codegen should succeed");
    assert_lacks(
        "a script",
        &code,
        &["bt_class_guard@", "beamtalk_class_assumptions"],
    );
}

/// A project load compiles code against classes that it loads later (BT-7240). A fact about one of
/// them would be wrong when the code is loaded, and turn the class's guard for good.
#[test]
fn nothing_is_relied_on_about_a_class_that_is_not_loaded_yet() {
    let other = "Value subclass: Shape\n  field: side :: Integer = 3\n  class one => 1\n\n\
                 Shape subclass: Square\n  class two => 2\n";
    for class in ["Shape", "Square"] {
        let source = format!(
            "Object subclass: Caller\n  class side: s :: {class} => s side\n  \
             class go => {class} one\n  \
             class is: x => x match: [_ :: Caller -> 1; _ :: {class} -> 2; _ -> 0]\n"
        );
        let compile =
            |unsettled: &[&str]| compile_against_unsettled(&source, other, "shape", unsettled).1;
        assert_has("a loaded class", &compile(&[]), &["'bt_class_guard@"]);
        // A fact about a subclass is one about its superclasses too.
        let code = compile(&["Shape"]);
        assert_eq!(recorded(&code), "", "{class}");
        assert_lacks("no guard is asked", &code, &["'bt_class_guard@"]);
    }
}
