// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! ADR 0160 decision 3: the expression form of every argument check
//! ([`argument_guard_test`]) agrees, over real terms, with the `case`
//! renderer of record for the same routing guard, and `Number`'s `is_number`
//! equals `is_integer orelse is_float`.

use crate::core_erlang::CoreErlangGenerator;
use crate::core_erlang::patterns::argument_guard_test;
use crate::core_erlang::routing::{self, ArgumentCheck, argument_check_for_class};
use beamtalk_cerl_doc::{Document, leaf};

/// Terms every check is run over: each representation class, the reserved
/// tagged tuples, a tagged map and a class-module map.
const TERMS: &[&str] = &[
    "{beamtalk_string, <<\"a\">>}",
    "{beamtalk_string, <<\"a\">>, x}",
    "{other, <<\"a\">>}",
    "<<\"a\">>",
    "<<1:3>>",
    "a",
    "nil",
    "true",
    "false",
    "5",
    "2.5",
    "[1]",
    "[]",
    "#{}",
    "#{a => 1}",
    "#{'$beamtalk_class' => 'Foo'}",
    "#{'__class_mod__' => foo}",
    "{}",
    "{beamtalk_object, a, b, self()}",
    "{beamtalk_future, x}",
    "{beamtalk_supervisor, a, b, c}",
    "{a, b}",
    "{a, b, c, d}",
    "self()",
    "make_ref()",
    "fun () -> ok end",
    "erlang:open_port({spawn, \"true\"}, [])",
];

/// Every declared type the table guards, by class name.
const GUARDED: &[&str] = &[
    "Integer",
    "Float",
    "Boolean",
    "String",
    "Binary",
    "Bitstring",
    "Symbol",
    "List",
    "Tuple",
    "Dictionary",
    "Block",
    "Pid",
    "Port",
    "Reference",
    "Nil",
    "True",
    "False",
];

#[test]
fn argument_guard_agrees_with_the_case_renderers() {
    let mut generator = CoreErlangGenerator::new("bt_arg_guard");
    let mut functions = Vec::new();
    let mut exports = Vec::new();
    let mut names: Vec<String> = Vec::new();
    for class in GUARDED.iter().chain(&["Number"]) {
        let check = argument_check_for_class(class)
            .unwrap_or_else(|reason| panic!("{class}: no check ({reason:?})"));
        let as_bool = argument_guard_test(check, &leaf::var("X"));
        let as_case = match check {
            ArgumentCheck::Guard(guard) => generator.render_type_test(
                guard,
                "X",
                Document::Str("'true'"),
                &Document::Str("'false'"),
            ),
            // Number: the union of the Integer and Float rows' own case tests.
            ArgumentCheck::Number => {
                let float = routing::type_test("Float").expect("Float guard");
                let integer = routing::type_test("Integer").expect("Integer guard");
                let rest = generator.render_type_test(
                    float,
                    "X",
                    Document::Str("'true'"),
                    &Document::Str("'false'"),
                );
                generator.render_type_test(integer, "X", Document::Str("'true'"), &rest)
            }
        };
        for (kind, body) in [("case", as_case), ("bool", as_bool)] {
            let fname = format!("{kind}_{class}");
            exports.push(format!("'{fname}'/1"));
            functions.push(format!(
                "'{fname}'/1 = fun (X) -> {}",
                body.to_pretty_string()
            ));
        }
        names.push((*class).to_string());
    }
    let core = format!(
        "module 'bt_arg_guard' [{}]\n attributes []\n{}\nend\n",
        exports.join(", "),
        functions.join("\n")
    );
    let mut calls = Vec::new();
    for name in &names {
        for (i, term) in TERMS.iter().enumerate() {
            calls.push((
                format!("{name}|{i}"),
                format!(
                    "{{bt_arg_guard:'case_{name}'({term}), bt_arg_guard:'bool_{name}'({term})}}"
                ),
            ));
        }
    }
    let Some(observed) =
        super::value_type_fold_family_corpus::run_erlang_probes(&[&core], &[], "ok", &calls)
    else {
        return;
    };
    assert_eq!(observed.len(), calls.len(), "{observed:?}");
    for (name, result) in &observed {
        assert!(
            result == "{true,true}" || result == "{false,false}",
            "{name}: the case and expression forms disagree: {result}"
        );
    }
    for name in &names {
        for outcome in ["{true,true}", "{false,false}"] {
            assert!(
                observed
                    .iter()
                    .any(|(probe, result)| probe.starts_with(&format!("{name}|"))
                        && result == outcome),
                "{name} never answered {outcome}"
            );
        }
    }
}
