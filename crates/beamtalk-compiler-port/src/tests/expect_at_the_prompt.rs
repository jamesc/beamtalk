// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-7133: `@expect` in a typed text. It is no statement to run, and one with
//! nothing below it is an error that says so.

use super::reserved_protocol_names::diagnostic_messages;
use super::*;

const DANGLING: &str = "`@expect` needs an expression or a definition below it";

/// The status and the whole reply, without the warnings, to evaluating `source`.
fn evaluate(source: &str, command: &str) -> (Option<String>, Term) {
    let mut request = compile_expression_request(source);
    request.map.insert(atom("command"), atom(command));
    let mut response = handle_request(&Term::from(request));
    let status = response_status(&response);
    if let Term::Map(map) = &mut response {
        map.map.remove(&atom("warnings"));
    }
    (status, response)
}

#[test]
fn a_directive_above_an_expression_changes_nothing_that_runs() {
    for command in ["compile_expression", "compile_expression_trace"] {
        for (with, without) in [
            ("@expect type\n5", "\n5"),
            ("@expect type. 1 + 2", "              1 + 2"),
            ("y := 4\n@expect dnu\ny + 1", "y := 4\n\ny + 1"),
            ("@expect type\n@expect dnu\nz := 9", "\n\nz := 9"),
        ] {
            let (status, reply) = evaluate(with, command);
            assert_eq!(status.as_deref(), Some("ok"), "{with:?}: {reply:?}");
            assert_eq!(reply, evaluate(without, command).1, "{with:?}");
        }
    }
}

#[test]
fn a_directive_above_a_definition_is_accepted() {
    for source in [
        "@expect type\nObject subclass: Foo\n  a => 1",
        "@expect type\ntype Num = Integer",
    ] {
        let (status, reply) = evaluate(source, "compile_expression");
        assert_eq!(status.as_deref(), Some("ok"), "{source:?}: {reply:?}");
    }
}

#[test]
fn a_directive_with_nothing_below_it_is_a_structured_error() {
    for source in [
        "@expect unused",
        "@expect type\n\n",
        "@expect all // why",
        "@expect dnu \"why\"",
        "@expect type. @expect dnu",
        "x := 3. @expect type",
        "1 + 2\n@expect unused",
    ] {
        for command in ["compile_expression", "compile_expression_trace"] {
            let (status, reply) = evaluate(source, command);
            assert_eq!(status.as_deref(), Some("error"), "{source:?}");
            assert_eq!(diagnostic_messages(&reply), [DANGLING], "{source:?}");
        }
    }
}

/// The same error in a file: a method body that would compile to nothing.
#[test]
fn a_method_body_that_is_only_a_directive_is_the_same_error() {
    let source = "Object subclass: Foo\n  a =>\n    @expect unused\n\n  b => 1\n";
    let (status, reply) = evaluate(source, "compile_expression");
    assert_eq!(status.as_deref(), Some("error"));
    assert_eq!(diagnostic_messages(&reply), [DANGLING]);
}
