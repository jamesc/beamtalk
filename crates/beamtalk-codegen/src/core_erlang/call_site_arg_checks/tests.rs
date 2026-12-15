// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! ADR 0160 §2a: the call-site argument-check emitters.

use crate::core_erlang::{CodegenOptions, generate_module, tests::parse_normalised};

fn compile(body: &str) -> String {
    let src = format!("Object subclass: Runner\n  run: x with: y with: z =>\n    {body}\n");
    let (module, diagnostics) = parse_normalised(&src);
    assert!(
        diagnostics
            .iter()
            .all(|d| d.severity != beamtalk_core::source_analysis::Severity::Error),
        "fixture failed to parse: {diagnostics:?}"
    );
    generate_module(&module, CodegenOptions::new("runner")).expect("codegen should succeed")
}

const ALL: &[&str] = &[
    "List",
    "Collection",
    "Block",
    "Object",
    "UndefinedObject",
    "ProtoObject",
    "Integer",
    "Float",
    "String",
];

/// `(snippet, the raise call its emitter must contain)`. The class is the one
/// the branch proved (a literal) or `class_of(receiver)` for an inherited
/// intrinsic; the rest is the callee's own `MethodInfo` (selector, position,
/// parameter name, declared head), so a callee prologue built from the same
/// table raises the identical `raise_arg_type/6` call (ADR 0160 Rule 3).
const EMITTERS: &[(&str, &str)] = &[
    (
        "x collect: y",
        "'raise_arg_type'('List', 'collect:', 1, 'block', 'Block', ",
    ),
    (
        "x ifNil: y",
        "'raise_arg_type'('UndefinedObject', 'ifNil:', 1, 'nilBlock', 'Block', ",
    ),
    ("x ifNotNil: y", "'ifNotNil:', 1, 'notNilBlock', 'Block', "),
    // BT-6187: `inject:into:` converts any receiver with `to_list`, so no class
    // is proven; the check keys on the declaring class and names
    // `class_of(receiver)`.
    (
        "x inject: 0 into: y",
        "'inject:into:', 2, 'block', 'Block', ",
    ),
    (
        "[1] ensure: y",
        "'raise_arg_type'('Block', 'ensure:', 1, 'cleanupBlock', 'Block', ",
    ),
    (
        "[1] on: Error do: y",
        "'raise_arg_type'('Block', 'on:do:', 2, 'handler', 'Block', ",
    ),
    (
        "x % y",
        "'raise_arg_type'('Integer', '%', 1, 'other', 'Number', ",
    ),
    (
        "x ++ y",
        "'raise_arg_type'('List', '++', 1, 'other', 'List', ",
    ),
    // BT-6212: `**` lost its `@unchecked`, so its operand is checked in the
    // arm that proves `Integer` (the `Float` arm raises the same call).
    (
        "x ** y",
        "'raise_arg_type'('Integer', '**', 1, 'other', 'Number', ",
    ),
    (
        "x ** y",
        "'raise_arg_type'('Float', '**', 1, 'other', 'Number', ",
    ),
    ("x perform: y", "'perform:', 1, 'selector', 'Symbol', "),
    (
        "x perform: y withArguments: z",
        "'perform:withArguments:', 2, 'args', 'List', ",
    ),
    (
        "x valueWithArguments: y",
        "'raise_arg_type'('Block', 'valueWithArguments:', 1, 'args', 'List', ",
    ),
    (
        "[1] whileTrue: y",
        "'raise_arg_type'('Block', 'whileTrue:', 1, 'bodyBlock', 'Block', ",
    ),
    ("x fieldAt: y", "'fieldAt:', 1, 'name', 'Symbol', "),
    ("x clearField: y", "'clearField:', 1, 'name', 'Symbol', "),
    ("x error: y", "'error:', 1, 'message', 'String', "),
];

#[test]
fn an_empty_allowlist_emits_no_check() {
    // The shipped list is no longer empty (BT-6210), so the empty list is
    // installed explicitly: the property is "no class guarded, no check".
    crate::core_erlang::fault::with_argument_guard_classes(&[], || {
        for (body, _) in EMITTERS {
            let code = compile(body);
            assert!(!code.contains("raise_arg_type"), "{body}:\n{code}");
        }
    });
}

#[test]
fn each_emitter_raises_the_one_call_when_its_class_is_allowlisted() {
    crate::core_erlang::fault::with_argument_guard_classes(ALL, || {
        for (body, raise) in EMITTERS {
            let code = compile(body);
            assert!(
                code.contains(raise),
                "{body}: expected `{raise}` in\n{code}"
            );
        }
    });
}

#[test]
fn an_emitter_is_active_only_for_its_proven_class() {
    // `collect:` proves `List` in its `is_list` arm; nothing else on the
    // allowlist switches it on.
    crate::core_erlang::fault::with_argument_guard_classes(&["Block", "Object", "Integer"], || {
        assert!(!compile("x collect: y").contains("raise_arg_type"));
    });
}

#[test]
fn unchecked_and_unused_parameters_get_no_call_site_check() {
    crate::core_erlang::fault::with_argument_guard_classes(ALL, || {
        // `detect:ifNone:`'s handler is unchecked, and the send is a runtime
        // send with no proven receiver: no emitter at all.
        let code = compile("x detect: [:e | e] ifNone: y");
        assert!(!code.contains("raise_arg_type"), "{code}");
        // `respondsTo:`, `hasField:` and equality are unchecked (Rule B, §9).
        for body in [
            "x respondsTo: y",
            "x hasField: y",
            "x =:= y",
            "x =/= y",
            "x /= y",
        ] {
            let code = compile(body);
            assert!(!code.contains("raise_arg_type"), "{body}:\n{code}");
        }
        // Rule A: `Object>>ifNil: _nilBlock` is unused on a non-nil receiver,
        // so only the `nil` arm checks.
        let code = compile("x ifNil: y");
        assert_eq!(code.matches("raise_arg_type").count(), 1, "{code}");
    });
}

#[test]
fn a_literal_block_argument_is_not_checked() {
    crate::core_erlang::fault::with_argument_guard_classes(ALL, || {
        for body in ["x collect: [:e | e]", "[1] ensure: [2]", "x ifNil: [3]"] {
            let code = compile(body);
            assert!(!code.contains("raise_arg_type"), "{body}:\n{code}");
        }
    });
}

#[test]
fn the_check_runs_before_the_inlined_body() {
    crate::core_erlang::fault::with_argument_guard_classes(ALL, || {
        let code = compile("x collect: y");
        // Not pinned to a gensym. The check is a two-clause `case`: the
        // inlined `lists:map` sits in its `true` clause and `raise_arg_type`
        // in its `false` clause, so the map is reached only through the test.
        let body = code.find("'lists':'map'").expect("inlined map");
        let raise = code.find("'raise_arg_type'(").expect("raise");
        assert!(code.contains("'is_function'("), "block test:\n{code}");
        assert!(body < raise, "{code}");
        let (before, after) = (&code[..body], &code[body..raise]);
        assert!(
            before.rfind("<'true'> when 'true' ->").is_some(),
            "map is not inside a `true` clause:\n{code}"
        );
        assert!(
            after.contains("<'false'> when 'true' ->"),
            "raise is not the `false` clause:\n{code}"
        );
    });
}

/// ADR 0160 decision 4: a check keyed on `Block` for a receiver that is not a
/// literal block names `class_of(receiver)`, never the literal `'Block'`.
#[test]
fn a_non_literal_receiver_is_named_by_its_class_not_block() {
    crate::core_erlang::fault::with_argument_guard_classes(&["Block"], || {
        for (body, selector) in [
            ("x ensure: y", "'ensure:'"),
            ("x on: Error do: y", "'on:do:'"),
            ("x whileTrue: y", "'whileTrue:'"),
        ] {
            let code = compile(body);
            let at = code
                .find("'raise_arg_type'(call 'beamtalk_primitive':'class_of'(_")
                .unwrap_or_else(|| panic!("{body}: no class_of(receiver) raise in\n{code}"));
            assert!(
                code[at..].contains(selector),
                "{body}: raise for {selector} in\n{code}"
            );
            assert!(
                !code.contains(&format!("'raise_arg_type'('Block', {selector}")),
                "{body}: names Block for a non-block receiver:\n{code}"
            );
        }
        // The loop's body is checked at entry, as the callee would, before
        // the condition runs: a zero-iteration loop still reports it.
        let code = compile("x whileTrue: y");
        // The loop sits in the `true` clause of the check's `case`, whose
        // `false` clause raises: the test precedes the loop.
        let loop_start = code.find("letrec").expect("loop");
        let raise = code.find("'raise_arg_type'(").expect("raise");
        let before = &code[..loop_start];
        assert!(
            before.contains("'is_function'(") && before.ends_with("<'true'> when 'true' -> "),
            "loop is not guarded at entry:\n{code}"
        );
        assert!(loop_start < raise, "{code}");
        // Any other condition expression runs only per iteration, so the body
        // is checked there, once the condition has applied as a function:
        // `Block` is then its true class, and no check precedes the loop.
        let code = compile("x foo whileTrue: y");
        let loop_start = code.find("letrec").expect("loop");
        let raise = code.find("'raise_arg_type'(").expect("raise");
        assert!(loop_start < raise, "{code}");
        assert!(!code[..loop_start].contains("'raise_arg_type'("), "{code}");
        assert!(
            code.contains("'raise_arg_type'('Block', 'whileTrue:'"),
            "{code}"
        );
        // A literal block receiver is exactly a `Block`, named directly.
        let code = compile("[1] ensure: y");
        assert!(
            code.contains("'raise_arg_type'('Block', 'ensure:'"),
            "{code}"
        );
    });
}

/// `Object>>perform:withArguments:` (the call site's key) and
/// `ProtoObject>>perform:withArguments:` (what an `Erlang`/`ErlangModule`
/// receiver dispatches to) must declare the same parameter names and types,
/// or one bad call reads differently by path.
#[test]
fn perform_with_arguments_reads_alike_on_object_and_protoobject() {
    use beamtalk_core::semantic_analysis::class_hierarchy::ClassHierarchy;
    let hierarchy = ClassHierarchy::with_builtins();
    for selector in ["perform:withArguments:", "perform:withArguments:timeout:"] {
        let object = hierarchy.find_method("Object", selector);
        let proto = hierarchy.find_method("ProtoObject", selector);
        let (Some(object), Some(proto)) = (object, proto) else {
            panic!("{selector} is declared on both Object and ProtoObject");
        };
        assert_eq!(object.param_names, proto.param_names, "{selector}");
        assert_eq!(object.param_types, proto.param_types, "{selector}");
        assert_eq!(
            object.unchecked_params, proto.unchecked_params,
            "{selector}"
        );
    }
    // And the call site words the `args` check from that one name.
    crate::core_erlang::fault::with_argument_guard_classes(&["Object", "ProtoObject"], || {
        let code = compile("x perform: y withArguments: z");
        assert!(
            code.contains("'perform:withArguments:', 2, 'args', 'List', "),
            "{code}"
        );
    });
}
