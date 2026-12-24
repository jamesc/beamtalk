// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! `generate_actor_method`/`generate_class_method_functions` coverage.
//!
//! `generate_register_class` coverage moved to `class_registry::tests`
//! alongside its production code.

use super::*;
use beamtalk_core::test_helpers::test_support::make_actor_class;

/// BT-7056: a method's body is in a function of its own; its arm of
/// `dispatch/4` only calls it.
#[test]
fn an_actor_method_is_an_arm_and_a_function() {
    let mut generator = CoreErlangGenerator::new("test");
    let class = make_actor_class("Counter");
    let method = simple_unary_method("increment");
    let ActorMethodDoc { arm, function } =
        generator.generate_actor_method(&class, &method).unwrap();
    assert_eq!(
        arm.to_pretty_string()
            .split_whitespace()
            .collect::<Vec<_>>()
            .join(" "),
        "<'increment'> when 'true' -> apply '__method_increment'/2(Self, State)"
    );
    let function = function.to_pretty_string();
    assert!(
        function.starts_with("'__method_increment'/2 = fun (Self, State) ->"),
        "got: {function}"
    );
}

#[test]
fn test_generate_class_method_functions_empty_class() {
    let mut generator = CoreErlangGenerator::new("test");
    let class = make_actor_class("Counter");
    let doc = generator.generate_class_method_functions(&class).unwrap();
    let output = doc.to_pretty_string();
    // No class methods, but the undefined-function handler every class module
    // has (ADR 0166 §6a): a reload can remove the last class method.
    assert!(!output.contains("'class_"), "got: {output}");
    assert!(
        output.contains("'$handle_undefined_function'/2 = fun (FunName, Args) ->"),
        "got: {output}"
    );
    assert!(
        output.contains("call 'beamtalk_class_dispatch':'undefined_class_function'('test', 'Counter', FunName, Args)"),
        "got: {output}"
    );
}
