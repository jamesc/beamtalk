// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-6774: a selector the compiler inlines at a direct send never reaches an
//! actor, so `perform:` must answer it without the actor too.
//!
//! The runtime half of that rule is `from_reference/3` in
//! `beamtalk_message_dispatch`. Both sides are checked against one fixture:
//! this test compiles a send of every `ProtoObject` and `Object` selector and
//! compares the inlined ones with it, and
//! `beamtalk_message_dispatch_tests` asks the runtime for each answered one.

use std::collections::BTreeSet;

use beamtalk_codegen::core_erlang::{CodegenOptions, generate_module};
use beamtalk_core::ast::Expression;
use beamtalk_core::semantic_analysis::class_hierarchy::ClassHierarchy;
use beamtalk_core::test_helpers::test_support::parse_source;

const FIXTURE: &str =
    "runtime/apps/beamtalk_runtime/test/fixtures/actor_reference_selectors_conformance.json";

/// `x <selector>`, with `[1]` for every argument.
fn send_of(selector: &str) -> String {
    if !selector.starts_with(|c: char| c.is_alphabetic()) {
        // Binary, `=:=` too.
        format!("x {selector} [1]")
    } else if selector.contains(':') {
        let spaced = selector.replace(':', ": [1] ");
        format!("x {}", spaced.trim_end())
    } else {
        format!("x {selector}")
    }
}

/// The parsed module with a send of `selector`.
fn probe(selector: &str) -> beamtalk_core::ast::Module {
    let source = format!(
        "Object subclass: Probe\n  probe: x => {}\n",
        send_of(selector)
    );
    parse_source(&source)
}

/// Whether the front end treats `selector` as one that the compiler answers,
/// which is what refuses a class's own method (BT-6845).
fn is_answered_by_compiler(selector: &str) -> bool {
    let module = probe(selector);
    let send = &module.classes[0].methods[0].body[0].expression;
    let Expression::MessageSend { selector, .. } = send else {
        panic!("`{selector}` is not a send: {send:?}");
    };
    selector.is_answered_by_compiler()
}

/// Whether a direct send of `selector` compiles to no runtime send at all.
fn is_inlined(selector: &str) -> bool {
    let module = probe(selector);
    let core = generate_module(&module, CodegenOptions::new("probe"))
        .unwrap_or_else(|e| panic!("`{selector}` does not compile: {e}"));
    !core.contains("'beamtalk_message_dispatch':'send'")
}

#[test]
fn inlined_selectors_match_the_runtime_fixture() {
    let path = beamtalk_workspace::cargo_workspace_root!().join(FIXTURE);
    let text = std::fs::read_to_string(&path).expect("read fixture");
    let fixture: serde_json::Value = serde_json::from_str(&text).expect("parse fixture");
    let listed: BTreeSet<String> = ["answered", "not_answered"]
        .iter()
        .flat_map(|key| fixture[key].as_array().expect("list"))
        .map(|row| row["selector"].as_str().expect("selector").to_string())
        .collect();

    let hierarchy = ClassHierarchy::with_builtins();
    let selectors: BTreeSet<String> = ["ProtoObject", "Object"]
        .iter()
        .flat_map(|class| &hierarchy.get_class(class).expect("builtin class").methods)
        .map(|method| method.selector.to_string())
        .collect();
    let that = |test: fn(&str) -> bool| -> BTreeSet<String> {
        selectors.iter().filter(|s| test(s)).cloned().collect()
    };
    let inlined = that(is_inlined);
    assert_eq!(
        inlined,
        that(is_answered_by_compiler),
        "the selectors compiled inline (left) differ from \
         `MessageSelector::is_answered_by_compiler` (right)"
    );

    assert_eq!(
        inlined, listed,
        "the selectors compiled inline (left) differ from {FIXTURE} (right): \
         answer a new one in `from_reference/3`, or list it under `not_answered`"
    );
}

/// BT-7410: `error:` raises where it is sent to an instance, and is a send to
/// what may be a class.
#[test]
fn selectors_answered_for_instances_match_the_runtime_fixture() {
    let path = beamtalk_workspace::cargo_workspace_root!().join(FIXTURE);
    let text = std::fs::read_to_string(&path).expect("read fixture");
    let fixture: serde_json::Value = serde_json::from_str(&text).expect("parse fixture");
    let listed: Vec<&str> = fixture["answered_for_instances"]
        .as_array()
        .expect("list")
        .iter()
        .map(|s| s.as_str().expect("selector"))
        .collect();
    assert_eq!(listed, ["error:"]);
    for selector in listed {
        let message = send_of(selector).split_off(2);
        let core = |receiver: &str| {
            let source = format!("Object subclass: Probe\n  probe: x => {receiver} {message}\n");
            generate_module(&parse_source(&source), CodegenOptions::new("probe"))
                .unwrap_or_else(|e| panic!("`{selector}` does not compile: {e}"))
        };
        let sends = |core: &str| core.contains("'beamtalk_message_dispatch':'send'");
        assert!(!sends(&core("self")), "`self {message}` is a send");
        assert!(sends(&core("x")), "`x {message}` can't reach a class");

        let module = probe(selector);
        let Expression::MessageSend {
            selector: parsed, ..
        } = &module.classes[0].methods[0].body[0].expression
        else {
            panic!("`{selector}` is not a send");
        };
        assert!(parsed.is_answered_by_compiler_for_instances());
        assert!(!parsed.is_answered_by_compiler());
    }
}
