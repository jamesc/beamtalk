// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! ADR 0167 §4: every request that compiles a class puts the check of
//! constructors that run in the caller in its code when the node asks for it
//! (a development workspace does), and only then.

use super::*;

const CLASS: &str =
    "Object subclass: Tag\n\n  class new -> Tag => (Erlang erlang) make_ref\n\n  label => 1\n";

/// Whether the class compiled by `request` checks its constructor.
fn checks(mut request: Map, asked: bool) -> bool {
    if asked {
        request.map.insert(atom("constructor_check"), atom("true"));
    }
    let response = handle_request(&Term::from(request));
    let core = response_field_str(&response, "core_erlang")
        .unwrap_or_else(|| panic!("no core_erlang: {response:?}"));
    assert!(core.contains("make_ref"), "the class's own code: {core}");
    core.contains("beamtalk_constructor_check")
}

#[test]
fn a_class_is_compiled_with_the_check_only_on_request() {
    let method = Map::from([
        (atom("command"), atom("compile_method")),
        (atom("class_source"), binary(CLASS)),
        (atom("method_source"), binary("label => 2")),
        (atom("is_class_method"), atom("false")),
    ]);
    for request in [
        compile_request(CLASS),
        compile_expression_request(CLASS),
        method,
    ] {
        assert!(checks(request.clone(), true), "{request:?}");
        assert!(!checks(request.clone(), false), "{request:?}");
    }
}
