// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-4067: every generated module exports and defines `module_info/0,1`
//! exactly once, whatever generator built it, and still compiles. BT-7046: the
//! other functions a generated module has beside the methods of its class.

use super::*;

use beamtalk_core::semantic_analysis::validators::{
    MODULE_INFO_FUNCTION, RESERVED_CLASS_MODULE_FUNCTIONS,
};
use beamtalk_core::test_helpers::test_support::parse_source as parse_module;

fn generate_named(module: &Module, name: &str) -> String {
    generate_module(module, CodegenOptions::new(name)).expect("codegen should succeed")
}

/// Asserts the export entries and both definitions appear exactly once, with
/// the bodies erlc gives Erlang sources, then compiles through `erlc`.
fn assert_module_info(name: &str, code: &str) {
    let header = code.lines().next().expect("module has a header line");
    assert!(
        header.starts_with(&format!("module '{name}' [")),
        "unexpected header: {header}"
    );
    assert!(
        header.ends_with(", 'module_info'/0, 'module_info'/1]"),
        "module_info/0,1 not exported: {header}"
    );
    for (needle, what) in [
        ("'module_info'/0 = fun", "module_info/0 definition"),
        ("'module_info'/1 = fun", "module_info/1 definition"),
    ] {
        assert_eq!(
            code.matches(needle).count(),
            1,
            "{what} must appear once:\n{code}"
        );
    }
    assert!(
        code.contains(&format!("call 'erlang':'get_module_info'('{name}')\n")),
        "module_info/0 body:\n{code}"
    );
    assert!(
        code.contains(&format!("call 'erlang':'get_module_info'('{name}', Key)\n")),
        "module_info/1 body:\n{code}"
    );
    assert_compiles_through_erlc(name, code);
}

#[test]
fn actor_module_has_module_info() {
    let module =
        parse_module("Actor subclass: Counter\n  state: n = 0\n  bump => self.n := self.n + 1\n");
    assert_module_info("bt@counter", &generate_named(&module, "bt@counter"));
}

#[test]
fn value_module_has_module_info() {
    let module = parse_module("Value subclass: Point\n  field: x = 0\n  double => x * 2\n");
    assert_module_info("bt@point", &generate_named(&module, "bt@point"));
}

#[test]
fn object_module_has_module_info() {
    let module = parse_module("Object subclass: Greeter\n  hello => \"hi\"\n");
    assert_module_info("bt@greeter", &generate_named(&module, "bt@greeter"));
}

#[test]
fn supervisor_module_has_module_info() {
    let module = super::supervisor::make_static_supervisor_module();
    assert_module_info("bt@web_app", &generate_named(&module, "bt@web_app"));
}

/// The runtime starts an actor's process from `backing_module`, so a native class with
/// no process of its own names its module under another key.
#[test]
fn a_native_class_names_its_erlang_module_in_its_meta() {
    let source = "sealed typed Object subclass: Clock native: my_clock\n\n  class now -> Integer => self delegate\n";
    let code = generate_named(&parse_module(source), "bt@clock");
    assert!(code.contains("'native_module' => 'my_clock'"), "{code}");
    assert!(!code.contains("'backing_module' =>"), "{code}");

    let plain = generate_named(
        &parse_module("Object subclass: Clock\n\n  class now => 1\n"),
        "bt@clock",
    );
    assert!(!plain.contains("'native_module'"), "{plain}");
}

#[test]
fn native_facade_module_has_module_info() {
    let module = parse_module("Actor subclass: Wrapper native: my_mod\n  doIt => self delegate\n");
    assert_module_info("bt@wrapper", &generate_named(&module, "bt@wrapper"));
}

#[test]
fn protocol_only_module_has_module_info() {
    let module = parse_module("Protocol define: Greeting\n  greet -> String\n");
    assert_module_info("bt@greeting", &generate_named(&module, "bt@greeting"));
}

/// The names of the functions of `arity` arguments that the module exports.
fn exported_functions(code: &str, arity: usize) -> Vec<String> {
    let header = code.lines().next().expect("module has a header line");
    let exports = header
        .split_once(" [")
        .and_then(|(_, rest)| rest.strip_suffix(']'))
        .expect("module has an export list");
    exports
        .split(", ")
        .filter_map(|export| export.rsplit_once('/'))
        .filter(|(_, n)| *n == arity.to_string())
        .map(|(name, _)| name.trim_matches('\'').to_string())
        .collect()
}

/// A unary instance method `foo` compiles to `foo/1`, so semantic analysis has
/// to refuse the name of every other `/1` function of the module: a new one
/// belongs in `RESERVED_CLASS_MODULE_FUNCTIONS`.
#[test]
fn every_generated_function_of_one_argument_is_a_reserved_selector() {
    for (source, own) in [
        (
            "Value subclass: Point\n  field: x = 0\n  double => x * 2\n",
            ["x", "double"].as_slice(),
        ),
        ("Value subclass: Empty\n", &[]),
        (
            "Object subclass: Greeter\n  hello => 1\n  class make => 1\n",
            &["hello"],
        ),
        ("abstract Object subclass: Shape\n  area => 1\n", &["area"]),
    ] {
        let mut generated = exported_functions(&generate_named(&parse_module(source), "bt@m"), 1);
        for name in own.iter().chain(&RESERVED_CLASS_MODULE_FUNCTIONS) {
            let index = generated.iter().position(|function| function == name);
            generated.remove(index.unwrap_or_else(|| panic!("`{name}/1` missing: {source}")));
        }
        generated.retain(|name| {
            name != MODULE_INFO_FUNCTION && !name.starts_with("__") && !name.starts_with("class_")
        });
        assert!(generated.is_empty(), "{source}: {generated:?} not reserved");
    }
}

/// An instance `new:` takes the place of no constructor (BT-7046).
#[test]
fn instance_side_new_with_leaves_the_constructor() {
    let module = parse_module("Value subclass: Point\n  field: x = 0\n  new: y => x + y\n");
    let code = generate_named(&module, "bt@point");
    assert!(exported_functions(&code, 0).contains(&"new".to_string()));
    assert!(exported_functions(&code, 1).contains(&"new".to_string()));
    assert!(exported_functions(&code, 2).contains(&"new:".to_string()));
    assert_compiles_through_erlc("bt@point", &code);
}

/// There is no protocol to start, instantiate or send a message to in its module.
#[test]
fn protocol_only_module_only_registers_its_protocols() {
    let module = parse_module("Protocol define: Greeting\n  greet -> String\n");
    let code = generate_named(&module, "bt@greeting");
    let header = code.lines().next().expect("module has a header line");
    assert_eq!(
        header,
        "module 'bt@greeting' ['register_class'/0, 'module_info'/0, 'module_info'/1]"
    );
}
