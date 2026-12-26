// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-4067: every generated module exports and defines `module_info/0,1`
//! exactly once, whatever generator built it, and still compiles. BT-7074: the
//! functions of a class's methods never collide with the module's own.

use super::*;
use std::fmt::Write as _;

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

/// Every function that the module defines, exported or not, with its arity.
fn defined_functions(code: &str) -> Vec<(String, usize)> {
    code.lines()
        .filter_map(|line| line.strip_prefix('\'')?.split_once(" = "))
        .filter_map(|(function, _)| function.rsplit_once("'/"))
        .filter_map(|(name, arity)| Some((name.to_string(), arity.parse().ok()?)))
        .collect()
}

/// BT-7074: a class can define an instance method with the name of any function
/// that its module has, of any arity: the module still compiles, and defines
/// the function it had and the one of the method.
#[test]
fn an_instance_method_can_have_the_name_of_any_generated_function() {
    for head in [
        "Value subclass: Thing\n  field: x = 0\n  class make => 1\n",
        "Object subclass: Thing\n  class make => 1\n",
        "abstract Object subclass: Thing\n",
        "Supervisor subclass: Thing\n  class children => #()\n",
        "Actor subclass: Thing\n  state: n = 0\n",
        "sealed Actor subclass: Thing\n  state: n = 0\n",
    ] {
        let plain = generate_named(&parse_module(head), "bt@thing");
        let generated = defined_functions(&plain);
        assert!(generated.len() > 5, "{head}: {generated:?}");
        let mut names: Vec<&str> = generated
            .iter()
            .map(|(name, _)| name.as_str())
            // Not the text of a selector: `class_make` and the rest are.
            .filter(|name| name.chars().all(|c| c.is_ascii_alphanumeric() || c == '_'))
            .collect();
        names.sort_unstable();
        names.dedup();
        let mut source = head.to_string();
        for name in &names {
            write!(source, "  {name} => 1\n  {name}: a => a\n").expect("write to a string");
        }
        let code = generate_named(&parse_module(&source), "bt@thing");
        let after = defined_functions(&code);
        let mut unique = after.clone();
        unique.sort_unstable();
        unique.dedup();
        assert_eq!(unique.len(), after.len(), "{head}: {after:?}");
        assert_eq!(after.len(), generated.len() + 2 * names.len(), "{head}");
        assert_compiles_through_erlc("bt@thing", &code);
    }
}

/// A field can have such a name too: its getter is a method like another.
#[test]
fn a_field_can_have_the_name_of_a_generated_function() {
    let module = parse_module(
        "Value subclass: Point\n  field: new = 0\n  field: module_info = 1\n  \
         field: has_method = 2\n  sum => self.new + self.module_info + self.has_method\n",
    );
    let code = generate_named(&module, "bt@point");
    let unary = exported_functions(&code, 1);
    for name in ["new", "module_info", "has_method"] {
        for function in [name.to_string(), format!("__method_{name}")] {
            assert_eq!(
                unary.iter().filter(|f| **f == function).count(),
                1,
                "{function}: {unary:?}"
            );
        }
    }
    assert_compiles_through_erlc("bt@point", &code);
}

/// An instance `new` or `new:` takes the place of no constructor (BT-7046).
#[test]
fn instance_side_new_leaves_the_constructors() {
    let module =
        parse_module("Value subclass: Point\n  field: x = 0\n  new => x\n  new: y => x + y\n");
    let code = generate_named(&module, "bt@point");
    assert!(exported_functions(&code, 0).contains(&"new".to_string()));
    assert!(exported_functions(&code, 1).contains(&"new".to_string()));
    assert!(exported_functions(&code, 1).contains(&"__method_new".to_string()));
    assert!(exported_functions(&code, 2).contains(&"__method_new:".to_string()));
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
