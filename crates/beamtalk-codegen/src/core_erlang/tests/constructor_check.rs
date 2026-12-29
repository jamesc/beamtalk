// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! ADR 0167 §4: the development check of a constructor. It is around every
//! constructor and the generated `new` whose defaults run code, and code generated without
//! [`CodegenOptions::with_constructor_check`] does not name it.

use crate::core_erlang::{CodegenOptions, generate_module};

const CHECK_MODULE: &str = "beamtalk_constructor_check";

fn generate(source: &str, check: bool) -> String {
    let tokens = beamtalk_core::source_analysis::lex_with_eof(source);
    let (module, _) = beamtalk_core::source_analysis::parse(tokens);
    generate_module(
        &module,
        CodegenOptions::new("test").with_constructor_check(check),
    )
    .expect("codegen")
}

/// The selectors that `source`'s code checks, in order. Without the check, the
/// code must not name it.
fn checked(source: &str) -> Vec<String> {
    let optimised = generate(source, false);
    assert!(
        !optimised.contains(CHECK_MODULE),
        "optimised code names the check:\n{optimised}"
    );
    let code = generate(source, true);
    super::assert_compiles_through_erlc("test", &code);
    let named_after = |call: &str| -> Vec<String> {
        code.split(&format!("call '{CHECK_MODULE}':{call}"))
            .skip(1)
            .map(|rest| rest.split('\'').next().unwrap().to_string())
            .collect()
    };
    let selectors = named_after("'check'('Tag', '");
    assert_eq!(
        named_after("'snapshot'('"),
        selectors,
        "one snapshot per check, for the same constructor"
    );
    selectors
}

#[test]
fn every_constructor_is_checked_and_no_other_class_method() {
    assert_eq!(
        checked(
            "Object subclass: Tag\n\n  class new => (Erlang erlang) make_ref\n\n  class new: x => (Erlang my_native) open: x\n\n  class startLink => (Erlang erlang) make_ref\n\n  class startLink: x => (Erlang my_native) open: x\n\n  class make => (Erlang erlang) make_ref\n",
        ),
        ["new", "new:", "startLink", "startLink:"]
    );
}

#[test]
fn a_constructor_that_forwards_is_checked_but_not_the_method_it_calls() {
    assert_eq!(
        checked(
            "Object subclass: Tag\n\n  class withAll: xs => (Erlang lists) reverse: xs\n\n  class new: xs => self withAll: xs\n",
        ),
        ["new:"]
    );
}

#[test]
fn a_generated_new_is_checked_only_when_a_default_runs_code() {
    assert_eq!(
        checked("Value subclass: Tag\n  field: id = (Erlang erlang) make_ref\n"),
        ["new"]
    );
    assert_eq!(
        checked("Value subclass: Tag\n  field: id = 0\n  field: name = nil\n"),
        Vec::<String>::new()
    );
}

/// What an inherited default leaves is reported by the superclass's `new`, not
/// a second time by the subclass's.
#[test]
fn a_generated_new_calls_its_superclass_outside_the_check() {
    let source = "Base subclass: Tag\n  field: b = (Erlang erlang) make_ref\n\nValue subclass: Base\n  field: a = (Erlang erlang) make_ref\n";
    let code = generate(source, true);
    super::assert_compiles_through_erlc("test", &code);
    let parent = code
        .find("let ParentState =")
        .unwrap_or_else(|| panic!("no superclass call: {code}"));
    let after = &code[parent..];
    let snapshot = after.find("'snapshot'(").expect("snapshot after it");
    let check = after.find("'check'('Tag', 'new'").expect("check of Tag");
    assert!(snapshot < check, "{code}");
}

/// The constructor over the public fields runs the defaults of the internal ones
/// (ADR 0071), so it is checked as `new` is; the one over every field runs none.
#[test]
fn a_generated_public_constructor_checks_the_defaults_it_runs() {
    let field = "  field: name = nil\n  internal field: id = ";
    assert_eq!(
        checked(&format!(
            "Value subclass: Tag\n{field}(Erlang erlang) make_ref\n"
        )),
        ["new", "name:"]
    );
    assert_eq!(
        checked(&format!("Value subclass: Tag\n{field}0\n")),
        Vec::<String>::new()
    );
}
