// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-4301 (retiring BT-4029's convention): every class method, one that runs
//! in the caller included, is entered with the real class object as
//! `ClassSelf`. No caller passes `nil`, so no method renames its parameter or
//! resolves its class object in a prologue, and a sibling self-send passes
//! `ClassSelf` itself.

use super::*;

/// Compiles `src` and returns the Core Erlang text of the function whose
/// header starts with `header`, up to the next top-level definition.
fn function_text<'a>(code: &'a str, header: &str) -> &'a str {
    let start = code
        .find(header)
        .unwrap_or_else(|| panic!("{header} not found in:\n{code}"));
    let rest = &code[start..];
    let end = rest[1..].find("\n'").map_or(rest.len(), |e| e + 1);
    &rest[..end]
}

const SRC: &str = concat!(
    "sealed Value subclass: Pt\n",
    "  field: x = 0\n\n",
    "  class sealed viaSelfNew => self new\n",
    "  class sealed viaNameNew => Pt new: #{#x => 1}\n",
    "  class sealed me => self\n",
    "  class sealed sibling => self viaSelfNew\n",
    "  class sealed forward => self pure: 1\n",
    "  class sealed inBlock => [self new] value\n",
    "  class sealed viaKeyword => Pt x: 2\n",
    "  class sealed pure: n => n + 1\n",
    "  class viaOpenSelfNew => self new\n",
);

/// Every class method takes `ClassSelf` as its parameter and resolves nothing.
#[test]
fn every_class_method_is_entered_with_class_self() {
    let code = codegen(SRC);
    for header in [
        "'class_viaSelfNew'/1 = fun (ClassSelf) ->",
        "'class_viaNameNew'/1 = fun (ClassSelf) ->",
        "'class_me'/1 = fun (ClassSelf) ->",
        "'class_inBlock'/1 = fun (ClassSelf) ->",
        "'class_viaKeyword'/1 = fun (ClassSelf) ->",
        "'class_pure:'/2 = fun (ClassSelf, ",
        "'class_forward'/1 = fun (ClassSelf) ->",
        "'class_sibling'/1 = fun (ClassSelf) ->",
        "'class_viaOpenSelfNew'/1 = fun (ClassSelf) ->",
    ] {
        let text = function_text(&code, header);
        assert!(
            !text.contains("_DirectClassSelf") && !text.contains("<'nil'> when 'true' -> case"),
            "{header} must not resolve a nil class self: {text}"
        );
    }
    assert!(!code.contains("_DirectClassSelf"), "{code}");
    assert_compiles_through_erlc("test", &code);
}

/// A self-send to a sibling passes `ClassSelf`, and the keyword constructor
/// gets the class reference, never `nil` (BT-4037).
#[test]
fn self_sends_pass_class_self() {
    let code = codegen(SRC);
    let forward = function_text(&code, "'class_forward'/1 = fun");
    assert!(
        forward.contains("call 'test':'class_pure:'(ClassSelf, "),
        "a sibling self-send passes ClassSelf: {forward}"
    );
    let keyword = function_text(&code, "'class_viaKeyword'/1 = fun");
    assert!(
        keyword.contains("call 'test':'class_x:'(") && !keyword.contains("'nil'"),
        "the keyword constructor gets the class reference, not nil: {keyword}"
    );
}

/// BT-6780: `self x: n`, where `x:` is the class's generated keyword
/// constructor, calls it directly only when the receiver is exactly this class
/// and nothing shadows it, like a self-send to any other selector the class
/// defines. Any other receiver is dispatched from its own class, so a
/// subclass's `class x:` answers.
#[test]
fn self_send_of_the_keyword_constructor_is_guarded() {
    let code = codegen_checked(
        concat!(
            "Value subclass: Pt\n",
            "  field: x = 0\n\n",
            "  class make: n -> Self => self x: n\n",
            "  class named: n -> Pt => Pt x: n\n",
        ),
        "test",
    );
    let make = function_text(&code, "'class_make:'/2 = fun");
    let guard = make
        .find("of <'Pt'> when 'true' -> case call 'persistent_term':'get'('Pt class', 'false')")
        .unwrap_or_else(|| panic!("the receiver is checked first: {make}"));
    let direct = make
        .find("call 'test':'class_x:'(ClassSelf, ")
        .unwrap_or_else(|| panic!("the declaring class keeps the direct call: {make}"));
    assert!(guard < direct, "{make}");
    assert!(
        make.contains(
            "<_> when 'true' -> call 'beamtalk_class_dispatch':'class_self_send'(ClassSelf, 'x:', ["
        ),
        "any other receiver is dispatched from its own class: {make}"
    );
    // Naming the class builds that class, whoever the receiver is.
    let named = function_text(&code, "'class_named:'/2 = fun");
    assert!(
        !named.contains("'class_self_send'("),
        "`Pt x:` does not late-bind: {named}"
    );
}

/// BT-6780: a generated keyword constructor whose function name would not fit
/// in an atom is registered under its hashed selector (BT-1408), so the guard
/// and the lookup from the receiver ask for that name. 252 bytes fit in an atom
/// on their own; 280 do not.
#[test]
fn self_send_of_a_long_keyword_constructor_uses_its_registered_selector() {
    for length in [252, 280] {
        let fields = ["a", "b", "c", "d"].map(|name| name.repeat(length / 4 - 1));
        let declared = fields
            .each_ref()
            .map(|f| format!("  field: {f} = 0\n"))
            .concat();
        let send = fields.each_ref().map(|f| format!(" {f}: n")).concat();
        let selector = fields.each_ref().map(|f| format!("{f}:")).concat();
        assert_eq!(selector.len(), length);
        let code = codegen_checked(
            &format!(
                "Value subclass: Pt\n{declared}\n  class make: n -> Self => self{send}\n  \
                 class named: n -> Pt => Pt{send}\n"
            ),
            "test",
        );
        assert_compiles_through_erlc("test", &code);
        let registered =
            crate::core_erlang::selector_mangler::safe_class_method_selector(&selector);
        assert!(registered.starts_with("kw_"), "{registered}");
        let make = function_text(&code, "'class_make:'/2 = fun");
        assert!(
            make.contains(&format!("'class_self_send'(ClassSelf, '{registered}', [")),
            "{make}"
        );
        let named = function_text(&code, "'class_named:'/2 = fun");
        assert!(
            named.contains(&format!(
                "'class_self_dispatch_local'('Pt', '{registered}', ["
            )),
            "{named}"
        );
        for method in [make, named] {
            assert!(!method.contains(&format!("'{selector}'")), "{method}");
        }
    }
}
