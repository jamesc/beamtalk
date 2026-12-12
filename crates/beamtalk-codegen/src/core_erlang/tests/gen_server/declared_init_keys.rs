// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-6058: a `self new: #{#a => x, #b => y}` whose keys are all atom literals
//! lowers to `class_self_new_declared/3`, which the runtime guards per class
//! generation and which skips `check_init_args/5` when every key is declared.
//! Any other `new:` shape (a variable, a computed key, an empty literal) keeps
//! the validating `class_self_new/3` call. Value classes emit the unvalidated
//! `new_unchecked/1` twin of `new/1` and export it; a class with no checked
//! `new/1` emits neither. A sub-subclass keyword constructor routes through
//! `new_declared/4`.

use super::*;

const LITERAL_KEYS: &str = concat!(
    "Value subclass: Circle\n",
    "  field: radius = 0\n",
    "  field: label = \"c\"\n",
    "  class withRadius: r => self new: #{#radius => r}\n",
    "  class both: r label: l => self new: #{#radius => r, #label => l, #radius => r}\n",
);

#[test]
fn literal_atom_keys_take_the_declared_call() {
    let code = codegen_named(LITERAL_KEYS, "circle");
    let one = extract_core_fn(&code, "'class_withRadius:'/2 = fun").expect("class method");
    assert!(
        one.contains(
            "call 'beamtalk_class_instantiation':'class_self_new_declared'(\
             call 'beamtalk_primitive':'class_name_from_tag'("
        ),
        "literal-key `self new:` must call class_self_new_declared/3. Got:\n{one}"
    );
    assert!(
        one.contains(", ['radius'], "),
        "the keys are passed as a literal atom list. Got:\n{one}"
    );
    assert!(
        !one.contains("'class_self_new'("),
        "the checked call is not emitted for the literal site. Got:\n{one}"
    );
    let both = extract_core_fn(&code, "'class_both:label:'/3 = fun").expect("class method");
    assert!(
        both.contains(", ['radius', 'label'], "),
        "keys are de-duplicated, in source order. Got:\n{both}"
    );
}

#[test]
fn dynamic_keys_keep_the_checked_call() {
    let src = concat!(
        "Value subclass: Circle\n",
        "  field: radius = 0\n",
        "  class fromMap: m => self new: m\n",
        "  class keyed: k to: v => self new: #{\"k\" => v}\n",
        "  class empty => self new: #{}\n",
        "  class plain => self new\n",
    );
    let code = codegen_named(src, "circle");
    for selector in [
        "'class_fromMap:'/2",
        "'class_keyed:to:'/3",
        "'class_empty'/1",
        "'class_plain'/1",
    ] {
        let body = extract_core_fn(&code, &format!("{selector} = fun"))
            .unwrap_or_else(|| panic!("{selector} must be generated:\n{code}"));
        assert!(
            body.contains("'beamtalk_class_instantiation':'class_self_new'("),
            "{selector} keeps the validating call. Got:\n{body}"
        );
        assert!(
            !body.contains("class_self_new_declared"),
            "{selector} is not a literal-key site. Got:\n{body}"
        );
    }
}

#[test]
fn value_new_emits_and_exports_the_unchecked_twin() {
    let code = codegen_named(LITERAL_KEYS, "circle");
    let unchecked =
        extract_core_fn(&code, "'new_unchecked'/1 = fun").expect("new_unchecked/1 generated");
    assert!(
        unchecked.contains("call 'maps':'merge'(DefaultState, InitArgs)"),
        "new_unchecked/1 merges without validating. Got:\n{unchecked}"
    );
    assert!(
        !unchecked.contains("check_init_args"),
        "new_unchecked/1 must not validate. Got:\n{unchecked}"
    );
    let header = code
        .lines()
        .take_while(|l| !l.contains("attributes"))
        .collect::<String>();
    assert!(
        header.contains("'new_unchecked'/1"),
        "new_unchecked/1 is exported. Got:\n{header}"
    );
    // The validating `new/1` is unchanged.
    let new = extract_core_fn(&code, "'new'/1 = fun").expect("new/1 generated");
    assert!(
        new.contains("check_init_args"),
        "new/1 still validates. Got:\n{new}"
    );
}

/// The export list and the body agree: `new_unchecked/1` exists exactly when
/// `new/1` is the validating one.
#[test]
fn unchecked_twin_exists_exactly_when_new_validates() {
    for (name, src) in [
        ("plain value", "Value subclass: Plain\n  field: a = 0\n"),
        (
            "object subclass",
            "Object subclass: Thing\n  field: a = 0\n",
        ),
    ] {
        let code = codegen_named(src, "m");
        let new = extract_core_fn(&code, "'new'/1 = fun");
        let has_twin = extract_core_fn(&code, "'new_unchecked'/1 = fun").is_some();
        let validates = new.is_some_and(|b| b.contains("check_init_args"));
        assert_eq!(
            has_twin, validates,
            "{name}: twin iff new/1 validates:\n{code}"
        );
        assert_eq!(
            code.contains("'new_unchecked'/1,") || code.contains("'new_unchecked'/1]"),
            has_twin,
            "{name}: exported iff emitted:\n{code}"
        );
    }
}

#[test]
fn sub_subclass_keyword_constructor_uses_new_declared() {
    let src = concat!(
        "Shape subclass: Circle\n",
        "  field: radius = 0\n",
        "Value subclass: Shape\n",
        "  field: name = \"s\"\n",
    );
    let code = codegen_named(src, "circle");
    let ctor = extract_core_fn(&code, "'class_radius:'/2 = fun")
        .unwrap_or_else(|| panic!("keyword constructor missing:\n{code}"));
    assert!(
        ctor.contains("'beamtalk_class_instantiation':'new_declared'("),
        "sub-subclass keyword constructor routes through new_declared/4. Got:\n{ctor}"
    );
    assert!(
        ctor.contains("['radius'], ~{'radius' => SlotArg0}~)"),
        "keys and the literal map agree. Got:\n{ctor}"
    );
}
