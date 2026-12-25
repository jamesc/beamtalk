// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-6058: a `self new: #{#a => x, #b => y}` whose keys are all atom literals
//! lowers to `class_self_new_declared/3`, which the runtime guards per class
//! generation and which skips `check_init_args/5` when every key is declared.
//! Any other `new:` shape (a variable, a computed key, an empty literal) keeps
//! the validating `class_self_new/3` call. Value classes emit the unvalidated
//! `__new_unchecked/1` twin of `new/1` and export it; a class with no checked
//! `new/1` emits neither.
//!
//! BT-6691: a sub-subclass keyword constructor (and `new/0`) builds one map
//! literal from the parent's `new/0`, and merges when the parent's fields are
//! not the ones it was compiled against. Only a class with its own class-side
//! `new` still routes through `new_declared/4`.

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
        both.contains(", ['label', 'radius'], "),
        "keys are de-duplicated and sorted. Got:\n{both}"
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
        extract_core_fn(&code, "'__new_unchecked'/1 = fun").expect("__new_unchecked/1 generated");
    assert!(
        unchecked.contains("call 'maps':'merge'(DefaultState, InitArgs)"),
        "__new_unchecked/1 merges without validating. Got:\n{unchecked}"
    );
    assert!(
        !unchecked.contains("check_init_args"),
        "__new_unchecked/1 must not validate. Got:\n{unchecked}"
    );
    let header = code
        .lines()
        .take_while(|l| !l.contains("attributes"))
        .collect::<String>();
    assert!(
        header.contains("'__new_unchecked'/1"),
        "__new_unchecked/1 is exported. Got:\n{header}"
    );
    // The validating `new/1` is unchanged.
    let new = extract_core_fn(&code, "'new'/1 = fun").expect("new/1 generated");
    assert!(
        new.contains("check_init_args"),
        "new/1 still validates. Got:\n{new}"
    );
}

/// The export list and the body agree: `__new_unchecked/1` exists exactly when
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
        let has_twin = extract_core_fn(&code, "'__new_unchecked'/1 = fun").is_some();
        let validates = new.is_some_and(|b| b.contains("check_init_args"));
        assert_eq!(
            has_twin, validates,
            "{name}: twin iff new/1 validates:\n{code}"
        );
        assert_eq!(
            code.contains("'__new_unchecked'/1,") || code.contains("'__new_unchecked'/1]"),
            has_twin,
            "{name}: exported iff emitted:\n{code}"
        );
    }
}

const THREE_LEVELS: &str = concat!(
    "Shape subclass: Circle\n",
    "  field: radius = 0\n",
    "  field: name = \"c\"\n",
    "Base subclass: Shape\n",
    "  field: name = \"s\"\n",
    "Value subclass: Base\n",
    "  field: id = 1\n",
);

/// The parent's module is asked while the parent is in it (BT-7099).
const PARENT_NEW: &str = "let ParentState = \
     case case call 'beamtalk_class_guard':'changed'() of \
     <'false'> when 'true' -> 'bt@shape' <_> when 'true' -> \
     call 'persistent_term':'get'('$bt_superclass_module:Shape', 'bt@shape') end of \
     <'bt@shape'> when 'true' -> call 'bt@shape':'new'() \
     <_> when 'true' -> call 'beamtalk_class_instantiation':'parent_new'('Circle') end in";

#[test]
fn sub_subclass_keyword_constructor_builds_one_map_from_the_parents_new() {
    let code = codegen_checked(THREE_LEVELS, "circle");
    let ctor = extract_core_fn(&code, "'class_radius:name:'/3 = fun")
        .unwrap_or_else(|| panic!("keyword constructor missing:\n{code}"));
    for expected in [
        // The parent's current defaults, read by a call: a hot reload shows.
        PARENT_NEW,
        // A redeclared field is only required to be there.
        "<~{'$beamtalk_class' := _ParentTag, 'name' := Inherited0, 'id' := Inherited1}~> \
         when call 'erlang':'=:='(call 'erlang':'map_size'(ParentState), 3) -> \
         ~{'$beamtalk_class' => 'Circle', 'radius' => SlotArg0, 'name' => SlotArg1, \
         'id' => Inherited1}~",
        // The parent gained or lost a field since.
        "<_> when 'true' -> call 'maps':'merge'(ParentState, \
         ~{'$beamtalk_class' => 'Circle', 'radius' => SlotArg0, 'name' => SlotArg1}~)",
    ] {
        assert!(ctor.contains(expected), "missing {expected}\nGot:\n{ctor}");
    }
    assert!(!ctor.contains("'new_declared'"), "Got:\n{ctor}");
}

#[test]
fn sub_subclass_new_shares_the_constructor_shape() {
    let code = codegen_checked(THREE_LEVELS, "circle");
    let new = extract_core_fn(&code, "'new'/0 = fun").expect("new/0 generated");
    assert!(
        new.contains(PARENT_NEW)
            && new.contains("'id' := Inherited1}~> when")
            && new.contains("call 'maps':'merge'(ParentState, "),
        "Got:\n{new}"
    );
}

#[test]
fn sub_subclass_with_its_own_class_new_keeps_new_declared() {
    let src = concat!(
        "Shape subclass: Circle\n",
        "  field: radius = 0\n",
        "  class new => self new: #{#name => \"c\"}\n",
        "Value subclass: Shape\n",
        "  field: name = \"s\"\n",
    );
    let code = codegen_named(src, "circle");
    let ctor = extract_core_fn(&code, "'class_radius:'/2 = fun")
        .unwrap_or_else(|| panic!("keyword constructor missing:\n{code}"));
    assert!(
        ctor.contains(
            "call 'beamtalk_class_instantiation':'new_declared'(\
             'Circle', 'circle', ['radius'], ~{'radius' => SlotArg0}~)"
        ),
        "Got:\n{ctor}"
    );
}

/// BT-6750: sent to a subclass that inherited it, the constructor builds an
/// instance of that subclass; sent to its own class it builds in place.
#[test]
fn keyword_constructor_builds_the_class_it_was_sent_to() {
    let code = codegen_checked(
        "Value subclass: Point\n  field: y = 0\n  field: x = 0\n",
        "point",
    );
    let ctor = extract_core_fn(&code, "'class_y:x:'/3 = fun").expect("keyword constructor");
    for expected in [
        "case call 'erlang':'element'(2, ClassSelf) of <'Point'> when 'true' -> \
         ~{'$beamtalk_class' => 'Point', 'y' => SlotArg0, 'x' => SlotArg1}~",
        "<ClassName> when 'true' -> \
         call 'beamtalk_class_instantiation':'class_self_new_declared'(\
         ClassName, ['x', 'y'], ~{'y' => SlotArg0, 'x' => SlotArg1}~)",
    ] {
        assert!(ctor.contains(expected), "missing {expected}\nGot:\n{ctor}");
    }
}

/// The special `new/1` shapes (a primitive, `Dictionary`, `List`/`Tuple`) have
/// no validating `new/1`, so they neither define nor export the twin; the
/// export list and the body share one decision (`new_with_args_shape`).
#[test]
fn special_new_shapes_have_no_unchecked_twin() {
    let sources = [
        ("Integer", "Value subclass: Integer\n"),
        ("Dictionary", "Value subclass: Dictionary\n"),
        ("List", "Value subclass: List\n"),
        ("Tuple", "Value subclass: Tuple\n"),
        (
            "opaque native",
            "Object subclass: Blob native: beamtalk_blob\n",
        ),
    ];
    for (class, src) in sources {
        let code = codegen_named(src, "m");
        assert!(
            code.contains("'new'/1 = fun"),
            "{class}: new/1 is generated:\n{code}"
        );
        assert!(
            !code.contains("__new_unchecked"),
            "{class}: no unchecked twin is emitted or exported:\n{code}"
        );
    }
}
