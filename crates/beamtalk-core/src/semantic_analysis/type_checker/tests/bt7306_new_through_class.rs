// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-7306: a value typed `Class` is some class, so making an instance through
//! it (`(Beamtalk classNamed: #Thing) new`) is not reported as not understood.

use super::common::*;

fn dnus(body: &str) -> Vec<String> {
    type_dnu_messages(&format!(
        "typed Object subclass: Zzfind\n  class run: c :: Class | Nil with: b :: Behaviour -> Object =>\n    {body}\n"
    ))
}

#[test]
fn a_class_found_by_name_makes_instances() {
    for send in ["new", "new: #{}", "spawn", "spawnWith: #{}"] {
        for body in [
            format!("c isNil ifTrue: [^0]\n    c {send}"),
            format!("c ifNil: [0] ifNotNil: [:k | k {send}]"),
            format!("b {send}"),
            // As for any `T | Nil`, the `Nil` is not reported.
            format!("c {send}"),
        ] {
            let found = dnus(&body);
            assert!(found.is_empty(), "{body}: {found:?}");
        }
    }
}

#[test]
fn other_unknown_selectors_are_still_reported() {
    assert_eq!(
        dnus("c isNil ifTrue: [^0]\n    c zzfrobnicate"),
        ["Class does not understand 'zzfrobnicate'"]
    );
}

/// BT-7340: some class has the message on its class side, and the value may be that class.
#[test]
fn a_class_method_of_some_class_is_not_reported() {
    let run = |other: &str, body: &str| {
        type_dnu_messages(&format!(
            "typed Object subclass: Zzfind\n  \
             class run: c :: Class | Nil with: b :: Behaviour -> Object =>\n    {body}\n{other}"
        ))
    };
    let has_it = "Object subclass: Zzother\n  class zzfrobnicate => 1\n";
    let has_all = "Object subclass: Zzproxy\n  class doesNotUnderstand: s args: a => 1\n";
    // An instance method of that name says nothing about a class.
    let on_instances = "Object subclass: Zzother\n  zzfrobnicate => 1\n";
    for (body, class) in [
        ("c isNil ifTrue: [^0]\n    c zzfrobnicate", "Class"),
        ("b zzfrobnicate", "Behaviour"),
        // The member of a union.
        ("c zzfrobnicate", "Class"),
    ] {
        for other in [has_it, has_all] {
            let found = run(other, body);
            assert!(found.is_empty(), "{body} with {other}: {found:?}");
        }
        for other in ["", on_instances] {
            let found = run(other, body);
            assert_eq!(found.len(), 1, "{body} with {other}: {found:?}");
            assert!(
                found[0].contains(class) && found[0].contains("does not understand 'zzfrobnicate'"),
                "{body} with {other}: {found:?}"
            );
        }
    }
}
