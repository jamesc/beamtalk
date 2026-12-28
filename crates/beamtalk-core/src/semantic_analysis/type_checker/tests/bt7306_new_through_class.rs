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
