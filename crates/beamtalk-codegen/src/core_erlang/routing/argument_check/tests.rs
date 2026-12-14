// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! ADR 0160 decision 3: the declared-type → argument-check table.

use super::*;
use crate::core_erlang::routing::{Guard, rows};

/// The routing rows that have no argument check, and why. A new routing row
/// must either have a guard or be added here, so none falls out of the table
/// unnoticed (decision 3: "every guarded row yields an argument check or is
/// listed as having none").
const ROWS_WITHOUT_A_CHECK: &[(&str, NoArgumentCheck)] = &[
    ("Character", NoArgumentCheck::Character),
    ("ZlibStream", NoArgumentCheck::NoRepresentationTest),
    ("EtsTid", NoArgumentCheck::NoRepresentationTest),
    ("IoDevice", NoArgumentCheck::NoRepresentationTest),
    ("Class", NoArgumentCheck::TaggedClass),
    ("Metaclass", NoArgumentCheck::TaggedClass),
    ("ErlangModule", NoArgumentCheck::TaggedClass),
    ("Supervisor", NoArgumentCheck::TaggedClass),
    ("DynamicSupervisor", NoArgumentCheck::TaggedClass),
];

fn simple(name: &str) -> DeclaredType {
    DeclaredType::simple(name)
}

fn check_of(ty: &DeclaredType) -> std::result::Result<ArgumentCheck, NoArgumentCheck> {
    argument_check_for_type(ty)
}

#[test]
fn every_routing_row_yields_an_argument_check_or_is_listed_as_having_none() {
    for row in rows() {
        match (row.argument_check(), row.guard) {
            (Ok(ArgumentCheck::Guard(guard)), Some(row_guard)) => {
                assert_eq!(guard, row_guard, "{}: the row's own guard", row.class);
            }
            (Err(reason), None) => {
                let listed = ROWS_WITHOUT_A_CHECK
                    .iter()
                    .find(|(class, _)| *class == row.class)
                    .unwrap_or_else(|| {
                        panic!("{}: no guard and not listed as having none", row.class)
                    });
                assert_eq!(listed.1, reason, "{}", row.class);
            }
            other => panic!("{}: inconsistent argument check {other:?}", row.class),
        }
    }
    for (class, _) in ROWS_WITHOUT_A_CHECK {
        assert!(
            rows().iter().any(|row| row.class == *class),
            "{class} is listed as having no check but is not a routing row"
        );
    }
}

#[test]
fn the_decision_3_table_maps_each_declared_type_to_its_guard() {
    let guarded = [
        ("Integer", Guard::Bif("is_integer")),
        ("Float", Guard::Bif("is_float")),
        ("Boolean", Guard::Bif("is_boolean")),
        ("String", Guard::StringTag),
        ("Binary", Guard::BinaryOrStringTag),
        ("Bitstring", Guard::UnalignedBitstring),
        ("Symbol", Guard::Symbol),
        ("List", Guard::Bif("is_list")),
        ("Tuple", Guard::UnreservedTuple),
        ("Dictionary", Guard::UntaggedMap),
        ("Block", Guard::Bif("is_function")),
        ("Pid", Guard::Bif("is_pid")),
        ("Port", Guard::Bif("is_port")),
        ("Reference", Guard::Bif("is_reference")),
        ("Nil", Guard::ExactAtom("nil")),
        ("UndefinedObject", Guard::ExactAtom("nil")),
    ];
    for (name, guard) in guarded {
        assert_eq!(
            check_of(&simple(name)),
            Ok(ArgumentCheck::Guard(guard)),
            "{name}"
        );
    }
    // Generic arguments are not tested: the head alone decides.
    for (ty, guard) in [
        (
            DeclaredType::generic("List", vec![simple("Integer")]),
            Guard::Bif("is_list"),
        ),
        (
            DeclaredType::generic("Block", vec![simple("Integer"), simple("Dynamic")]),
            Guard::Bif("is_function"),
        ),
        (
            DeclaredType::generic("Dictionary", vec![simple("Symbol"), simple("Integer")]),
            Guard::UntaggedMap,
        ),
    ] {
        assert_eq!(check_of(&ty), Ok(ArgumentCheck::Guard(guard)), "{ty:?}");
    }
}

#[test]
fn number_is_defined_once_as_the_union_of_the_integer_and_float_rows() {
    assert_eq!(check_of(&simple("Number")), Ok(ArgumentCheck::Number));
    // `Number` is not a routing row: it is the union of the two rows it names.
    assert!(rows().iter().all(|row| row.class != "Number"));
    assert_eq!(
        argument_check_for_class("Integer"),
        Ok(ArgumentCheck::Guard(Guard::Bif("is_integer")))
    );
    assert_eq!(
        argument_check_for_class("Float"),
        Ok(ArgumentCheck::Guard(Guard::Bif("is_float")))
    );
    // The rendered test (`is_number`) is checked equal to `is_integer orelse
    // is_float` over real terms in `tests::argument_guard_agreement`.
}

#[test]
fn types_with_no_guard_are_listed_with_their_reason() {
    let none = [
        (
            DeclaredType::union(vec![simple("Integer"), simple("Nil")]),
            NoArgumentCheck::Union,
        ),
        (simple("TimeUnit"), NoArgumentCheck::Union),
        (simple("Timeout"), NoArgumentCheck::Union),
        (simple("RestartStrategy"), NoArgumentCheck::Union),
        (simple("Printable"), NoArgumentCheck::Protocol),
        (simple("Comparable"), NoArgumentCheck::Protocol),
        (simple("Character"), NoArgumentCheck::Character),
        (simple("Behaviour"), NoArgumentCheck::Behaviour),
        (simple("Object"), NoArgumentCheck::AnyValue),
        (simple("Dynamic"), NoArgumentCheck::AnyValue),
        (simple("E"), NoArgumentCheck::AnyValue),
        (simple("K"), NoArgumentCheck::AnyValue),
        (DeclaredType::SelfType, NoArgumentCheck::AnyValue),
        (simple("Class"), NoArgumentCheck::TaggedClass),
        (simple("Metaclass"), NoArgumentCheck::TaggedClass),
        (simple("Supervisor"), NoArgumentCheck::TaggedClass),
        (simple("DynamicSupervisor"), NoArgumentCheck::TaggedClass),
        (simple("Actor"), NoArgumentCheck::TaggedClass),
        (simple("Array"), NoArgumentCheck::SealedTaggedValue),
        (simple("Set"), NoArgumentCheck::SealedTaggedValue),
        (simple("DateTime"), NoArgumentCheck::SealedTaggedValue),
        (simple("SomeUserClass"), NoArgumentCheck::NotInTable),
    ];
    for (ty, reason) in none {
        assert_eq!(check_of(&ty), Err(reason), "{ty:?}");
    }
}

#[test]
fn the_unguarded_list_never_shadows_a_guarded_row_or_number() {
    for (name, _) in UNGUARDED_TYPES {
        assert_ne!(*name, "Number");
        // A routing row, guarded or not, answers through `RoutingRow::argument_check`
        // (one entry per class); listing it here would state the reason twice.
        assert!(
            !rows()
                .iter()
                .any(|row| row.class == *name || row.aliases.contains(name)),
            "{name} is a routing row, so RoutingRow::argument_check answers for it, not UNGUARDED_TYPES"
        );
    }
    let mut names: Vec<_> = UNGUARDED_TYPES.iter().map(|(n, _)| *n).collect();
    names.sort_unstable();
    let before = names.len();
    names.dedup();
    assert_eq!(before, names.len(), "UNGUARDED_TYPES has a duplicate name");
}

#[test]
fn per_parameter_facts_exempt_a_parameter_from_the_check() {
    let integer = simple("Integer");
    let number = simple("Number");
    // Checked by default.
    assert_eq!(
        argument_check_for_param(Some(&integer), "index", false),
        Ok(ArgumentCheck::Guard(Guard::Bif("is_integer")))
    );
    // An untyped parameter has no check.
    assert_eq!(
        argument_check_for_param(None, "x", false),
        Err(NoArgumentCheck::AnyValue)
    );
    // `@unchecked` opts out and keeps the declared type elsewhere.
    assert_eq!(
        argument_check_for_param(Some(&integer), "index", true),
        Err(NoArgumentCheck::Unchecked)
    );
    // The ADR 0116 exemption: an `@unchecked` Number is the reflected-hook case.
    assert_eq!(
        argument_check_for_param(Some(&number), "other", true),
        Err(NoArgumentCheck::NumberWithReflectedHooks)
    );
    // A Number that is only used as a primitive number stays guarded.
    assert_eq!(
        argument_check_for_param(Some(&number), "other", false),
        Ok(ArgumentCheck::Number)
    );
    // Rule A: an unused (`_`-prefixed) parameter is not checked.
    assert_eq!(
        argument_check_for_param(Some(&simple("Block")), "_trueBlock", false),
        Err(NoArgumentCheck::Unchecked)
    );
}
