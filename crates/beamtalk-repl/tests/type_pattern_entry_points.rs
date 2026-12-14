// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-6221: every eval entry point lowers a `binding :: Class` pattern against
//! a class hierarchy (BT-6213), so `n :: Number` takes the subclass-aware
//! `valueIsKindOfClass` test instead of an exact class-tag test that an
//! `Integer` never satisfies. The entry points are built through one
//! constructor (`new_eval_generator`); this proves each one reaches it.
//!
//! The runtime answers (`3 match: [n :: Number -> 1; _ -> 0]` is `1`, a
//! non-match is `0`) are pinned end to end in
//! `stdlib/bootstrap-test/type_pattern_class_hierarchy.btscript` (the test
//! expression path) and `tests/repl-protocol/cases/type_pattern_class_hierarchy.btscript`
//! (the REPL path).

use std::collections::HashMap;

use beamtalk_core::ast::{Expression, LiteralComments, PipelineSends};
use beamtalk_core::semantic_analysis::class_hierarchy::ClassHierarchy;
use beamtalk_core::test_helpers::test_support::parse_ok;
use beamtalk_repl::codegen as cg;

/// A pattern on a class with subclasses is a bare kind-of test. A leaf class
/// tests the class tag first and only falls back to kind-of inside that test,
/// so the bare form (`case call ...valueIsKindOfClass`) tells the two apart.
const KIND_OF: &str = "case call 'beamtalk_behaviour_intrinsics':'valueIsKindOfClass'(";

const USER_CLASSES: &str = "\
Value subclass: Bt6221Shape
  area -> Integer => 0

Bt6221Shape subclass: Bt6221Circle
  area -> Integer => 3

Value subclass: Bt6221Unrelated
";

/// One way to compile an eval expression; `hierarchy` is the session's, if the
/// path takes one.
type Compile = fn(&[Expression], &str, Option<&ClassHierarchy>) -> String;

fn exprs(src: &str) -> Vec<Expression> {
    parse_ok(src)
        .expressions
        .iter()
        .map(|s| s.expression.clone())
        .collect()
}

fn repl_single(e: &[Expression], m: &str, _: Option<&ClassHierarchy>) -> String {
    cg::generate_repl_expression(&e[0], m).expect("codegen")
}

fn repl_plain(e: &[Expression], m: &str, _: Option<&ClassHierarchy>) -> String {
    cg::generate_repl_expressions(e, m).expect("codegen")
}

fn repl_index(e: &[Expression], m: &str, _: Option<&ClassHierarchy>) -> String {
    cg::generate_repl_expressions_with_index(e, m, HashMap::new()).expect("codegen")
}

fn repl_traced(e: &[Expression], m: &str, _: Option<&ClassHierarchy>) -> String {
    cg::generate_repl_expressions_traced(e, "x", m, HashMap::new()).expect("codegen")
}

fn test_expression(e: &[Expression], m: &str, _: Option<&ClassHierarchy>) -> String {
    cg::generate_test_expression(&e[0], m).expect("codegen")
}

fn test_expression_verifier(e: &[Expression], m: &str, _: Option<&ClassHierarchy>) -> String {
    cg::generate_test_expression_surfacing_verifier(
        &e[0],
        &PipelineSends::default(),
        &LiteralComments::default(),
        m,
    )
    .expect("codegen")
    .0
}

/// The compiler port's call with no analysis (a stale one after a standalone
/// method merge) — the `None` hierarchy of the production REPL path.
fn repl_verifier_no_hierarchy(e: &[Expression], m: &str, _: Option<&ClassHierarchy>) -> String {
    cg::generate_repl_expressions_surfacing_verifier(
        e,
        &PipelineSends::default(),
        &LiteralComments::default(),
        m,
        HashMap::new(),
        None,
        false,
    )
    .expect("codegen")
    .0
}

fn repl_verifier_hierarchy(e: &[Expression], m: &str, h: Option<&ClassHierarchy>) -> String {
    cg::generate_repl_expressions_surfacing_verifier(
        e,
        &PipelineSends::default(),
        &LiteralComments::default(),
        m,
        HashMap::new(),
        h,
        false,
    )
    .expect("codegen")
    .0
}

fn repl_traced_verifier_hierarchy(e: &[Expression], m: &str, h: Option<&ClassHierarchy>) -> String {
    cg::generate_repl_expressions_traced_surfacing_verifier(
        e,
        &PipelineSends::default(),
        &LiteralComments::default(),
        "x",
        m,
        HashMap::new(),
        h,
        false,
    )
    .expect("codegen")
    .0
}

/// Every path that has no session class hierarchy: the built-in one answers.
const NO_SESSION_HIERARCHY: &[(&str, Compile)] = &[
    ("generate_repl_expression", repl_single),
    ("generate_repl_expressions", repl_plain),
    ("generate_repl_expressions_with_index", repl_index),
    ("generate_repl_expressions_traced", repl_traced),
    ("generate_test_expression", test_expression),
    (
        "generate_test_expression_surfacing_verifier",
        test_expression_verifier,
    ),
    (
        "generate_repl_expressions_surfacing_verifier (None)",
        repl_verifier_no_hierarchy,
    ),
];

/// Every path that takes the session's hierarchy.
const WITH_SESSION_HIERARCHY: &[(&str, Compile)] = &[
    (
        "generate_repl_expressions_surfacing_verifier",
        repl_verifier_hierarchy,
    ),
    (
        "generate_repl_expressions_traced_surfacing_verifier",
        repl_traced_verifier_hierarchy,
    ),
];

fn all_paths() -> impl Iterator<Item = &'static (&'static str, Compile)> {
    NO_SESSION_HIERARCHY.iter().chain(WITH_SESSION_HIERARCHY)
}

fn builtins() -> ClassHierarchy {
    ClassHierarchy::with_builtins()
}

#[track_caller]
fn assert_kind_of(path: &str, code: &str, class: &str) {
    assert!(
        code.contains(KIND_OF) && code.contains(&format!(", '{class}') of")),
        "{path}: `{class}` pattern must lower to a subclass-aware kind-of test; got:\n{code}"
    );
}

#[track_caller]
fn assert_exact(path: &str, code: &str) {
    assert!(
        !code.contains(KIND_OF),
        "{path}: a leaf-class pattern must stay an exact class test; got:\n{code}"
    );
}

#[test]
fn superclass_number_is_kind_of_on_every_path() {
    let e = exprs("3 match: [n :: Number -> 1; _ -> 0]");
    let h = builtins();
    for (path, compile) in all_paths() {
        assert_kind_of(path, &compile(&e, "bt6221_number", Some(&h)), "Number");
    }
}

#[test]
fn superclass_collection_is_kind_of_on_every_path() {
    let e = exprs("#(1, 2) match: [c :: Collection -> 1; _ -> 0]");
    let h = builtins();
    for (path, compile) in all_paths() {
        assert_kind_of(path, &compile(&e, "bt6221_coll", Some(&h)), "Collection");
    }
}

#[test]
fn exact_leaf_class_stays_an_exact_test_on_every_path() {
    let e = exprs("3 match: [n :: Integer -> 1; _ -> 0]");
    let h = builtins();
    for (path, compile) in all_paths() {
        assert_exact(path, &compile(&e, "bt6221_exact", Some(&h)));
    }
}

#[test]
fn non_match_arm_still_falls_through_to_the_wildcard() {
    // "s" is not a Number: the lowering keeps the wildcard arm after the
    // kind-of test, on every path.
    let e = exprs("\"s\" match: [n :: Number -> 1; _ -> 0]");
    let h = builtins();
    for (path, compile) in all_paths() {
        let code = compile(&e, "bt6221_nomatch", Some(&h));
        assert_kind_of(path, &code, "Number");
        assert!(
            code.contains("<_Wildcard@"),
            "{path}: the wildcard arm must remain; got:\n{code}"
        );
    }
}

#[test]
fn user_class_and_subclass_are_kind_of_on_paths_with_a_session_hierarchy() {
    let (h, _) = ClassHierarchy::build(&parse_ok(USER_CLASSES));
    let e = exprs("Bt6221Circle new match: [s :: Bt6221Shape -> 1; _ -> 0]");
    for (path, compile) in WITH_SESSION_HIERARCHY {
        assert_kind_of(path, &compile(&e, "bt6221_user", Some(&h)), "Bt6221Shape");
    }
    // The subclass (a leaf) and the unrelated class stay exact.
    let leaf = exprs("Bt6221Circle new match: [s :: Bt6221Circle -> 1; _ -> 0]");
    let unrelated = exprs("Bt6221Circle new match: [s :: Bt6221Unrelated -> 1; _ -> 0]");
    for (path, compile) in WITH_SESSION_HIERARCHY {
        assert_exact(path, &compile(&leaf, "bt6221_leaf", Some(&h)));
        assert_exact(path, &compile(&unrelated, "bt6221_unrel", Some(&h)));
    }
}
