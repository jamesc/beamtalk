// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-4415: a guard-style `^` (one inside an inlined conditional at the
//! method's top level) compiles as a direct return — no non-local-return
//! frame (`make_ref`, `try`, `throw`) — for every method kind, while a `^`
//! inside a real closure keeps it. `stdlib/test/guard_return_test.bt`
//! checks the runtime behaviour, state threading included.

use super::*;

fn assert_no_nlr_frame(code: &str) {
    for marker in ["make_ref", "NlrToken"] {
        assert!(
            !code.contains(marker),
            "guard-style `^` must not set up an NLR frame (found {marker}):\n{code}"
        );
    }
}

#[test]
fn canonical_class_side_guard_has_no_try() {
    let code = codegen_checked(
        "Object subclass: Canon\n\
         \x20 class sealed canon: bytes :: Binary -> Binary =>\n\
         \x20   (bytes class) name =:= #Binary ifTrue: [^bytes]\n\
         \x20   Binary fromIolist: bytes\n",
        "guards",
    );
    assert_no_nlr_frame(&code);
    assert!(
        !code.contains("beamtalk_guard_return"),
        "`=:=` is a Boolean by construction, so the condition needs no helper:\n{code}"
    );
}

#[test]
fn object_method_guard_has_no_try() {
    let code = codegen_checked(
        "Object subclass: G\n\
         \x20 sign: x =>\n\
         \x20   x > 0 ifTrue: [^1]\n\
         \x20   x < 0 ifTrue: [^-1]\n\
         \x20   0\n",
        "guards",
    );
    assert_no_nlr_frame(&code);
    assert_eq!(
        code.matches("call 'beamtalk_guard_return':'if_true'")
            .count(),
        2,
        "`x > 0` may answer a non-Boolean, so each guard's condition goes \
         through the helper:\n{code}"
    );
}

/// The rest of the method is the second arm of a rewritten guard's `case`,
/// whose condition is decided: there is no non-Boolean clause with another copy
/// of it (BT-7056), whether or not the rest writes state or locals.
#[test]
fn the_rest_after_guards_is_compiled_once() {
    for (kind, class, rest) in [
        ("pure", "Object subclass: G", "#theRest"),
        (
            "actor",
            "Actor subclass: G\n  state: n = 0",
            "self.n := #theRest",
        ),
        ("local", "Object subclass: G", "y := #theRest. y"),
    ] {
        let code = codegen_checked(
            &format!(
                "{class}\n\
                 \x20 go: x =>\n\
                 \x20   x > 0 ifTrue: [^1]\n\
                 \x20   x < 0 ifFalse: [^2]\n\
                 \x20   x ifTrue: [^3]\n\
                 \x20   {}\n",
                rest.replace(". ", "\n    ")
            ),
            "guards",
        );
        assert_no_nlr_frame(&code);
        assert_eq!(
            code.matches("call 'beamtalk_guard_return':'if_").count(),
            3,
            "{kind}:\n{code}"
        );
        assert_eq!(code.matches("'theRest'").count(), 1, "{kind}:\n{code}");
    }
}

#[test]
fn value_method_guard_has_no_try() {
    let code = codegen_checked(
        "Value subclass: V\n\
         \x20 state: n :: Integer = 0\n\
         \x20 clamp: x :: Integer =>\n\
         \x20   x < 0 ifTrue: [^self]\n\
         \x20   x ifNil: [^self]\n\
         \x20   self withN: x\n",
        "guards",
    );
    assert_no_nlr_frame(&code);
}

#[test]
fn actor_method_guard_has_no_try() {
    let code = codegen_checked(
        "Actor subclass: A\n\
         \x20 state: count :: Integer = 0\n\
         \x20 bump: x :: Integer =>\n\
         \x20   self.count := self.count + 1\n\
         \x20   x > 10 ifTrue: [^#big]\n\
         \x20   self.count := self.count + x\n\
         \x20   #small\n",
        "guards",
    );
    assert_no_nlr_frame(&code);
}

#[test]
fn expect_directive_in_absorbed_statements_compiles() {
    // The statements after a guard move into its falling branch, a
    // statement-level `@expect` directive with them.
    let code = codegen_checked(
        "Actor subclass: E\n\
         \x20 state: value = 0\n\
         \x20 bump => self.value := self.value + 1\n\
         \x20 bumpIfPositive: n :: Integer =>\n\
         \x20   n <= 0 ifTrue: [^\"skipped\"]\n\
         \x20   @expect lint \"trailing ^ under test\"\n\
         \x20   ^self bump\n",
        "guards",
    );
    assert_no_nlr_frame(&code);
}

#[test]
fn typed_comparison_guard_needs_no_helper() {
    // BT-4452: a literal left operand and a proven numeric right one lower
    // `0 < 5` to a bare BIF, a Boolean by construction, so the condition
    // needs no helper.
    let code = codegen_checked(
        "Object subclass: G\n\
         \x20 sign: x :: Integer =>\n\
         \x20   0 < 5 ifTrue: [^1]\n\
         \x20   0 > 2.5 ifTrue: [^-1]\n\
         \x20   x\n",
        "guards",
    );
    assert_no_nlr_frame(&code);
    assert!(!code.contains("beamtalk_guard_return"), "{code}");
}

#[test]
fn literal_receiver_guard_with_an_unproven_right_operand_is_decided_by_the_helper() {
    // ADR 0116 § Addendum (BT-5176): `0 < x` tests `x` (declared, so tested,
    // not trusted) and sends a non-number its reflected hook, which may
    // answer a non-Boolean. The guard stays a direct return, its condition
    // decided by `beamtalk_guard_return` as on a declared receiver.
    let code = codegen_checked(
        "Object subclass: G\n\
         \x20 sign: x :: Integer =>\n\
         \x20   0 < x ifTrue: [^1]\n\
         \x20   0 > x ifTrue: [^-1]\n\
         \x20   0\n",
        "guards",
    );
    assert_no_nlr_frame(&code);
    assert!(
        code.contains("'send_number_comparison'(")
            && code.contains("call 'beamtalk_guard_return':'if_true'"),
        "{code}"
    );
}

#[test]
fn declared_param_guard_clause_keeps_the_direct_return() {
    // BT-4823: `x :: Integer` is only declared, so `x > 0` carries a kind
    // guard and its dispatching arm may answer a non-Boolean. The guard
    // clause is still a direct return, with the condition decided by
    // `beamtalk_guard_return`, even though `^self one` has effects.
    let code = codegen_checked(
        "Object subclass: G\n\
         \x20 class sealed one => 1\n\
         \x20 class sealed guard: x :: Integer =>\n\
         \x20   x > 0 ifTrue: [^self one]\n\
         \x20   2\n",
        "guards",
    );
    assert_no_nlr_frame(&code);
    assert!(
        code.contains("call 'erlang':'is_number'(")
            && code.contains("call 'beamtalk_guard_return':'if_true'"),
        "{code}"
    );
}

#[test]
fn declared_param_two_branch_and_tail_guards_keep_their_frame() {
    // Not a Boolean by construction, and no helper decides a two-branch
    // conditional: the frame stays (BT-4823).
    let code = codegen_checked(
        "Value subclass: W\n\
         \x20 field: n :: Integer = 0\n\
         \x20 clamp: x :: Integer =>\n\
         \x20   x > 100 ifTrue: [^self withN: 100] ifFalse: [self withN: x]\n",
        "guards",
    );
    assert!(code.contains("make_ref"), "{code}");
}

#[test]
fn guard_with_effectful_return_on_non_boolean_receiver_keeps_its_frame() {
    // `self withN: 0` would run outside the receiver's own `ifTrue:` once
    // rewritten, so only a Boolean by construction may take this shape.
    let code = codegen_checked(
        "Value subclass: W\n\
         \x20 field: n :: Integer = 0\n\
         \x20 clamp: x =>\n\
         \x20   x < 0 ifTrue: [^self withN: 0]\n\
         \x20   self withN: x\n",
        "guards",
    );
    assert!(code.contains("make_ref"), "{code}");
}

#[test]
fn guard_with_effectful_return_on_typed_comparison_has_no_frame() {
    // BT-4452: with a literal left operand and a proven numeric right one,
    // `0 > 1` is a bare BIF, so the effectful `^self withN: 0` (and every
    // other guard shape) is exact as rewritten.
    let code = codegen_checked(
        "Value subclass: W\n\
         \x20 field: n :: Integer = 0\n\
         \x20 clamp: x :: Integer =>\n\
         \x20   0 > 1 ifTrue: [^self withN: 0]\n\
         \x20   100 < $a ifTrue: [^self withN: 100] ifFalse: [self withN: x]\n",
        "guards",
    );
    assert_no_nlr_frame(&code);
    assert!(!code.contains("beamtalk_guard_return"), "{code}");
}

#[test]
fn literal_receiver_two_branch_guard_with_an_unproven_right_operand_keeps_its_frame() {
    // ADR 0116 § Addendum (BT-5176): `100 < x` is no longer a Boolean by
    // construction, and no helper decides a two-branch conditional whose
    // values have effects, so the frame stays, as on a declared receiver.
    let code = codegen_checked(
        "Value subclass: W\n\
         \x20 field: n :: Integer = 0\n\
         \x20 clamp: x :: Integer =>\n\
         \x20   0 > x ifTrue: [^self withN: 0]\n\
         \x20   100 < x ifTrue: [^self withN: 100] ifFalse: [self withN: x]\n",
        "guards",
    );
    assert!(code.contains("make_ref"), "{code}");
}

#[test]
fn untyped_receiver_guard_is_decided_by_the_helper() {
    // BT-4244: a receiver that is not a Boolean may implement `ifTrue:`
    // itself and must still be sent it, with a block that returns from the
    // method; `beamtalk_guard_return` does that without an NLR frame.
    let code = codegen_checked(
        "Object subclass: U\n\
         \x20 sign: x =>\n\
         \x20   x ifFalse: [^1]\n\
         \x20   0\n",
        "guards",
    );
    assert_no_nlr_frame(&code);
    assert!(
        code.contains("call 'beamtalk_guard_return':'if_false'"),
        "{code}"
    );
}

#[test]
fn closure_nlr_keeps_its_frame() {
    let code = codegen_checked(
        "Object subclass: F\n\
         \x20 find: x in: items =>\n\
         \x20   x isNil ifTrue: [^nil]\n\
         \x20   items do: [:e | e =:= x ifTrue: [^e]]\n\
         \x20   nil\n",
        "guards",
    );
    assert!(
        code.contains("call 'erlang':'throw'") && code.contains("make_ref"),
        "a `^` inside a `do:` closure still needs the NLR frame:\n{code}"
    );
}

#[test]
fn reflected_source_keeps_the_guard_as_written() {
    let src = "Object subclass: G\n\
               \x20 sign: x :: Integer =>\n\
               \x20   x > 0 ifTrue: [^1]\n\
               \x20   0\n";
    let code = codegen_checked(src, "guards");
    assert_no_nlr_frame(&code);
    let (module, _) = parse_normalised(src);
    let code = crate::core_erlang::generate_module(
        &module,
        crate::core_erlang::CodegenOptions::new("guards").with_source(src),
    )
    .expect("codegen should succeed");
    let source = "sign: x :: Integer =>\n  x > 0 ifTrue: [^1]\n  0";
    assert!(
        code.contains(&super::paren_transparency::source_entry("sign:", source)),
        "the method's reflected source is its text as written:\n{code}"
    );
}

#[test]
fn xref_pairs_receiver_types_with_the_sends_as_written() {
    // An `ifFalse:` guard's rewrite swaps the branch order; xref must still
    // pair each send with its own receiver.
    let code = codegen_checked(
        "Object subclass: X\n\
         \x20 m: x =>\n\
         \x20   x == 1 ifFalse: [^3 printString]\n\
         \x20   \"abc\" size\n",
        "guards",
    );
    assert_no_nlr_frame(&code);
    for (selector, recv_type) in [("printString", "Integer"), ("size", "String")] {
        let row = format!("'selector' => '{selector}', 'line' => ");
        let at = code
            .find(&row)
            .unwrap_or_else(|| panic!("no xref row for {selector}:\n{code}"));
        let rest = &code[at..];
        let row_end = rest.find("}~").expect("row end");
        assert!(
            rest[..row_end].contains(&format!("'recv_type' => '{recv_type}'")),
            "{selector} must carry recv_type {recv_type}: {}",
            &rest[..row_end]
        );
    }
}

#[test]
fn typed_comparison_guard_on_every_method_kind_has_no_frame() {
    // BT-4452: class-side and a String-literal left operand both lower the
    // comparison bare, so every guard shape compiles as a direct return. A
    // number literal receiver needs a proven right operand too (ADR 0116
    // § Addendum, BT-5176); with a declared one the helper decides it.
    let class_side = codegen_checked(
        "Object subclass: K\n\
         \x20 class sealed one => 1\n\
         \x20 class sealed pick: x :: Integer =>\n\
         \x20   0 < 1 ifTrue: [^self one]\n\
         \x20   x\n",
        "guards",
    );
    assert_no_nlr_frame(&class_side);
    assert!(
        !class_side.contains("beamtalk_guard_return"),
        "{class_side}"
    );
    let class_side_tested = codegen_checked(
        "Object subclass: K\n\
         \x20 class sealed one => 1\n\
         \x20 class sealed pick: x :: Integer =>\n\
         \x20   0 < x ifTrue: [^self one]\n\
         \x20   2\n",
        "guards",
    );
    assert_no_nlr_frame(&class_side_tested);
    assert!(
        class_side_tested.contains("beamtalk_guard_return"),
        "{class_side_tested}"
    );

    let literal_left = codegen_checked(
        "Object subclass: L\n\
         \x20 pick: s =>\n\
         \x20   \"m\" < s ifTrue: [^s size]\n\
         \x20   0\n",
        "guards",
    );
    assert_no_nlr_frame(&literal_left);
    assert!(
        !literal_left.contains("beamtalk_guard_return"),
        "{literal_left}"
    );
}

#[test]
fn shadowed_typed_parameter_guard_is_decided_by_the_helper() {
    // A block parameter named like the typed parameter makes the name
    // untrusted (`trusted_param_types`), but the type checker knows scopes, so
    // `x > 0` is still a comparison on an `Integer` (BT-7107).
    let code = codegen_checked(
        "Object subclass: S\n\
         \x20 pick: x :: Integer =>\n\
         \x20   x > 0 ifTrue: [^x abs]\n\
         \x20   x ifNotNil: [:x | x]\n",
        "guards",
    );
    assert_no_nlr_frame(&code);
    assert!(
        code.contains("call 'beamtalk_guard_return':'if_true'"),
        "{code}"
    );
}

#[test]
fn dispatched_typed_comparison_is_reported() {
    // BT-4452: a recorded typed comparison that any lowering dispatched (or
    // none lowered) is reported, so the driver refuses the compile.
    use crate::core_erlang::guard_returns::MethodKey;
    let module = parse_normalised("Object subclass: R\n  m: x :: Integer => x > 0\n").0;
    let method = &module.classes[0].methods[0];
    let key = (MethodKey::of(method), Span::new(0, 1));
    let mut generator = CoreErlangGenerator::new("test");
    generator
        .guard_rewrite
        .boolean_comparisons
        .insert(key.clone());
    assert_eq!(
        generator.unconfirmed_boolean_comparisons(),
        vec![key.clone()]
    );
    generator
        .boolean_comparison_lowerings
        .insert(key.clone(), true);
    assert!(generator.unconfirmed_boolean_comparisons().is_empty());
    generator
        .boolean_comparison_lowerings
        .insert(key.clone(), false);
    assert_eq!(generator.unconfirmed_boolean_comparisons(), vec![key]);
}

#[test]
fn same_file_extension_guard_compiles() {
    // A same-file `X >> m` is folded into X (BT-4721) and lowered like a body
    // method; before BT-4452 its recorded guards made the compile fail.
    codegen_checked(
        "Object subclass: X\n  n => 1\nX >> pick: x =>\n    x > 0 ifTrue: [^1]\n    2\n",
        "guards",
    );
}

#[test]
fn same_file_extension_guard_is_not_recorded() {
    // BT-4497: the exclusion is made at record time, so the guard-return
    // checks stay fail-closed for every method the module does lower.
    let mut module = parse_normalised(
        "Object subclass: X\n  n => 1\nX >> pick: x =>\n    x > 0 ifTrue: [^1]\n    2\n",
    )
    .0;
    let rewrite = crate::core_erlang::guard_returns::rewrite_guard_returns(
        &mut module,
        crate::core_erlang::guard_types::GuardTypes {
            type_map: &beamtalk_core::semantic_analysis::TypeMap::new(),
            hierarchy: &beamtalk_core::semantic_analysis::ClassHierarchy::with_builtins(),
            inferred_returns: &std::collections::HashMap::new(),
        },
    );
    assert!(rewrite.bodies.is_empty());
    assert!(rewrite.conditions.is_empty());
    assert!(rewrite.boolean_comparisons.is_empty());
}

#[test]
fn and_or_guard_of_booleans_has_no_frame() {
    // BT-4496: an inlined `and:`/`or:` of Booleans by construction (here
    // `=:=`, `==` and literal-receiver comparisons) is a Boolean, so every guard shape
    // on it compiles as a direct return with no helper.
    let code = codegen_checked(
        "Value subclass: A\n\
         \x20 field: n :: Integer = 0\n\
         \x20 clamp: x :: Integer =>\n\
         \x20   (0 > 1 or: [100 < 2.5]) ifTrue: [^self withN: 0]\n\
         \x20   (x =:= 5 and: [x == 5]) ifTrue: [^self withN: 5] ifFalse: [self withN: x]\n",
        "guards",
    );
    assert_no_nlr_frame(&code);
    assert!(!code.contains("beamtalk_guard_return"), "{code}");
}

#[test]
fn and_guard_with_non_boolean_operand_keeps_its_frame() {
    let code = codegen_checked(
        "Value subclass: A\n\
         \x20 field: n :: Integer = 0\n\
         \x20 pick: x =>\n\
         \x20   (x =:= 0 and: [x foo]) ifTrue: [^self withN: 0]\n\
         \x20   self withN: 1\n",
        "guards",
    );
    assert!(code.contains("make_ref"), "{code}");
}

// BT-4998: `c ifTrue: [^a] ifFalse: [^b]` in tail position on a receiver that
// is not a Boolean by construction, with effect-free values. The Boolean arms
// return plainly; a non-Boolean receiver is still sent the selector as
// written, through `beamtalk_guard_return:two_branch/3`, which owns the
// frame, so the method has none.

#[test]
fn two_branch_tail_returns_have_no_frame_on_every_method_kind() {
    for (label, src) in [
        (
            "object",
            "Object subclass: T\n\
             \x20 both: x => x ifTrue: [^#yes] ifFalse: [^#no]\n",
        ),
        (
            "class-side",
            "Object subclass: T\n\
             \x20 class both: x => x ifTrue: [^#yes] ifFalse: [^#no]\n",
        ),
        (
            "value",
            "Value subclass: T\n\
             \x20 both: x => x ifTrue: [^#yes] ifFalse: [^#no]\n",
        ),
        (
            "actor",
            "Actor subclass: T\n\
             \x20 state: n = 0\n\
             \x20 both: x =>\n\
             \x20   self.n := self.n + 1\n\
             \x20   x ifTrue: [^#yes] ifFalse: [^#no]\n",
        ),
    ] {
        let code = codegen_checked(src, "guards");
        assert_no_nlr_frame(&code);
        assert!(
            !code.contains("call 'erlang':'throw'"),
            "{label}: no throw for the `^`:\n{code}"
        );
        assert!(
            code.contains("call 'beamtalk_guard_return':'two_branch'"),
            "{label}: the non-Boolean arm goes through the helper:\n{code}"
        );
        assert!(
            code.contains("'ifTrue:ifFalse:'"),
            "{label}: the selector as written is sent:\n{code}"
        );
    }
}

#[test]
fn two_branch_tail_if_false_if_true_sends_the_selector_as_written() {
    let code = codegen_checked(
        "Object subclass: T\n\
         \x20 both: x => x ifFalse: [^1] ifTrue: [^2]\n",
        "guards",
    );
    assert_no_nlr_frame(&code);
    assert!(
        code.contains("call 'beamtalk_guard_return':'two_branch'")
            && code.contains("'ifFalse:ifTrue:'"),
        "{code}"
    );
}

#[test]
fn two_branch_tail_nested_in_an_inlined_conditional_has_no_frame() {
    let code = codegen_checked(
        "Object subclass: T\n\
         \x20 nested: x inner: y =>\n\
         \x20   x =:= 1 ifTrue: [y ifTrue: [^1] ifFalse: [^2]] ifFalse: [^3]\n",
        "guards",
    );
    assert_no_nlr_frame(&code);
    assert!(
        code.contains("call 'beamtalk_guard_return':'two_branch'"),
        "{code}"
    );
}

#[test]
fn two_branch_tail_on_a_boolean_by_construction_needs_no_helper() {
    let code = codegen_checked(
        "Object subclass: T\n\
         \x20 both: x => x =:= 1 ifTrue: [^#yes] ifFalse: [^#no]\n",
        "guards",
    );
    assert_no_nlr_frame(&code);
    assert!(!code.contains("beamtalk_guard_return"), "{code}");
}

#[test]
fn two_branch_tail_with_a_send_value_keeps_its_frame() {
    // The residue BT-4998 leaves for the owner (options A/B): a value with a
    // send is evaluated inside the block a non-Boolean receiver calls, which
    // the helper cannot do without a closure and a frame.
    let code = codegen_checked(
        "Object subclass: T\n\
         \x20 foo: n => n\n\
         \x20 both: x => x ifTrue: [^self foo: 1] ifFalse: [^self foo: 2]\n",
        "guards",
    );
    assert!(code.contains("make_ref"), "{code}");
}

#[test]
fn two_branch_tail_with_a_non_tail_conditional_keeps_its_frame() {
    // Not in tail position: the receiver's answer is not the method's result.
    let code = codegen_checked(
        "Object subclass: T\n\
         \x20 both: x =>\n\
         \x20   x ifTrue: [^#yes] ifFalse: [^#no]\n\
         \x20   #unreachable\n",
        "guards",
    );
    assert!(code.contains("make_ref"), "{code}");
}

#[test]
fn two_branch_tail_with_a_class_reference_keeps_its_frame() {
    // At the REPL prompt a class reference is a registry lookup that raises
    // `class_not_found`, so the rewrite does not take one as a plain value;
    // the helper evaluates both values before sending, which would move that
    // error ahead of the receiver's own `does_not_understand`.
    let code = codegen_checked(
        "Object subclass: T\n\
         \x20 both: x => x ifTrue: [^Object] ifFalse: [^nil]\n",
        "guards",
    );
    assert!(code.contains("make_ref"), "{code}");
    assert!(!code.contains("two_branch"), "{code}");
}

// ─── BT-7107: a condition the type checker types `Boolean` ──────────────

/// The method kinds a guard is compiled in: the class header, the prefix of a
/// method line, and a name for failures.
const METHOD_KINDS: [(&str, &str, &str); 4] = [
    (
        "sealed Value subclass: K\n  field: a :: Integer = 0",
        "",
        "value",
    ),
    ("sealed Object subclass: K", "", "object"),
    ("Actor subclass: K\n  state: a :: Integer = 0", "", "actor"),
    ("sealed Value subclass: K", "class ", "class side"),
];

fn in_every_method_kind(body: &str, check: impl Fn(&str, &str)) {
    for (header, prefix, kind) in METHOD_KINDS {
        let body = body.replace('\n', "\n    ");
        let code = codegen_checked(
            &format!(
                "{header}\n  {prefix}test: n :: Integer -> Boolean => n > 0\n  \
                 {prefix}again: n :: Integer -> Integer =>\n    {body}\n"
            ),
            "guards",
        );
        check(kind, &code);
    }
}

#[test]
fn guard_on_a_typed_condition_returning_a_self_send_has_no_frame() {
    for body in [
        // A local the checker infers an `Integer`.
        "m := n - 1\nm >= 0 ifTrue: [^self again: m]\n0",
        // A self-send declared `-> Boolean`.
        "(self test: n) ifTrue: [^self again: n - 1]\n0",
        "(self test: n) ifFalse: [^self again: n - 1]\n0",
        // A local holding one, and statements before the `^`.
        "ok := self test: n\nok ifTrue: [\n  self test: 1\n  ^self again: n - 1\n]\n0",
        // Several guards in a row.
        "m := n - 1\nm > 9 ifTrue: [^self again: m]\n(self test: m) ifTrue: [^self again: m]\n0",
        // `and:` of both kinds.
        "m := n - 1\n((self test: n) and: [m > 0]) ifTrue: [^self again: m]\n0",
    ] {
        in_every_method_kind(body, |kind, code| {
            for marker in ["make_ref", "NlrToken", "'throw'("] {
                assert!(!code.contains(marker), "{kind}: {marker} in {body}\n{code}");
            }
            assert!(
                code.contains("call 'beamtalk_guard_return':'if_"),
                "a non-Boolean condition is still sent the guard's selector \
                 ({kind}): {body}\n{code}"
            );
        });
    }
}

#[test]
fn guard_beside_a_destructuring_assignment_has_no_frame() {
    for body in [
        "{a, b} := {n, 1}\nn > 0 ifTrue: [^self again: a - b]\nb",
        "n > 0 ifTrue: [^self again: n - 1]\n{a, b} := {n, 1}\na + b",
        "#[a, b] := #[n, 1]\na > 0 ifTrue: [^1]\n#[c, d] := #[b, 1]\nc + d",
    ] {
        in_every_method_kind(body, |kind, code| {
            assert!(!code.contains("make_ref"), "{kind}: {body}\n{code}");
        });
    }
}

#[test]
fn destructuring_a_name_bound_before_the_guard_keeps_the_frame() {
    // As for a plain assignment, `b` would become an outer local of the
    // falling branch (ADR 0131).
    in_every_method_kind(
        "b := 1\nn > 0 ifTrue: [^self again: n - 1]\n{a, b} := {n, b}\na + b",
        |kind, code| assert!(code.contains("make_ref"), "{kind}:\n{code}"),
    );
}

/// BT-7117: the guard's block and the statements after it each have a local
/// `m` of their own.
#[test]
fn guard_whose_block_has_a_local_of_the_same_name_has_no_frame() {
    for body in [
        "n > 0 ifTrue: [\n  m := n - 1\n  ^self again: m\n]\nm := n + 1\nm",
        "n > 9 ifTrue: [\n  m := n - 1\n  ^self again: m\n]\nm := n + 1\n\
         (self test: m) ifTrue: [\n  k := m - 1\n  ^self again: k\n]\nk := m\nk",
        "n > 0 ifTrue: [\n  {a, b} := {n, 1}\n  ^self again: a - b\n]\n{a, b} := {n, 1}\na + b",
    ] {
        in_every_method_kind(body, |kind, code| {
            assert!(!code.contains("make_ref"), "{kind}: {body}\n{code}");
        });
    }
}

/// BT-7117: `#a` answers a selector as `Symbol` does, so a condition on a value
/// typed by single symbols is a declared `Boolean`.
#[test]
fn guard_on_a_value_typed_by_single_symbols_has_no_frame() {
    for declared in ["#a | #b | Nil", "#a | Nil", "#a | #b", "Symbol | Nil"] {
        for (header, prefix, kind) in METHOD_KINDS {
            let code = codegen_checked(
                &format!(
                    "{header}\n  {prefix}run: n => n\n  \
                     {prefix}go: s :: {declared} =>\n    s isNil ifTrue: [\n      \
                     self run: 1\n      ^2\n    ]\n    self run: 3\n"
                ),
                "guards",
            );
            assert!(!code.contains("make_ref"), "{kind}: {declared}\n{code}");
        }
    }
}

#[test]
fn return_from_a_real_block_keeps_the_frame_beside_typed_guards() {
    in_every_method_kind(
        "m := n - 1\nm >= 0 ifTrue: [^self again: m]\n#(1, 2) do: [:e | e > n ifTrue: [^e]]\n0",
        |kind, code| assert!(code.contains("make_ref"), "{kind}:\n{code}"),
    );
}

#[test]
fn untyped_condition_with_an_effectful_return_keeps_the_frame() {
    // Ordinary code may answer a non-Boolean from an untyped send, and its
    // `ifTrue:` runs the block's effects inside itself (BT-4244).
    for body in [
        "x > 0 ifTrue: [^self other: x]\n    0",
        "x foo ifTrue: [^self other: x]\n    0",
        "(x > 0 and: [x foo]) ifTrue: [^self other: x]\n    0",
        "n < x ifTrue: [^self other: x]\n    0",
        "m := n - 1\n    m < x ifTrue: [^self other: x]\n    0",
        "((self test: n) and: [x foo]) ifTrue: [^self other: x]\n    0",
    ] {
        let code = codegen_checked(
            &format!(
                "Object subclass: U\n  test: n -> Boolean => n == 1\n  other: x => x\n  \
                 pick: x with: n :: Integer =>\n    {body}\n"
            ),
            "guards",
        );
        assert!(code.contains("make_ref"), "{body}\n{code}");
    }
}

#[test]
fn condition_typed_by_an_undeclared_return_type_keeps_the_frame() {
    // A subclass may override an unannotated `ready` with a method that
    // answers a non-Boolean, and breaks no declaration: the block's effects
    // must still run inside that receiver's own `ifTrue:`.
    for body in [
        "self ready ifTrue: [^self run]\n    0",
        "r := self ready\n    r ifTrue: [^self run]\n    0",
        "r := false\n    self all do: [:e | r := e > 1]\n    r ifTrue: [^self run]\n    0",
        "self size > 2 ifTrue: [^self run]\n    0",
        "(self run; ready) ifTrue: [^self run]\n    0",
    ] {
        let code = |annotation: &str, all: &str| {
            codegen_checked(
                &format!(
                    "Object subclass: U\n  ready{annotation} => true\n  size{all} => 3\n  \
                     all => #(1, 2)\n  run => 1\n  go =>\n    {body}\n"
                ),
                "guards",
            )
        };
        assert!(code("", "").contains("make_ref"), "{body}");
        if !body.contains("self all") && !body.contains(';') {
            assert_no_nlr_frame(&code(" -> Boolean", " -> Integer"));
        }
    }
}

#[test]
fn undeclared_methods_that_decide_no_condition_do_not_matter() {
    // `log:` and `run` are not annotated, but no condition depends on them.
    let code = codegen_checked(
        "Object subclass: U\n  ready -> Boolean => true\n  log: x => true\n  run => 1\n  \
         go =>\n    self log: 1\n    self ready ifTrue: [\n      self log: 2\n      ^self run\n    ]\n    self run\n",
        "guards",
    );
    assert_no_nlr_frame(&code);
}

#[test]
fn condition_of_a_guessed_boolean_type_keeps_the_frame() {
    // A union with nil, a `Dynamic` and an answer from Erlang are not proved
    // to be Booleans.
    for (case, method) in [
        (
            "a union with nil, declared",
            "go: b :: Boolean | Nil =>\n    b ifTrue: [^self run: 1]\n    0",
        ),
        (
            "a union with nil, answered",
            "go: n :: Integer =>\n    (self maybe: n) ifTrue: [^self run: 1]\n    0",
        ),
        (
            "a Dynamic, tested in a guard around it",
            "go: x :: Dynamic =>\n    (x isKindOf: Boolean) ifTrue: [x ifTrue: [^self run: 1]]\n    0",
        ),
        (
            "an Erlang answer",
            "go: x =>\n    (Erlang erlang is_integer: x) ifTrue: [^self run: 1]\n    0",
        ),
        (
            "an Erlang answer in an annotated local",
            "go: x =>\n    ok :: Boolean := Erlang erlang binary_to_term: x\n    ok ifTrue: [^self run: 1]\n    0",
        ),
    ] {
        let code = codegen_checked(
            &format!(
                "sealed Object subclass: U\n  run: n => n\n  \
                 maybe: n :: Integer -> Boolean | Nil => n > 0 ifTrue: [true] ifFalse: [nil]\n  \
                 {method}\n"
            ),
            "guards",
        );
        assert!(code.contains("make_ref"), "{case}\n{code}");
    }
}

#[test]
fn unchecked_or_narrowed_condition_is_decided_by_the_helper() {
    // Typed `Boolean` by an annotation nothing checks, and by the answer to
    // the sealed `isKindOf:`: the first may be wrong, and neither is trusted
    // with a bare `case`.
    for method in [
        "go: x :: Boolean -> Integer @unchecked(x) =>\n    x ifTrue: [^self run: 1]\n    0",
        "go: x :: Dynamic =>\n    (x isKindOf: Boolean) ifFalse: [^0]\n    x ifTrue: [^self run: 1]\n    0",
    ] {
        let code = codegen_checked(
            &format!("sealed Object subclass: U\n  run: n => n\n  {method}\n"),
            "guards",
        );
        assert_no_nlr_frame(&code);
        assert!(
            code.contains("call 'beamtalk_guard_return':'if_true'("),
            "{method}\n{code}"
        );
    }
}

/// The ways the rest of a method can introduce the local `a`.
const INTRODUCTIONS: &[&str] = &[
    "a := n",
    "{a, b} := {n, 2}. a := a + b",
    "#[a, b] := #[n, 2]. a := a + b",
    "#(a | b) := #(n, 2). a := a + b size",
    "a := n match: [a -> a + 1]",
    "a := n match: [a when: [a > 2] -> a; _ -> 0]",
    "a := {n, 2} match: [{a, b} -> a + b; _ -> 0]",
    "{a, b} := n match: [a -> {a, 1}]. a := a + b",
    "{a, b} := n match: [b -> {b, 1}]. a := a + b",
    "b := a := n",
    "b := (a := n) + 1. a := a + b",
    "b := n max: (a := n). a := a + b",
    "b := #[(a := n), 2]. a := a + b size",
    "(a := n) > 0 ifTrue: [n]",
    "(a := n) match: [b -> b]",
    "{b, c} := {(a := n), 2}. a := a + b + c",
    "b := [a := n. a := a + 1. a] value. a := b",
    "n > 0 ifTrue: [a := n. a := a + 1]. a := n",
    "n > 0 ifTrue: [{a, b} := {n, 1}. 1 to: 2 do: [:i | a := a + i]]. a := n",
    "#(1, 2) do: [:x | a := x. 1 to: 2 do: [:i | a := a + i]]. a := n",
    "[a := n. a := a + 1] ensure: [n]. a := n",
    "b := c := (a := n). a := a + b + c",
    "b := self max: n with: (a := n). a := a + 1",
];

/// Statements that read, write or shadow `a`, in every frame a statement of
/// the rest can open.
const USES: [&str; 16] = [
    "a := a + 1",
    "{a, c} := {a, 1}. a := a + c",
    "a := a match: [a -> a + 1]",
    "c := a match: [a -> a + 1]. a := a + c",
    "1 to: 3 do: [:i | a := a + i]",
    "[a < 9] whileTrue: [a := a + 1]",
    "#(1, 2) do: [:x | {c, d} := {x, 1}. a := a + c + d]",
    "#(1, 2) do: [:x | {c, d} := {x, 1}. 1 to: 2 do: [:i | c := c + i]. a := a + c + d]",
    "#(1, 2) do: [:x | c := x match: [c -> c + 1]. a := a + c]",
    "c := #(1, 2) collect: [:a | a + 1]. a := a + c size",
    "a := #(1, 2) inject: a into: [:a :x | a + x]",
    "a > 2 ifTrue: [a := a + 1]",
    "a > 2 ifTrue: [{c, d} := {a, 1}. 1 to: 2 do: [:i | c := c + i]. a := c + d]",
    "a > 2 ifTrue: [c := a match: [c -> c + 1]. a := c] ifFalse: [a := 0]",
    "a := [a + 1] on: Error do: [:e | 0]",
    "[a := a + 1] ensure: [n]",
];

/// Generates a method of `class` (class-side when `side` is `class `) with a
/// guard before each introduction of `a` and each of `uses`, and returns those
/// whose guard the generator refuses or does not compile as a direct return.
fn guards_not_inlined(class: &str, side: &str, uses: &[String]) -> Vec<String> {
    let mut failed = Vec::new();
    for introduction in INTRODUCTIONS {
        for rest in uses {
            let source = format!(
                "{class} subclass: G\n  {side}max: x with: y => x\n  \
                 {side}m: n =>\n    n isNil ifTrue: [^0]\n    {}\n",
                format!("{introduction}. {rest}. a").replace(". ", "\n    ")
            );
            let (module, diagnostics) = parse_normalised(&source);
            assert!(diagnostics.is_empty(), "{source}\n{diagnostics:?}");
            match crate::core_erlang::generate_module(
                &module,
                crate::core_erlang::CodegenOptions::new("guards").with_source(&source),
            ) {
                // A block parameter called `a` keeps the guard as written: the
                // rewrite counts names, and does not tell the two apart.
                Ok(code) if code.contains("make_ref") != rest.contains("[:a ") => {
                    failed.push(format!("{source}\nframe: {}", code.contains("make_ref")));
                }
                Ok(_) => {}
                Err(error) => failed.push(format!("{source}{error}")),
            }
        }
    }
    failed
}

/// Whatever the rest of a method does with its own locals, a guard before it
/// is decided inline: the rest is an arm in the method's own frame, and none of
/// its names is an outer local that the arm changes. The analyses behind that
/// decision must see every way a name is bound: by an assignment in any
/// position, by a destructuring one, and by a `match:` pattern in its own arm.
#[test]
fn a_guard_is_inline_whatever_the_rest_does_with_its_locals() {
    for class in ["Value", "Object", "Actor"] {
        for side in ["", "class "] {
            let failed = guards_not_inlined(class, side, &USES.map(String::from));
            assert!(failed.is_empty(), "{}", failed.join("\n"));
        }
    }
}

/// The same for every pair of uses, one test for each kind of method.
fn check_every_pair_of_uses(class: &str, side: &str) {
    let pairs: Vec<String> = USES
        .iter()
        .flat_map(|first| USES.iter().map(move |second| format!("{first}. {second}")))
        .collect();
    let failed = guards_not_inlined(class, side, &pairs);
    assert!(failed.is_empty(), "{}", failed.join("\n"));
}

#[test]
fn a_guard_is_inline_in_a_value_method_corpus() {
    check_every_pair_of_uses("Value", "");
}

#[test]
fn a_guard_is_inline_in_an_object_method_corpus() {
    check_every_pair_of_uses("Object", "");
}

#[test]
fn a_guard_is_inline_in_an_actor_method_corpus() {
    check_every_pair_of_uses("Actor", "");
}

#[test]
fn a_guard_is_inline_in_a_class_method_corpus() {
    check_every_pair_of_uses("Object", "class ");
}
