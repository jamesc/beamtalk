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

/// The text of every binary literal in `code`, decoded (Core Erlang writes a
/// binary as `#{#<Byte>(8,1,...),...}#`), one per line.
fn binary_literal_texts(code: &str) -> String {
    let mut out = Vec::new();
    for binary in code.split("#{").skip(1) {
        let binary = binary.split("}#").next().unwrap_or_default();
        let bytes: Vec<u8> = binary
            .split("#<")
            .skip(1)
            .filter_map(|seg| seg.split('>').next()?.parse().ok())
            .collect();
        out.push(String::from_utf8_lossy(&bytes).into_owned());
    }
    out.join("\n")
}

#[test]
fn reflected_source_keeps_the_guard_as_written() {
    let src = "Object subclass: G\n\
               \x20 sign: x :: Integer =>\n\
               \x20   x > 0 ifTrue: [^1]\n\
               \x20   0\n";
    let code = codegen_checked(src, "guards");
    assert_no_nlr_frame(&code);
    let texts = binary_literal_texts(&code);
    assert!(
        texts.contains("x > 0 ifTrue: [^1]"),
        "the method's reflected source is its text as written:\n{texts}"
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

/// BT-4451: an Erlang FFI call as the receiver of an actor conditional whose
/// arm writes a field is sequenced ahead of the `case` and runs once.
#[test]
fn ffi_receiver_of_state_threading_actor_conditional_compiles() {
    let _pin = crate::core_erlang::tests::pin_threaded_lowering();
    let code = codegen_checked(
        "Actor subclass: P\n\
         \x20 state: n = 0\n\
         \x20 m: c =>\n\
         \x20   (Erlang beamtalk_guard_return ifTrue: c) ifTrue: [1] ifFalse: [self.n := 2. 3]\n",
        "guards",
    );
    assert_eq!(
        code.matches("'direct_call'('beamtalk_guard_return'")
            .count(),
        1,
        "the FFI receiver must be called exactly once:\n{code}"
    );
    // The FFI result is let-bound ahead of the conditional, whose `case`
    // scrutinee reads that binding: `let _V = ( call …direct_call(…) -| [_] )
    // in … let _Cond@N = _V in case _Cond@N of`.
    let call_at = code
        .find("call 'beamtalk_erlang_proxy':'direct_call'('beamtalk_guard_return'")
        .expect("the FFI call is emitted");
    let binding = code[..call_at]
        .rsplit_once("let ")
        .and_then(|(_, rest)| rest.split_once(" = "))
        .map_or_else(
            || panic!("the FFI call is let-bound:\n{code}"),
            |(var, _)| var,
        );
    let after = &code[call_at..];
    let cond_at = after
        .find("let _Cond@")
        .unwrap_or_else(|| panic!("the conditional follows the FFI call:\n{code}"));
    let (cond_var, rest) = after[cond_at + 4..]
        .split_once(" = ")
        .expect("the conditional binds its scrutinee");
    assert!(
        rest.starts_with(&format!("{binding} in case {cond_var} of")),
        "the conditional's `case` must scrutinise the FFI call's binding `{binding}`:\n{code}"
    );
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
fn shadowed_typed_parameter_keeps_its_frame() {
    // A block parameter named like the typed parameter makes it untrusted
    // (`trusted_param_types`), so `x > 0` may dispatch and the effectful
    // guard keeps its NLR frame.
    let code = codegen_checked(
        "Object subclass: S\n\
         \x20 pick: x :: Integer =>\n\
         \x20   x > 0 ifTrue: [^x abs]\n\
         \x20   x ifNotNil: [:x | x]\n",
        "guards",
    );
    assert!(code.contains("make_ref"), "{code}");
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
    let rewrite = crate::core_erlang::guard_returns::rewrite_guard_returns(&mut module);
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
    // A class reference is a registry lookup that raises `class_not_found`;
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
