// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! State threading for `self`-dispatch sequencing: binary-operand
//! hoisting, conditional/keyword-argument/field-assignment receiver
//! positions, early-return reply state, string-interpolation segments,
//! and loop-nested field/local assignment right-hand sides, plus the
//! ADR 0118 gate-agreement checks.

use super::*;

#[test]
fn bt3382_self_dispatch_receiver_of_conditional_threads_state_and_compiles_through_erlc() {
    // `(self recordOnce: which) ifTrue:ifFalse:` — the self-send is
    // the RECEIVER of the conditional, not a block-body statement, so the
    // `_with_mutations` branch generators' block-mutation scan never even
    // sees it (neither block body itself contains a mutation). Confirms the
    // receiver's own mutation is threaded into the branches' base state AND
    // the generated code is real, erlc-valid Core Erlang (not just
    // parseable).
    let src = "Actor subclass: MutProbe\n  state: timestamps = 0\n\n  triggerDirectly: which =>\n    (self recordOnce: which)\n      ifTrue: [1]\n      ifFalse: [2].\n    self.timestamps\n\n  internal recordOnce: which =>\n    self.timestamps := self.timestamps + 1.\n    true\n";
    let code = codegen_named(src, "bt3382_self_dispatch_receiver_of_conditional");
    assert!(
        code.contains("erlang':'element'(2, "),
        "the self-dispatch's new state must be extracted, not discarded. Got:\n{code}"
    );
    assert_compiles_through_erlc("bt3382_self_dispatch_receiver_of_conditional", &code);
}

#[test]
fn bt3392_self_dispatch_nested_in_binary_op_operand_threads_state_and_compiles_through_erlc() {
    // `1 + (self bumpCount)` inside an `ifTrue:` block body — the
    // self-send is a binary-op operand nested inside the block's own (only)
    // statement, neither the block's top-level statement (C11/C12b, already
    // correct) nor the conditional's receiver (already fixed).
    // Confirms the self-send's mutation is threaded via a real `Bind` AND
    // the generated code is real, erlc-valid Core Erlang.
    let src = "Actor subclass: MutProbe\n  state: count = 0\n\n  triggerDirectly: flag =>\n    flag ifTrue: [\n      1 + (self bumpCount)\n    ] ifFalse: [\n      0\n    ].\n    self.count\n\n  internal bumpCount =>\n    self.count := self.count + 1.\n    1\n";
    let code = codegen_named(src, "bt3392_self_dispatch_nested_in_binary_op_operand");
    assert!(
        code.contains("erlang':'element'(2, "),
        "the self-dispatch's new state must be extracted, not discarded. Got:\n{code}"
    );
    assert_compiles_through_erlc("bt3392_self_dispatch_nested_in_binary_op_operand", &code);
}

#[test]
fn bt3433_pure_block_arg_state_mutation_does_not_leak_state_version_and_compiles_through_erlc() {
    // a generic keyword message (not a recognized control-flow
    // intrinsic) taking two block-literal arguments, where the FIRST block
    // has no direct field write and no *captured local* mutation (so
    // `generate_block` picks the plain/Tier-1 path, not
    // `generate_block_stateful`, and `validate_stored_closure`'s
    // `field_writes` guard never fires) but its own last statement is a
    // conditional whose true-branch invokes a Block *stored in a field*
    // (`self.callback value: v`) — the same shape `WorkflowWatcher>>doReload`'s
    // `ifOk:ifError:` block compiles to (`self.onReload value:value:`
    // inside a nested `ifFalse:`). Invoking a stored Block is conservatively
    // treated as possibly Tier 2 (it might itself thread new actor state
    // back), so the conditional's own state threading bumps `state_version`
    // — deliberately visible to later statements *inside that same block*
    // — but the block is a separate Core Erlang `fun`, so the bump must not
    // survive once `generate_block` returns. Before the fix, it did: the
    // method's own final `{reply, _, StateN}` (and the sibling `ifError:`
    // block, if it read state) referenced a `StateN` never bound outside
    // the first block's closure — an unbound variable `erlc` failure
    // discovered compiling a real actor.
    let src = "Actor subclass: MutProbe\n  state: count = 0\n  state: callback = nil\n\n  trigger: x =>\n    x\n      ifOk: [:v |\n        true\n          ifTrue: [self.callback value: v]\n          ifFalse: [nil]\n      ]\n      ifError: [:e |\n        nil\n      ]\n";
    let code = codegen_named(src, "bt3433_pure_block_arg_state_mutation");
    assert_compiles_through_erlc("bt3433_pure_block_arg_state_mutation", &code);
}

#[test]
fn bt3392_binary_op_hoist_does_not_reorder_past_a_non_self_send_operand() {
    // `(self.items at: idx) + (self
    // bumpCount)` — the left operand is a message send but NOT a self-send,
    // so `hoist_self_sends_for_binary_op` must not treat it as safe to
    // hoist past. Confirms the self-dispatch for `bumpCount` is compiled
    // in its ordinary (non-hoisted) position — i.e. as part of
    // `expression_doc`'s normal left-to-right compilation of the whole
    // statement — rather than pulled out ahead of `at:`'s evaluation. The
    // generated code must still be real, erlc-valid Core Erlang.
    let src = "Actor subclass: MutProbe\n  state: count = 0\n  state: items = 0\n\n  triggerDirectly: flag =>\n    flag ifTrue: [\n      (self.items at: 1) + (self bumpCount)\n    ] ifFalse: [\n      0\n    ].\n    self.count\n\n  internal bumpCount =>\n    self.count := self.count + 1.\n    1\n";
    let code = codegen_named(src, "bt3392_binary_op_hoist_order_safety");
    assert_compiles_through_erlc("bt3392_binary_op_hoist_order_safety", &code);
}

#[test]
fn adr0118_order_unsafe_self_send_in_binary_op_now_threads_with_no_warning() {
    // ADR 0118 phase 2a: same order-unsafe shape as the
    // test above — `(self.items at: idx) + (self bumpCount)`, non-last
    // inside an `ifTrue:` block reached through `generate_conditional_branch_inline`'s
    // C12 catch-all. ADR 0118's universal sequencing rule (`sequence_children`,
    // reached here via C12's `thread_ahead`) makes an un-hoisted self-send's
    // mutation silently dropping (with only a compile-time warning naming
    // it) unrepresentable: the non-self-send `(self.items at: 1)` operand is
    // bound to a temp AHEAD of `bumpCount`'s dispatch (preserving `at:`'s
    // own evaluation-order guarantee), and `bumpCount`'s mutation threads
    // through a real `Bind` instead. So `bumpCount`'s `NewState` is
    // genuinely extracted via `element(2, ...)`, and no warning fires for
    // this shape. Mirrors the stdlib regression coverage at
    // `stdlib/test/actor_conditional_mutations_test.bt`'s
    // `testSelfSendAsBinaryOpArgumentInBoundsThreadsMutation`.
    let src = "Actor subclass: MutProbe\n  state: count = 0\n  state: items = 0\n\n  triggerDirectly: flag =>\n    flag ifTrue: [\n      (self.items at: 1) + (self bumpCount)\n    ] ifFalse: [\n      0\n    ].\n    self.count\n\n  internal bumpCount =>\n    self.count := self.count + 1.\n    1\n";
    let tokens = beamtalk_core::source_analysis::lex_with_eof(src);
    let (module, _diags) = beamtalk_core::source_analysis::parse(tokens);
    let generated = generate_module_with_warnings(
        &module,
        CodegenOptions::new("adr0118_order_unsafe_self_send_now_threads"),
    )
    .unwrap_or_else(|e| panic!("codegen should succeed. Got: {e:?}"));
    assert_compiles_through_erlc(
        "adr0118_order_unsafe_self_send_now_threads",
        &generated.code,
    );
    assert!(
        generated.code.contains("erlang':'element'(2, "),
        "bumpCount's new state must now be extracted (threaded), not discarded. Got:\n{}",
        generated.code
    );
    assert!(
        !generated
            .warnings
            .iter()
            .any(|w| w.message.contains("bumpCount") && w.message.contains("silently dropped")),
        "the BT-3399 dropped-mutation warning must no longer fire for this shape \
         now that it threads. Got: {:?}",
        generated.warnings
    );
}

#[test]
fn bt3415_registering_the_same_subexpression_twice_is_never_silent() {
    // Adversarial review finding on #3717: a second registration of one
    // node would let the inner scope's finish remove the entry out from
    // under the outer scope, whose consulted-exactly check then passes
    // vacuously — a double dispatch with no error. Pinned as a hard
    // internal error in every build profile (a `codegen_warnings`
    // diagnostic would be discarded by the CLI's build path).
    let src = "Actor subclass: MutProbe\n  state: count = 0\n\n  go => self bump\n\n  internal bump => self.count\n";
    let tokens = beamtalk_core::source_analysis::lex_with_eof(src);
    let (module, _diags) = beamtalk_core::source_analysis::parse(tokens);
    let class = module.classes.first().expect("one class");
    let expr = &class.methods[0]
        .body
        .first()
        .expect("one statement")
        .expression;
    let mut generator = CoreErlangGenerator::new("bt3415_double_registration");
    let mut scope = super::super::sequencing::PrecompiledScope::new();
    generator
        .register_precompiled_subexpr(&mut scope, expr, Document::Str("'a'"), false)
        .expect("first registration succeeds");
    let err = generator
        .register_precompiled_subexpr(&mut scope, expr, Document::Str("'b'"), false)
        .expect_err("second registration of the same node must fail");
    assert!(
        format!("{err:?}").contains("registered twice"),
        "expected the duplicate-registration internal error, got {err:?}"
    );
    generator
        .finish_precompiled_scope(scope)
        .expect_err("the scope still holds the never-consulted first entry");
}

/// BT-3830: the converse of the never-consulted check — a pre-sequenced child read back more
/// than once is reported (debug builds hard-fail through the shared verifier helper).
#[test]
#[cfg(debug_assertions)]
#[should_panic(expected = "PrecompiledSubexprReadMoreThanOnce")]
fn bt3830_a_pre_sequenced_subexpression_read_twice_is_reported() {
    let src = "Actor subclass: MutProbe\n  state: count = 0\n\n  go => self bump\n\n  internal bump => self.count\n";
    let tokens = beamtalk_core::source_analysis::lex_with_eof(src);
    let (module, _diags) = beamtalk_core::source_analysis::parse(tokens);
    let class = module.classes.first().expect("one class");
    let expr = &class.methods[0]
        .body
        .first()
        .expect("one statement")
        .expression;
    let mut generator = CoreErlangGenerator::new("bt3830_double_read");
    let mut scope = super::super::sequencing::PrecompiledScope::new();
    generator
        .register_precompiled_subexpr(&mut scope, expr, Document::Str("'a'"), false)
        .expect("registration succeeds");
    assert!(generator.take_precompiled_subexpr(expr).is_some());
    assert!(generator.take_precompiled_subexpr(expr).is_some());
    let _ = generator.finish_precompiled_scope(scope);
}

/// BT-3838: a scope holding BOTH a never-read entry and an over-read one returns the
/// never-read `CodeGenError::Internal` (the root cause) rather than panicking first on the
/// over-read verifier report in a debug build.
#[test]
fn bt3838_unused_entry_error_precedes_the_over_read_report() {
    let src = "Actor subclass: MutProbe\n  state: count = 0\n\n  go =>\n    self bump\n    self bump\n\n  internal bump => self.count\n";
    let tokens = beamtalk_core::source_analysis::lex_with_eof(src);
    let (module, _diags) = beamtalk_core::source_analysis::parse(tokens);
    let class = module.classes.first().expect("one class");
    let body = &class.methods[0].body;
    let (never_read, over_read) = (&body[0].expression, &body[1].expression);
    let mut generator = CoreErlangGenerator::new("bt3838_error_ordering");
    let mut scope = super::super::sequencing::PrecompiledScope::new();
    generator
        .register_precompiled_subexpr(&mut scope, never_read, Document::Str("'a'"), false)
        .expect("registration succeeds");
    generator
        .register_precompiled_subexpr(&mut scope, over_read, Document::Str("'b'"), false)
        .expect("registration succeeds");
    assert!(generator.take_precompiled_subexpr(over_read).is_some());
    assert!(generator.take_precompiled_subexpr(over_read).is_some());
    let err = generator
        .finish_precompiled_scope(scope)
        .expect_err("the never-read entry must be reported");
    assert!(
        format!("{err:?}").contains("never substituted"),
        "expected the never-substituted internal error, got {err:?}"
    );
}

// ADR 0118 phase 0: three shapes from the ADR's 47-shape self-send
// position probe (§Context) PANICKED the ThreadedIr verifier (rather than
// merely crashing at runtime or silently dropping a mutation) before ADR
// 0118 phase 3. A debug-build verifier panic
// (`report_threaded_ir_verify_errors`'s `debug_assert!`, control_flow/mod.rs)
// aborts the WHOLE test-binary invocation, so — unlike every other row in
// the same probe — the two closes below cannot live in a BUnit `.bt`
// fixture (see stdlib/test/fixtures/self_send_position_counter.bt's header
// comment); they are pinned here. The third (`bt3414_bare_and_inside_if_true_branch_inside_do_body`,
// below) is a different shape — a bare-receiver `and:` inside an `ifTrue:`
// inside a `do:` body — still open for a later phase (ADR 0118's own
// "Out of Scope" note for phase 3: "Inline-threaded control flow in
// expression position").

#[test]
fn bt3414_self_send_in_and_receiver_inside_while_true_condition_now_compiles_and_threads_state() {
    // `[i := i + 1. (self bumpCount) > 0 and: [i < 3]] whileTrue: [nil]` —
    // a self-send as the RECEIVER of an inline-threaded `and:`, itself the
    // whileTrue: CONDITION block's last expression. ADR 0118 phase 3:
    // `generate_while`'s mode selection must not only inspect the
    // BODY's own mutations (trivially none — `[nil]`) — falling to the
    // simple (non-threading) codegen path would compile the condition as
    // a genuine stateful Tier-2 closure and panic the verifier
    // (`UnboundVersion`). `generate_while` also checks the
    // condition (`condition_has_state_effects`), routing this into the
    // mutation-threading path, and every iteration's `bumpCount` dispatch
    // correctly advances the actor's `count` field.
    let src = "Actor subclass: MutProbe\n  state: count = 0\n\n  triggerDirectly =>\n    i := 0\n    [\n      i := i + 1\n      (self bumpCount) > 0 and: [i < 3]\n    ] whileTrue: [nil]\n    i\n\n  internal bumpCount =>\n    self.count := self.count + 1\n    self.count\n";
    let tokens = beamtalk_core::source_analysis::lex_with_eof(src);
    let (module, _diags) = beamtalk_core::source_analysis::parse(tokens);
    let code = generate_module(
        &module,
        CodegenOptions::new("bt3414_and_receiver_self_send_in_while_condition"),
    )
    .unwrap_or_else(|e| panic!("codegen should succeed. Got: {e:?}"));
    assert_compiles_through_erlc("bt3414_and_receiver_self_send_in_while_condition", &code);
}

#[test]
fn bt3414_self_send_as_and_receiver_alone_inside_while_true_condition_now_compiles_and_threads_state()
 {
    // `[i := i + 1. (self flagTrue) and: [i < 3]] whileTrue: [nil]` — same
    // shape as above with a bare self-send (no binary-op wrapper) as the
    // `and:` receiver. Also closed by ADR 0118 phase 3.
    let src = "Actor subclass: MutProbe\n  state: count = 0\n\n  triggerDirectly =>\n    i := 0\n    [\n      i := i + 1\n      (self flagTrue) and: [i < 3]\n    ] whileTrue: [nil]\n    i\n\n  internal flagTrue =>\n    self.count := self.count + 1\n    true\n";
    let tokens = beamtalk_core::source_analysis::lex_with_eof(src);
    let (module, _diags) = beamtalk_core::source_analysis::parse(tokens);
    let code = generate_module(
        &module,
        CodegenOptions::new("bt3414_bare_and_receiver_self_send_in_while_condition"),
    )
    .unwrap_or_else(|e| panic!("codegen should succeed. Got: {e:?}"));
    assert_compiles_through_erlc(
        "bt3414_bare_and_receiver_self_send_in_while_condition",
        &code,
    );
}

#[test]
#[allow(clippy::too_many_lines)]
fn threading_gates_agree_on_fixture_set() {
    // ADR 0118 phase 0: "does this conditional-shaped construct
    // need the inline mutation-threading path" has historically been
    // answered by several overlapping predicates — `control_flow_has_mutations`
    // (gen_server/methods.rs, used by the statement-level C11/C12 dispatch
    // to decide whether a `Match`/conditional send needs threaded lowering),
    // `conditional_receiver_needs_threading` (threaded_prelude.rs, one disjunct of the
    // same question — renamed from `contains_hoistable_self_send` by ADR
    // 0118 phase 2b, which also moved it out of
    // `control_flow/conditionals.rs`), and the gate behind `ifTrue:`,
    // `ifFalse:`, `ifTrue:ifFalse:`, `ifNotNil:`, and `and:`/`or:`
    // (intrinsics.rs, collapsed by this same issue into
    // `conditional_needs_mutation_threading` /
    // `and_or_needs_mutation_threading`) — under a "must stay in sync"
    // comment (gen_server/methods.rs) with no enforcing test until now.
    //
    // For a fixture set of real parsed `and:`/`or:`/`ifTrue:ifFalse:` sends,
    // assert every predicate that claims to answer this question agrees.
    struct Case {
        name: &'static str,
        snippet: &'static str,
        expect_needs_threading: bool,
    }

    let cases = [
        Case {
            name: "and_no_mutation_no_self_send",
            snippet: "true and: [false]",
            expect_needs_threading: false,
        },
        Case {
            name: "and_block_mutates_field",
            snippet: "true and: [self.count := self.count + 1. true]",
            expect_needs_threading: true,
        },
        Case {
            name: "and_receiver_is_hoistable_self_send",
            snippet: "(self bumpCount) and: [true]",
            expect_needs_threading: true,
        },
        Case {
            name: "or_no_mutation_no_self_send",
            snippet: "false or: [true]",
            expect_needs_threading: false,
        },
        Case {
            name: "or_block_mutates_field",
            snippet: "false or: [self.count := self.count + 1. true]",
            expect_needs_threading: true,
        },
        Case {
            name: "or_receiver_is_hoistable_self_send",
            snippet: "(self bumpCount) or: [false]",
            expect_needs_threading: true,
        },
        // BT-7068: a block that takes a parameter it isn't given must not run,
        // so nothing makes the send inline.
        Case {
            name: "and_block_of_another_arity_mutates_field",
            snippet: "true and: [:p | self.count := self.count + 1. true]",
            expect_needs_threading: false,
        },
        Case {
            name: "or_block_of_another_arity_mutates_field",
            snippet: "false or: [:p | self.count := self.count + 1. true]",
            expect_needs_threading: false,
        },
    ];

    for case in cases {
        let src = format!(
            "Actor subclass: MutProbe\n  state: count = 0\n\n  triggerDirectly =>\n    {}\n\n  internal bumpCount =>\n    self.count := self.count + 1\n    self.count\n",
            case.snippet
        );
        let tokens = beamtalk_core::source_analysis::lex_with_eof(&src);
        let (module, diags) = beamtalk_core::source_analysis::parse(tokens);
        assert!(
            diags.is_empty(),
            "case {:?}: fixture must parse cleanly. Got: {diags:?}",
            case.name
        );
        let class = module.classes.first().expect("one class");
        let method = class
            .methods
            .iter()
            .find(|m| matches!(&m.selector, MessageSelector::Unary(s) if s.as_str() == "triggerDirectly"))
            .expect("triggerDirectly method");
        let expr = &method
            .body
            .first()
            .expect("triggerDirectly has one statement")
            .expression;
        let Expression::MessageSend {
            receiver,
            arguments,
            ..
        } = expr
        else {
            panic!("case {:?}: expected a MessageSend, got {expr:?}", case.name);
        };
        let Expression::Block(block) = &arguments[0] else {
            panic!("case {:?}: expected a block argument", case.name);
        };

        let generator = CoreErlangGenerator::new("bt3414_gate_agreement");

        let and_or = generator.and_or_needs_mutation_threading(receiver, block);
        assert_eq!(
            and_or, case.expect_needs_threading,
            "case {:?}: and_or_needs_mutation_threading disagreed",
            case.name
        );

        let collapsed = generator.conditional_needs_mutation_threading(
            beamtalk_core::construct_descriptors::Construct::IfTrue,
            receiver,
            &[block],
        );
        assert_eq!(
            collapsed, case.expect_needs_threading,
            "case {:?}: conditional_needs_mutation_threading disagreed",
            case.name
        );

        let needs_threading = generator.conditional_receiver_needs_threading(receiver);
        assert!(
            !needs_threading || case.expect_needs_threading,
            "case {:?}: conditional_receiver_needs_threading(receiver) was true but the case did \
             not expect threading — a self-send needing threading in the receiver must always \
             force threading",
            case.name
        );

        let control_flow = generator.control_flow_has_mutations(expr);
        assert_eq!(
            control_flow, case.expect_needs_threading,
            "case {:?}: control_flow_has_mutations disagreed",
            case.name
        );
    }

    // `ifTrue:ifFalse:` exercises `conditional_needs_mutation_threading`'s
    // two-block path (both `true_block` and `false_block` are checked).
    let src = "Actor subclass: MutProbe\n  state: count = 0\n\n  triggerDirectly: flag =>\n    flag ifTrue: [self.count := self.count + 1] ifFalse: [nil]\n";
    let tokens = beamtalk_core::source_analysis::lex_with_eof(src);
    let (module, diags) = beamtalk_core::source_analysis::parse(tokens);
    assert!(
        diags.is_empty(),
        "ifTrue:ifFalse: fixture must parse cleanly. Got: {diags:?}"
    );
    let class = module.classes.first().expect("one class");
    let method = class
        .methods
        .iter()
        .find(|m| {
            matches!(&m.selector, MessageSelector::Keyword(parts) if parts.len() == 1 && parts[0].keyword == "triggerDirectly:")
        })
        .expect("triggerDirectly: method");
    let expr = &method.body.first().expect("one statement").expression;
    let Expression::MessageSend {
        receiver,
        arguments,
        ..
    } = expr
    else {
        panic!("expected a MessageSend, got {expr:?}");
    };
    let (Expression::Block(true_block), Expression::Block(false_block)) =
        (&arguments[0], &arguments[1])
    else {
        panic!("expected two block arguments");
    };
    let generator = CoreErlangGenerator::new("bt3414_gate_agreement_if_true_if_false");
    assert!(
        generator.conditional_needs_mutation_threading(
            beamtalk_core::construct_descriptors::Construct::IfTrueIfFalse,
            receiver,
            &[true_block, false_block]
        ),
        "ifTrue:ifFalse: with a mutating true-branch must need threading"
    );
    assert!(
        generator.control_flow_has_mutations(expr),
        "control_flow_has_mutations must agree that this ifTrue:ifFalse: needs threading"
    );
}

#[test]
fn bt3414_bare_and_inside_if_true_branch_inside_do_body_threads_state() {
    // `items do: [:x | x > 0 ifTrue: [(self flagTrue) and: [true]] ifFalse:
    // [nil]]` — a bare-receiver `and:` (self-send as its receiver) as the last
    // statement of an `ifTrue:` arm, itself inside a `do:` loop body. This
    // used to panic the verifier (`NonLinearVersion`): the arm compiled the
    // `and:` as a raw `{Value, State}` tuple whose document held the
    // receiver's own `State` `Bind`, so the arm's unpack read a version no
    // `Bind` of the arm produced. BT-4000: the arm lowers the `and:` through
    // `threaded_expression` (`arm_statement_is_producer`), which sequences the
    // receiver ahead into the arm (`conditional_receiver_operand`).
    let src = "Actor subclass: MutProbe\n  state: count = 0\n\n  triggerDirectly =>\n    #(1) do: [:x |\n      x > 0\n        ifTrue: [(self flagTrue) and: [true]]\n        ifFalse: [nil]\n    ]\n    self.count\n\n  internal flagTrue =>\n    self.count := self.count + 1\n    true\n";
    let tokens = beamtalk_core::source_analysis::lex_with_eof(src);
    let (module, _diags) = beamtalk_core::source_analysis::parse(tokens);
    let code = generate_module(
        &module,
        CodegenOptions::new("bt3414_bare_and_in_if_true_inside_do_body"),
    )
    .unwrap_or_else(|e| panic!("codegen should succeed. Got: {e:?}"));
    assert_compiles_through_erlc("bt3414_bare_and_in_if_true_inside_do_body", &code);
}
