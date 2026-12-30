// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Stored-closure validation and codegen: captured mutation, new
//! local definitions, field assignment, and the codegen-level
//! accept/reject contract for stored blocks.

use super::*;

#[test]
fn test_validate_stored_closure_empty_block() {
    // Empty block should not trigger errors
    let block = Block::new(vec![], vec![], Span::new(0, 2));

    let analysis = crate::core_erlang::block_analysis::analyze_block(&block);
    let result =
        CoreErlangGenerator::validate_stored_closure(&analysis, block.span, || "test".to_string());
    assert!(result.is_ok(), "Empty block should be valid");
}

#[test]
fn test_validate_stored_closure_with_captured_mutation() {
    // Block that reads and writes a captured variable: [count := count + 1]
    // `count` is read (captured from outer scope) and written → should error
    let block = Block::new(
        vec![],
        vec![bare(Expression::Assignment {
            target: Box::new(Expression::Identifier(Identifier::new(
                "count",
                Span::new(1, 6),
            ))),
            value: Box::new(Expression::MessageSend {
                receiver: Box::new(Expression::Identifier(Identifier::new(
                    "count",
                    Span::new(10, 15),
                ))),
                selector: MessageSelector::Binary("+".into()),
                arguments: vec![Expression::Literal(Literal::Integer(1), Span::new(18, 19))],
                is_cast: false,
                span: Span::new(10, 19),
            }),
            type_annotation: None,
            span: Span::new(1, 19),
        })],
        Span::new(0, 20),
    );

    let analysis = crate::core_erlang::block_analysis::analyze_block(&block);
    let result =
        CoreErlangGenerator::validate_stored_closure(&analysis, block.span, || "test".to_string());
    assert!(
        result.is_err(),
        "Captured variable mutation should produce error"
    );

    if let Err(CodeGenError::LocalMutationInStoredClosure { variable, .. }) = result {
        assert_eq!(variable, "count");
    } else {
        panic!("Expected LocalMutationInStoredClosure error");
    }
}

#[test]
fn test_validate_stored_closure_with_new_local_definition() {
    // Block with only new local variable definition: [temp := 1]
    // `temp` is never read from outer scope → should be allowed
    let block = Block::new(
        vec![],
        vec![bare(Expression::Assignment {
            target: Box::new(Expression::Identifier(Identifier::new(
                "temp",
                Span::new(1, 5),
            ))),
            value: Box::new(Expression::Literal(Literal::Integer(1), Span::new(9, 10))),
            type_annotation: None,
            span: Span::new(1, 10),
        })],
        Span::new(0, 11),
    );

    let analysis = crate::core_erlang::block_analysis::analyze_block(&block);
    let result =
        CoreErlangGenerator::validate_stored_closure(&analysis, block.span, || "test".to_string());
    assert!(
        result.is_ok(),
        "New local definition should be allowed in stored closure"
    );
}

#[test]
fn test_validate_stored_closure_with_new_local_used_later() {
    // Block defines a new local and uses it later: [:x | temp := x * 2. temp + 1]
    // `temp` is defined then read — NOT a captured variable → should be allowed
    let block = Block::new(
        vec![BlockParameter::new("x", Span::new(1, 2))],
        vec![
            bare(Expression::Assignment {
                target: Box::new(Expression::Identifier(Identifier::new(
                    "temp",
                    Span::new(5, 9),
                ))),
                value: Box::new(Expression::MessageSend {
                    receiver: Box::new(Expression::Identifier(Identifier::new(
                        "x",
                        Span::new(13, 14),
                    ))),
                    selector: MessageSelector::Binary("*".into()),
                    arguments: vec![Expression::Literal(Literal::Integer(2), Span::new(17, 18))],
                    is_cast: false,
                    span: Span::new(13, 18),
                }),
                type_annotation: None,
                span: Span::new(5, 18),
            }),
            bare(Expression::MessageSend {
                receiver: Box::new(Expression::Identifier(Identifier::new(
                    "temp",
                    Span::new(20, 24),
                ))),
                selector: MessageSelector::Binary("+".into()),
                arguments: vec![Expression::Literal(Literal::Integer(1), Span::new(27, 28))],
                is_cast: false,
                span: Span::new(20, 28),
            }),
        ],
        Span::new(0, 29),
    );

    let analysis = crate::core_erlang::block_analysis::analyze_block(&block);
    let result =
        CoreErlangGenerator::validate_stored_closure(&analysis, block.span, || "test".to_string());
    assert!(
        result.is_ok(),
        "Block with new local definition used later should be allowed"
    );
}

#[test]
fn test_validate_stored_closure_with_field_assignment() {
    // Block with field assignment: [self.value := 1]
    let block = Block::new(
        vec![],
        vec![bare(Expression::Assignment {
            target: Box::new(Expression::FieldAccess {
                receiver: Box::new(Expression::Identifier(Identifier::new(
                    "self",
                    Span::new(1, 5),
                ))),
                field: Identifier::new("value", Span::new(6, 11)),
                span: Span::new(1, 11),
            }),
            value: Box::new(Expression::Literal(Literal::Integer(1), Span::new(15, 16))),
            type_annotation: None,
            span: Span::new(1, 16),
        })],
        Span::new(0, 17),
    );

    let analysis = crate::core_erlang::block_analysis::analyze_block(&block);
    let result =
        CoreErlangGenerator::validate_stored_closure(&analysis, block.span, || "test".to_string());
    assert!(result.is_err(), "Field assignment should produce error");

    if let Err(CodeGenError::FieldAssignmentInUnsupportedBlock { field, span, .. }) = result {
        assert_eq!(field, "value");
        assert_eq!(span, block.span);
    } else {
        panic!("Expected FieldAssignmentInUnsupportedBlock error");
    }
}

#[test]
fn test_validate_stored_closure_field_takes_precedence_contract() {
    // Block with both field and local assignment
    // Field error should be reported first.
    //
    // This exercises validate_stored_closure's own contract directly. Through
    // the production generate_block path this precedence is never actually
    // observed: generate_block only calls validate_stored_closure when
    // field_writes is non-empty, and the field branch always returns early,
    // so validate_stored_closure only ever sees the local-mutation branch
    // when field_writes is already empty (which can only happen via direct
    // unit-test calls, not through generate_block).
    let block = Block::new(
        vec![],
        vec![
            bare(Expression::Assignment {
                target: Box::new(Expression::Identifier(Identifier::new(
                    "count",
                    Span::new(1, 6),
                ))),
                value: Box::new(Expression::Literal(Literal::Integer(0), Span::new(10, 11))),
                type_annotation: None,
                span: Span::new(1, 11),
            }),
            bare(Expression::Assignment {
                target: Box::new(Expression::FieldAccess {
                    receiver: Box::new(Expression::Identifier(Identifier::new(
                        "self",
                        Span::new(13, 17),
                    ))),
                    field: Identifier::new("value", Span::new(18, 23)),
                    span: Span::new(13, 23),
                }),
                value: Box::new(Expression::Literal(Literal::Integer(1), Span::new(27, 28))),
                type_annotation: None,
                span: Span::new(13, 28),
            }),
        ],
        Span::new(0, 29),
    );

    let analysis = crate::core_erlang::block_analysis::analyze_block(&block);
    let result =
        CoreErlangGenerator::validate_stored_closure(&analysis, block.span, || "test".to_string());
    assert!(result.is_err());

    // Should be field error (checked first), not local
    assert!(
        matches!(
            result,
            Err(CodeGenError::FieldAssignmentInUnsupportedBlock { .. })
        ),
        "Field error should take precedence over local mutation"
    );
}

#[test]
fn test_codegen_compiles_stored_closure_with_field_assignment() {
    // Integration test covering the full codegen pipeline for
    // test := [ myBlock := [self.value := 1]. myBlock ]
    //
    // BT-2792: this used to be a compile-time error
    // (`FieldAssignmentInUnsupportedBlock`). The old state-threaded lowering
    // produced Core Erlang that `erlc` rejected with "unbound variable" (the
    // inner block's `fun` bumped the shared state-version counter, but that
    // binding was scoped inside the `fun` and never reached the caller), so the
    // shape was refused. BT-6023: a top-level `name := [block]` now lowers in
    // cell mode like every actor method (ADR 0156). Cell mode threads no `State`,
    // so there is no counter to lose: the write goes through the cell in place
    // and the miscompile this refusal guarded against cannot occur. The runtime
    // twin is `Bt6023RootAssignTest testActorStoredClosureFieldWrite`.
    let module = Module {
        pipeline_sends: beamtalk_core::ast::PipelineSends::default(),
        literal_comments: beamtalk_core::ast::LiteralComments::default(),
        classes: vec![],
        method_definitions: Vec::new(),
        protocols: Vec::new(),
        type_aliases: Vec::new(),
        native_declarations: Vec::new(),
        expressions: vec![bare(Expression::Assignment {
            target: Box::new(Expression::Identifier(Identifier::new(
                "test",
                Span::new(0, 4),
            ))),
            value: Box::new(Expression::Block(Block::new(
                vec![],
                vec![
                    // myBlock := [self.value := self.value + 1]
                    bare(Expression::Assignment {
                        target: Box::new(Expression::Identifier(Identifier::new(
                            "myBlock",
                            Span::new(10, 17),
                        ))),
                        value: Box::new(Expression::Block(Block::new(
                            vec![],
                            vec![bare(Expression::Assignment {
                                target: Box::new(Expression::FieldAccess {
                                    receiver: Box::new(Expression::Identifier(Identifier::new(
                                        "self",
                                        Span::new(22, 26),
                                    ))),
                                    field: Identifier::new("value", Span::new(27, 32)),
                                    span: Span::new(22, 32),
                                }),
                                value: Box::new(Expression::Literal(
                                    Literal::Integer(1),
                                    Span::new(36, 37),
                                )),
                                type_annotation: None,
                                span: Span::new(22, 37),
                            })],
                            Span::new(21, 38),
                        ))),
                        type_annotation: None,
                        span: Span::new(10, 38),
                    }),
                    bare(Expression::Identifier(Identifier::new(
                        "myBlock",
                        Span::new(40, 47),
                    ))),
                ],
                Span::new(8, 49),
            ))),
            type_annotation: None,
            span: Span::new(0, 49),
        })],
        span: Span::new(0, 50),
        file_leading_comments: vec![],
        file_trailing_comments: Vec::new(),
    };

    // (a) codegen succeeds.
    let code = generate(&module).expect(
        "a stored closure with a field assignment lowers in cell mode (BT-6023), \
         it is no longer refused (BT-2792)",
    );
    // (c) the field write goes through the cell (`beamtalk_actor_state:put`
    // on the actor's `$bt_actor_state` cell, entered by `store(State)`), and
    // threads no `State`.
    assert!(
        code.contains("call 'beamtalk_actor_state':'store'(State)")
            && code.contains("call 'beamtalk_actor_state':'put'(Self, 'value'"),
        "the field write must go through the actor-state cell:\n{code}"
    );
    assert!(
        !code.contains("call 'maps':'put'('value'"),
        "cell mode must not thread a `State` map for the field write:\n{code}"
    );
    // (b) the Core compiles with erlc.
    if erlc_available() {
        assert_compiles_through_erlc("test", &code);
    }
}

#[test]
fn test_codegen_allows_stored_closure_with_local_mutation() {
    // Integration test: verify the full codegen pipeline successfully handles local mutations
    // in stored closures via the Tier 2 protocol (i.e., codegen is allowed and succeeds).
    // Build a module with: test := [ count := 0. myBlock := [count := count + 1]. myBlock ]
    let module = Module {
        pipeline_sends: beamtalk_core::ast::PipelineSends::default(),
        literal_comments: beamtalk_core::ast::LiteralComments::default(),
        classes: vec![],
        method_definitions: Vec::new(),
        protocols: Vec::new(),
        type_aliases: Vec::new(),
        native_declarations: Vec::new(),
        expressions: vec![bare(Expression::Assignment {
            target: Box::new(Expression::Identifier(Identifier::new(
                "test",
                Span::new(0, 4),
            ))),
            value: Box::new(Expression::Block(Block::new(
                vec![],
                vec![
                    // count := 0
                    bare(Expression::Assignment {
                        target: Box::new(Expression::Identifier(Identifier::new(
                            "count",
                            Span::new(10, 15),
                        ))),
                        value: Box::new(Expression::Literal(
                            Literal::Integer(0),
                            Span::new(19, 20),
                        )),
                        type_annotation: None,
                        span: Span::new(10, 20),
                    }),
                    // myBlock := [count := count + 1]
                    bare(Expression::Assignment {
                        target: Box::new(Expression::Identifier(Identifier::new(
                            "myBlock",
                            Span::new(22, 29),
                        ))),
                        value: Box::new(Expression::Block(Block::new(
                            vec![],
                            vec![bare(Expression::Assignment {
                                target: Box::new(Expression::Identifier(Identifier::new(
                                    "count",
                                    Span::new(34, 39),
                                ))),
                                value: Box::new(Expression::MessageSend {
                                    receiver: Box::new(Expression::Identifier(Identifier::new(
                                        "count",
                                        Span::new(43, 48),
                                    ))),
                                    selector: MessageSelector::Binary("+".into()),
                                    arguments: vec![Expression::Literal(
                                        Literal::Integer(1),
                                        Span::new(51, 52),
                                    )],
                                    is_cast: false,
                                    span: Span::new(43, 52),
                                }),
                                type_annotation: None,
                                span: Span::new(34, 52),
                            })],
                            Span::new(33, 53),
                        ))),
                        type_annotation: None,
                        span: Span::new(22, 53),
                    }),
                    bare(Expression::Identifier(Identifier::new(
                        "myBlock",
                        Span::new(55, 62),
                    ))),
                ],
                Span::new(8, 64),
            ))),
            type_annotation: None,
            span: Span::new(0, 64),
        })],
        span: Span::new(0, 65),
        file_leading_comments: vec![],
        file_trailing_comments: Vec::new(),
    };

    // Stored closures with local mutations are now allowed via Tier 2 protocol.
    let result = generate(&module);
    assert!(
        result.is_ok(),
        "Local mutation in stored closure should now be allowed via Tier 2 protocol. Got: {result:?}"
    );
}
