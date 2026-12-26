// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Tests for message dispatch Core Erlang code generation.
//!
//! Covers unary/keyword message sends, actor spawn,
//! cascade messages, Erlang interop, cross-file dispatch, block value
//! messages, cast sends, and module-existence warning diagnostics.

use super::*;

/// BT-3803: a cascade with a field-assignment argument is a producer (its `State`
/// `Bind` is spliced into the caller's statement sequence), so it is compiled through
/// `threaded_expression` and rendered with the prelude in front of the value. The
/// closed `generate_expression` rendering would report the trapped rebind.
fn render_threaded(
    generator: &mut CoreErlangGenerator,
    cascade: &beamtalk_core::ast::Expression,
) -> beamtalk_cerl_doc::Document<'static> {
    let tv = generator
        .threaded_expression(cascade, crate::core_erlang::threaded_ir::FrameId::ROOT)
        .unwrap();
    generator.close_threaded_value_doc(tv)
}

#[test]
fn test_generate_unary_message_send_creates_future() {
    let mut generator = CoreErlangGenerator::new("test");

    // Build: receiver unarySelector
    let receiver = Expression::Identifier(Identifier::new("counter", Span::new(0, 7)));
    let selector = MessageSelector::Unary("increment".into());

    let doc = generator
        .generate_message_send(&receiver, &selector, &[])
        .unwrap();
    let output = doc.to_pretty_string();
    // Unified dispatch via beamtalk_message_dispatch:send/3
    assert_has(
        "Should dispatch via beamtalk_message_dispatch:send/3",
        &output,
        &["beamtalk_message_dispatch':'send'("],
    );
    assert_has("Should include selector atom", &output, &["'increment'"]);
}

#[test]
fn test_generate_keyword_message_send_creates_future() {
    let mut generator = CoreErlangGenerator::new("test");

    // Build: object foo: 1 bar: 'x'
    // (using a non-Dictionary selector to avoid interception)
    let receiver = Expression::Identifier(Identifier::new("object", Span::new(0, 6)));
    let selector = MessageSelector::Keyword(vec![
        KeywordPart::new("foo:", Span::new(7, 11)),
        KeywordPart::new("bar:", Span::new(14, 18)),
    ]);
    // Arguments are passed separately to generate_message_send
    let arguments = vec![
        Expression::Literal(Literal::Integer(1), Span::new(12, 13)),
        Expression::Literal(Literal::String("x".into()), Span::new(19, 22)),
    ];

    let doc = generator
        .generate_message_send(&receiver, &selector, &arguments)
        .unwrap();
    let output = doc.to_pretty_string();
    // Unified dispatch via beamtalk_message_dispatch:send/3
    assert_has(
        "Should dispatch via beamtalk_message_dispatch:send/3",
        &output,
        &["beamtalk_message_dispatch':'send'("],
    );
    assert_has(
        "Should include combined keyword selector",
        &output,
        &["'foo:bar:'"],
    );
}

#[test]
fn test_generate_binary_op_is_synchronous() {
    let mut generator = CoreErlangGenerator::new("test");

    // Build: 3 + 4 (binary ops are synchronous, not async)
    let receiver = Expression::Literal(Literal::Integer(3), Span::new(0, 1));
    let selector = MessageSelector::Binary("+".into());
    let arguments = vec![Expression::Literal(Literal::Integer(4), Span::new(4, 5))];

    let doc = generator
        .generate_message_send(&receiver, &selector, &arguments)
        .unwrap();
    let output = doc.to_pretty_string();
    // Binary ops use erlang's built-in operators - synchronous
    assert_has("Should use erlang:'+'", &output, &["erlang':'+'("]);
}

#[test]
fn test_generate_nested_message_sends_use_unique_variables() {
    let mut generator = CoreErlangGenerator::new("test");

    // Build: (counter new) increment
    // This is a nested message send: receiver is also a message send
    let inner_receiver = Expression::Identifier(Identifier::new("counter", Span::new(0, 7)));
    let inner_selector = MessageSelector::Unary("new".into());
    let inner_send = Expression::MessageSend {
        receiver: Box::new(inner_receiver),
        selector: inner_selector,
        arguments: vec![],
        is_cast: false,
        span: Span::new(0, 11),
    };

    let outer_selector = MessageSelector::Unary("increment".into());
    let doc = generator
        .generate_message_send(&inner_send, &outer_selector, &[])
        .unwrap();
    let output = doc.to_pretty_string();

    // Unified dispatch generates nested beamtalk_message_dispatch:send calls
    let send_count = output.matches("beamtalk_message_dispatch':'send'(").count();
    assert!(
        send_count >= 2,
        "Nested message sends should produce at least 2 dispatch calls. Got {send_count} in: {output}"
    );
}

#[test]
fn test_generate_spawn_message_send() {
    // Use workspace-qualified module name to test package-mode spawn
    let mut generator = CoreErlangGenerator::new("bt@my_pkg@test_module");

    // Create AST for: Counter spawn
    let receiver = Expression::ClassReference {
        name: Identifier::new("Counter", Span::new(0, 7)),
        span: Span::new(0, 7),
        package: None,
    };
    let selector = MessageSelector::Unary("spawn".into());
    let arguments = vec![];

    let doc = generator
        .generate_message_send(&receiver, &selector, &arguments)
        .unwrap();
    let output = doc.to_pretty_string();
    assert_has(
        "spawn should use workspace-qualified module name",
        &output,
        &[&module_read("Counter", "bt@my_pkg@counter"), ":'spawn'()"],
    );
}

#[test]
fn test_generate_spawn_with_message_send() {
    // Use workspace-qualified module name to test package-mode spawn
    let mut generator = CoreErlangGenerator::new("bt@my_pkg@test_module");

    // Create AST for: Counter spawnWith: #{value => 10}
    // For simplicity, we'll use an integer literal as the init arg
    // (in practice this would be a map literal)
    let receiver = Expression::ClassReference {
        name: Identifier::new("Counter", Span::new(0, 7)),
        span: Span::new(0, 7),
        package: None,
    };
    let selector = MessageSelector::Keyword(vec![KeywordPart::new("spawnWith:", Span::new(8, 18))]);
    let arguments = vec![Expression::Literal(Literal::Integer(42), Span::new(19, 21))];

    let doc = generator
        .generate_message_send(&receiver, &selector, &arguments)
        .unwrap();
    let output = doc.to_pretty_string();
    // Should call spawn/1 with the argument using workspace-qualified name
    assert_has(
        "spawnWith: should generate spawn/1 call with package prefix",
        &output,
        &[&module_read("Counter", "bt@my_pkg@counter"), ":'spawn'(42)"],
    );
}

#[test]
fn test_generate_spawn_monitored_message_send() {
    // BT-4104: `Counter spawnMonitored` / `Counter spawnMonitoredWith: 42`
    // on a class reference call the module's own spawn_monitored/0,1 in the
    // sending process (never class dispatch), so the sender owns the monitor.
    let mut generator = CoreErlangGenerator::new("bt@my_pkg@test_module");
    let receiver = Expression::ClassReference {
        name: Identifier::new("Counter", Span::new(0, 7)),
        span: Span::new(0, 7),
        package: None,
    };
    let unary = MessageSelector::Unary("spawnMonitored".into());
    let output = generator
        .generate_message_send(&receiver, &unary, &[])
        .unwrap()
        .to_pretty_string();
    assert_has(
        "spawnMonitored should call spawn_monitored/0",
        &output,
        &[
            &module_read("Counter", "bt@my_pkg@counter"),
            ":'spawn_monitored'()",
        ],
    );

    let keyword = MessageSelector::Keyword(vec![KeywordPart::new(
        "spawnMonitoredWith:",
        Span::new(8, 27),
    )]);
    let arguments = vec![Expression::Literal(Literal::Integer(42), Span::new(28, 30))];
    let output = generator
        .generate_message_send(&receiver, &keyword, &arguments)
        .unwrap()
        .to_pretty_string();
    assert_has(
        "spawnMonitoredWith: should call spawn_monitored/1",
        &output,
        &[
            &module_read("Counter", "bt@my_pkg@counter"),
            ":'spawn_monitored'(42)",
        ],
    );
    assert_lacks(
        "spawnMonitoredWith: must be a direct call",
        &output,
        &["class_send"],
    );
}

#[test]
fn test_generate_spawn_monitored_exports_and_functions() {
    // BT-4104: every concrete actor module exports spawn_monitored/0,1 over
    // safe_spawn_monitored, answering {Actor, MonRef}.
    use beamtalk_core::ast::*;
    let value_assignment = Expression::Assignment {
        target: Box::new(Expression::Identifier(Identifier::new(
            "value",
            Span::new(0, 5),
        ))),
        value: Box::new(Expression::Literal(Literal::Integer(0), Span::new(9, 10))),
        type_annotation: None,
        span: Span::new(0, 10),
    };
    let module = Module::new(vec![bare(value_assignment)], Span::new(0, 10));
    let code =
        generate_module(&module, CodegenOptions::new("counter")).expect("codegen should succeed");
    assert_has(
        "spawn_monitored/0,1 must be exported",
        &code,
        &["'spawn_monitored'/0, 'spawn_monitored'/1"],
    );
    assert_has(
        "spawn_monitored/0 must use safe_spawn_monitored",
        &code,
        &["call 'beamtalk_actor':'safe_spawn_monitored'('counter', ~{}~)"],
    );
    assert_has(
        "spawn_monitored/1 must use safe_spawn_monitored",
        &code,
        &["call 'beamtalk_actor':'safe_spawn_monitored'('counter', InitArgs)"],
    );
}

#[test]
fn test_generate_spawn_monitored_async_message_send() {
    // BT-4477: `Counter spawnMonitoredAsync` / `spawnMonitoredAsyncWith: 42`
    // call the module's own spawn_monitored_async/0,1 in the sending process.
    let mut generator = CoreErlangGenerator::new("bt@my_pkg@test_module");
    let receiver = Expression::ClassReference {
        name: Identifier::new("Counter", Span::new(0, 7)),
        span: Span::new(0, 7),
        package: None,
    };
    let unary = MessageSelector::Unary("spawnMonitoredAsync".into());
    let output = generator
        .generate_message_send(&receiver, &unary, &[])
        .unwrap()
        .to_pretty_string();
    assert_has(
        "spawnMonitoredAsync should call spawn_monitored_async/0",
        &output,
        &[
            &module_read("Counter", "bt@my_pkg@counter"),
            ":'spawn_monitored_async'()",
        ],
    );

    let keyword = MessageSelector::Keyword(vec![KeywordPart::new(
        "spawnMonitoredAsyncWith:",
        Span::new(8, 32),
    )]);
    let arguments = vec![Expression::Literal(Literal::Integer(42), Span::new(33, 35))];
    let output = generator
        .generate_message_send(&receiver, &keyword, &arguments)
        .unwrap()
        .to_pretty_string();
    assert_has(
        "spawnMonitoredAsyncWith: should call spawn_monitored_async/1",
        &output,
        &[
            &module_read("Counter", "bt@my_pkg@counter"),
            ":'spawn_monitored_async'(42)",
        ],
    );
    assert_lacks(
        "spawnMonitoredAsyncWith: must be a direct call",
        &output,
        &["class_send"],
    );
}

#[test]
fn test_generate_spawn_monitored_async_exports_and_functions() {
    // BT-4477: every concrete actor module exports spawn_monitored_async/0,1
    // over safe_spawn_monitored_async, answering {Actor, MonRef}.
    use beamtalk_core::ast::*;
    let value_assignment = Expression::Assignment {
        target: Box::new(Expression::Identifier(Identifier::new(
            "value",
            Span::new(0, 5),
        ))),
        value: Box::new(Expression::Literal(Literal::Integer(0), Span::new(9, 10))),
        type_annotation: None,
        span: Span::new(0, 10),
    };
    let module = Module::new(vec![bare(value_assignment)], Span::new(0, 10));
    let code =
        generate_module(&module, CodegenOptions::new("counter")).expect("codegen should succeed");
    assert_has(
        "spawn_monitored_async/0,1 must be exported",
        &code,
        &["'spawn_monitored_async'/0, 'spawn_monitored_async'/1"],
    );
    assert_has(
        "spawn_monitored_async/0 must use safe_spawn_monitored_async",
        &code,
        &["call 'beamtalk_actor':'safe_spawn_monitored_async'('counter', ~{}~)"],
    );
    assert_has(
        "spawn_monitored_async/1 must use safe_spawn_monitored_async",
        &code,
        &["call 'beamtalk_actor':'safe_spawn_monitored_async'('counter', InitArgs)"],
    );
}

#[test]
fn test_generate_spawn_function() {
    use beamtalk_core::ast::*;

    // Create a module with a simple field assignment
    let value_assignment = Expression::Assignment {
        target: Box::new(Expression::Identifier(Identifier::new(
            "value",
            Span::new(0, 5),
        ))),
        value: Box::new(Expression::Literal(Literal::Integer(0), Span::new(9, 10))),
        type_annotation: None,
        span: Span::new(0, 10),
    };

    let module = Module::new(vec![bare(value_assignment)], Span::new(0, 10));
    let code =
        generate_module(&module, CodegenOptions::new("counter")).expect("codegen should succeed");

    // Check that spawn/0 and spawn/1 are exported
    assert_has(
        "test_generate_spawn_function",
        &code,
        &["'spawn'/0", "'spawn'/1"],
    );

    // Check that spawn/0 function exists and calls safe_spawn with empty map
    assert_has(
        "test_generate_spawn_function",
        &code,
        &["'spawn'/0 = fun () ->"],
    );

    // Check that spawn/1 function exists and calls gen_server:start_link with InitArgs
    assert_has(
        "test_generate_spawn_function",
        &code,
        &["'spawn'/1 = fun (InitArgs) ->"],
    );
    // spawn/1 also uses safe_spawn
    assert_has(
        "test_generate_spawn_function",
        &code,
        &["call 'beamtalk_actor':'safe_spawn'('counter', InitArgs)"],
    );

    // spawn uses safe_spawn for trap_exit + initialize sync
    assert_has(
        "spawn/0 must use safe_spawn",
        &code,
        &["call 'beamtalk_actor':'safe_spawn'('counter', ~{}~)"],
    );
    assert_has(
        "test_generate_spawn_function",
        &code,
        &["<{'ok', Pid}> when 'true' ->"],
    );

    // Check that it returns a #beamtalk_object{} record (class='Counter', class_mod='counter', pid=Pid)
    assert_has(
        "spawn functions should return #beamtalk_object{} record",
        &code,
        &["{'beamtalk_object', 'Counter', 'counter', Pid}"],
    );

    // Check that it handles errors
    assert_has(
        "test_generate_spawn_function",
        &code,
        &["<{'error', Reason}> when 'true' ->"],
    );
    // Error now includes hint with actual Reason
    assert_has(
        "test_generate_spawn_function",
        &code,
        &[
            "call 'beamtalk_error':'with_hint'(SpawnErr1, call 'beamtalk_error':'start_reason_hint'(Reason))",
            "call 'beamtalk_error':'raise'(call 'beamtalk_error':'with_start_cause'(SpawnErr2, Reason))",
        ],
    );

    // class_name/0 replaces $beamtalk_class in init state: correct after hot-reload
    assert_has(
        "class_name/0 must return the class atom.",
        &code,
        &["'class_name'/0 = fun () -> 'Counter'"],
    );
    // Check that init/1 creates the default state with fields and merges with InitArgs
    assert_has(
        "test_generate_spawn_function",
        &code,
        &["'init'/1 = fun (InitArgs) ->", "let DefaultState = ~{"],
    );
    assert_lacks(
        "$beamtalk_class must not appear in compiled actor init state.",
        &code,
        &["'$beamtalk_class' => 'Counter'"],
    );
    assert_has(
        "test_generate_spawn_function",
        &code,
        &["'__class_mod__' => 'counter'", "'value' => 0"],
    );
    // Check that InitArgs is merged into DefaultState (BT-4030: validated
    // against the merged state first, raising unknown_field for undeclared
    // keys instead of silently merging them)
    assert_has(
        "test_generate_spawn_function",
        &code,
        &[
            "call 'beamtalk_class_instantiation':'check_spawn_args'",
            "call 'maps':'merge'(DefaultState, CheckedArgs)",
            "call 'beamtalk_actor_chain':'init_result'('counter', FinalState, _ChainFacts)",
        ],
    );
}

#[test]
fn test_bt897_subdirectory_module_name_consistency() {
    // Actor classes from subdirectory file paths must use the full
    // module name consistently — module declaration, gen_server:start_link,
    // register_class, init method_table call, and all self-dispatch calls.
    use beamtalk_core::ast::*;

    let class = ClassDefinition {
        name: Identifier::new("EventBus", Span::new(0, 8)),
        superclass: Some(Identifier::new("Actor", Span::new(0, 5))),
        superclass_package: None,
        class_kind: ClassKind::Actor,
        is_abstract: false,
        is_sealed: false,
        is_typed: false,
        is_internal: false,
        supervisor_kind: None,
        state: vec![StateDeclaration {
            default_value: Some(Expression::Literal(Literal::Integer(0), Span::new(0, 1))),
            slot_kind: beamtalk_core::ast::SlotKind::default(),
            ..StateDeclaration::new(
                Identifier::new("listeners", Span::new(0, 9)),
                Span::new(0, 10),
            )
        }],
        methods: vec![],
        class_methods: vec![],
        type_params: vec![],
        superclass_type_args: vec![],
        uses: vec![],
        comments: CommentAttachment::default(),
        doc_comment: None,
        backing_module: None,
        handle_scope: None,
        shape_version: None,
        span: Span::new(0, 50),
    };

    let module = Module {
        pipeline_sends: beamtalk_core::ast::PipelineSends::default(),
        literal_comments: beamtalk_core::ast::LiteralComments::default(),
        classes: vec![class],
        span: Span::new(0, 50),
        ..empty_module()
    };

    // Use a subdirectory-qualified module name (package mode with subdirectories)
    let code = generate_module(
        &module,
        CodegenOptions::new("bt@gang_of_four@observer@event_bus"),
    )
    .expect("codegen should succeed");

    let full_name = "bt@gang_of_four@observer@event_bus";
    let simplified_name = "bt@event_bus";

    // Module declaration must use the full name
    assert_has(
        "Module declaration should use full path-qualified name",
        &code,
        &[format!("module '{full_name}'").as_str()],
    );

    // safe_spawn must use the full name
    assert_has(
        &format!("safe_spawn in spawn/0 should use full module name, not '{simplified_name}'"),
        &code,
        &[format!("call 'beamtalk_actor':'safe_spawn'('{full_name}', ~{{}}~)").as_str()],
    );

    // safe_spawn in spawn/1 must also use full name
    assert_has(
        "safe_spawn in spawn/1 should use full module name",
        &code,
        &[format!("call 'beamtalk_actor':'safe_spawn'('{full_name}', InitArgs)").as_str()],
    );

    // init/1 method_table call must use the full name
    assert_has(
        "method_table call in init should use full module name",
        &code,
        &[format!("call '{full_name}':'method_table'()").as_str()],
    );

    // register_class moduleName must use the full name
    assert_has(
        "register_class moduleName should use full module name",
        &code,
        &[format!("'moduleName' => '{full_name}'").as_str()],
    );

    // The simplified name should NOT appear anywhere
    assert_lacks(
        &format!(
            "The simplified module name '{simplified_name}' should NOT appear in generated code"
        ),
        &code,
        &[format!("'{simplified_name}'").as_str()],
    );
}

#[test]
fn test_bt906_class_module_index_overrides_heuristic_for_spawn() {
    // When class_module_index contains an explicit mapping, it must be
    // used for actor spawn — not the heuristic that drops subdirectory segments.
    //
    // Without the index, a generator with module_name="bt@my_pkg@main" would
    // resolve `EventBus` → `bt@my_pkg@event_bus` (heuristic, no subdirectory).
    // With the index, it must use the explicit entry `bt@gang_of_four@observer@event_bus`.
    let mut generator = CoreErlangGenerator::new("bt@my_pkg@main");
    {
        let mut index = std::collections::HashMap::new();
        index.insert(
            "EventBus".to_string(),
            "bt@gang_of_four@observer@event_bus".to_string(),
        );
        generator.set_class_module_index(index);
    }

    let receiver = Expression::ClassReference {
        name: Identifier::new("EventBus", Span::new(0, 8)),
        span: Span::new(0, 8),
        package: None,
    };
    let selector = MessageSelector::Unary("spawn".into());
    let arguments = vec![];

    let doc = generator
        .generate_message_send(&receiver, &selector, &arguments)
        .unwrap();
    let output = doc.to_pretty_string();

    assert_has(
        "class_module_index must override the heuristic for actor spawn",
        &output,
        &[
            &module_read("EventBus", "bt@gang_of_four@observer@event_bus"),
            ":'spawn'()",
        ],
    );
    assert_lacks(
        "Heuristic module path must NOT appear when index is present",
        &output,
        &["bt@my_pkg@event_bus"],
    );
}

// ── ADR 0119: `own_package_id` ────────────────────────────────

/// BT-4679: the former four `test_own_package_id_*` tests, one row each.
#[test]
fn test_own_package_id_table() {
    use beamtalk_core::semantic_analysis::PackageId;
    let cases = [
        (
            "stdlib module",
            "bt@stdlib@ordered_collection",
            PackageId::Stdlib,
        ),
        // A deep subdirectory module still yields the top-level package name —
        // `own_package_id` only needs to identify *which* package this
        // generation unit belongs to, not its position within it.
        (
            "package module preserves subdirectory-free name",
            "bt@sicp@scheme@env",
            PackageId::Package("sicp".to_string()),
        ),
        ("single-file module", "bt@counter", PackageId::SingleFile),
        (
            "unprefixed test fixture module",
            "counter",
            PackageId::SingleFile,
        ),
    ];
    for (label, module_name, expected) in cases {
        let generator = CoreErlangGenerator::new(module_name);
        assert_eq!(
            generator.own_package_id(),
            expected,
            "[{label}] own_package_id({module_name})"
        );
    }
}

#[test]
fn test_generate_actor_new_error_methods() {
    // Actor classes must export and generate new/0 and new/1 error methods
    // using structured #beamtalk_error{} records
    use beamtalk_core::ast::*;

    let module = Module::new(vec![], Span::new(0, 0));
    let code = generate_module(&module, CodegenOptions::new("test_actor"))
        .expect("codegen should succeed");

    // Check that new/0 and new/1 are exported
    assert_has(
        "test_generate_actor_new_error_methods",
        &code,
        &["'new'/0", "'new'/1"],
    );

    // Check that new/0 function exists and uses beamtalk_error
    assert_has(
        "test_generate_actor_new_error_methods",
        &code,
        &[
            "'new'/0 = fun () ->",
            "call 'beamtalk_error':'new'('instantiation_error', 'Actor')",
            "call 'beamtalk_error':'with_selector'(Error0, 'new')",
            "call 'beamtalk_error':'with_hint'(Error1,",
            "call 'beamtalk_error':'raise'(Error2)",
        ],
    );

    // Check that new/1 function exists and uses beamtalk_error
    assert_has(
        "test_generate_actor_new_error_methods",
        &code,
        &[
            "'new'/1 = fun (_InitArgs) ->",
            "call 'beamtalk_error':'with_selector'(Error0, 'new:')",
        ],
    );
}

#[test]
fn test_block_value_message_no_args() {
    // [42] value → let _Fun = fun () -> 42 in apply _Fun ()
    let mut generator = CoreErlangGenerator::new("test");

    let block = Block::new(
        vec![],
        vec![bare(Expression::Literal(
            Literal::Integer(42),
            Span::new(1, 3),
        ))],
        Span::new(0, 4),
    );
    let receiver = Expression::Block(block);
    let selector = MessageSelector::Unary("value".into());

    let doc = generator
        .generate_message_send(&receiver, &selector, &[])
        .unwrap();
    let output = doc.to_pretty_string();
    assert_has(
        "Should generate let binding with apply",
        &output,
        &["let _Fun@1 = fun () -> 42 in apply _Fun@1 ()"],
    );
}

#[test]
fn test_block_value_message_one_arg() {
    // [:x | x + 1] value: 5 → let _Fun = ... in apply _Fun (5)
    let mut generator = CoreErlangGenerator::new("test");

    let block = Block::new(
        vec![BlockParameter::new("x", Span::new(1, 2))],
        vec![bare(Expression::MessageSend {
            receiver: Box::new(Expression::Identifier(Identifier::new(
                "x",
                Span::new(5, 6),
            ))),
            selector: MessageSelector::Binary("+".into()),
            arguments: vec![Expression::Literal(Literal::Integer(1), Span::new(9, 10))],
            is_cast: false,
            span: Span::new(5, 10),
        })],
        Span::new(0, 12),
    );
    let receiver = Expression::Block(block);
    let selector = MessageSelector::Keyword(vec![KeywordPart::new("value:", Span::new(13, 19))]);
    let arguments = vec![Expression::Literal(Literal::Integer(5), Span::new(20, 21))];

    let doc = generator
        .generate_message_send(&receiver, &selector, &arguments)
        .unwrap();
    let output = doc.to_pretty_string();
    assert_has(
        "Should use let binding for block evaluation",
        &output,
        &["let _Fun"],
    );
    assert_has(
        "Should use apply on bound fun variable",
        &output,
        &["apply _Fun"],
    );
    assert_has("Should pass argument 5 to the block", &output, &["(5)"]);
    // Binary ops no longer wrap operands with maybe_await (ADR-0043: all sends are sync)
    assert_lacks(
        "value: binary ops should not wrap operands with maybe_await",
        &output,
        &["maybe_await"],
    );
}

#[test]
fn test_block_value_message_two_args() {
    // [:x :y | x + y] value: 3 value: 4
    let mut generator = CoreErlangGenerator::new("test");

    let block = Block::new(
        vec![
            BlockParameter::new("x", Span::new(1, 2)),
            BlockParameter::new("y", Span::new(4, 5)),
        ],
        vec![bare(Expression::Literal(
            Literal::Integer(0),
            Span::new(8, 9),
        ))], // placeholder body
        Span::new(0, 11),
    );
    let receiver = Expression::Block(block);
    let selector = MessageSelector::Keyword(vec![
        KeywordPart::new("value:", Span::new(12, 18)),
        KeywordPart::new("value:", Span::new(21, 27)),
    ]);
    let arguments = vec![
        Expression::Literal(Literal::Integer(3), Span::new(19, 20)),
        Expression::Literal(Literal::Integer(4), Span::new(28, 29)),
    ];

    let doc = generator
        .generate_message_send(&receiver, &selector, &arguments)
        .unwrap();
    let output = doc.to_pretty_string();
    assert_has("Should use apply for block evaluation", &output, &["apply"]);
    assert_has(
        "Should pass arguments 3, 4 to the block",
        &output,
        &["(3, 4)"],
    );
}

#[test]
fn test_value_keyword_erlang_ffi_receiver_routes_to_erlang_interop() {
    // `(Erlang maps) value: key` must route through Erlang interop, not block apply.
    // Before the fix, this emitted `apply Fun(Key)` which crashes at runtime.
    let mut generator = CoreErlangGenerator::new("test");

    // Build: (Erlang maps) value: key
    let erlang_proxy = Expression::MessageSend {
        receiver: Box::new(Expression::ClassReference {
            name: Identifier::new("Erlang", Span::new(0, 6)),
            span: Span::new(0, 6),
            package: None,
        }),
        selector: MessageSelector::Unary("maps".into()),
        arguments: vec![],
        is_cast: false,
        span: Span::new(0, 11),
    };
    let selector = MessageSelector::Keyword(vec![KeywordPart::new("value:", Span::new(12, 18))]);
    let arguments = vec![Expression::Identifier(Identifier::new(
        "key",
        Span::new(19, 22),
    ))];

    let doc = generator
        .generate_message_send(&erlang_proxy, &selector, &arguments)
        .unwrap();
    let output = doc.to_pretty_string();

    assert_has(
        "Should route through Erlang interop",
        &output,
        &["beamtalk_erlang_proxy"],
    );
    assert_lacks(
        "Should not emit is_function guard for FFI receiver",
        &output,
        &["is_function"],
    );
    assert_lacks(
        "Should not emit block apply for FFI receiver",
        &output,
        &["apply"],
    );
}

#[test]
fn test_value_keyword_unknown_receiver_emits_is_function_guard() {
    // `someVar value: arg` where receiver is unknown emits a runtime
    // is_function guard: if it's a function, apply it; otherwise dispatch via send.
    // the "otherwise" branch must go through beamtalk_message_dispatch:send
    // (which knows how to unwrap an actor's gen_server reply envelope), not the
    // lower-level beamtalk_primitive:send — otherwise an actor with its own
    // `value:` method gets its reply returned as a raw `{ok, Result}` tuple.
    let mut generator = CoreErlangGenerator::new("test");

    let receiver = Expression::Identifier(Identifier::new("someVar", Span::new(0, 7)));
    let selector = MessageSelector::Keyword(vec![KeywordPart::new("value:", Span::new(8, 14))]);
    let arguments = vec![Expression::Literal(Literal::Integer(42), Span::new(15, 17))];

    let doc = generator
        .generate_message_send(&receiver, &selector, &arguments)
        .unwrap();
    let output = doc.to_pretty_string();

    assert_has(
        "Should emit erlang:is_function guard",
        &output,
        &["is_function"],
    );
    assert_has(
        "Should emit apply for the function path",
        &output,
        &["apply"],
    );
    assert_has(
        "Should emit beamtalk_message_dispatch:send fallback (BT-3377) so a \
         non-function receiver's reply is unwrapped correctly",
        &output,
        &["beamtalk_message_dispatch':'send'"],
    );
    assert_lacks(
        "Must not fall back to beamtalk_primitive:send (BT-3377): it does not \
         unwrap an actor's {ok, Result} gen_server reply",
        &output,
        &["beamtalk_primitive':'send'"],
    );
    assert_has(
        "Should pass 'value:' selector to send",
        &output,
        &["'value:'"],
    );
}

#[test]
fn test_value_keyword_block_literal_receiver_still_uses_fast_apply() {
    // Block literal receivers must still use the fast inline apply path (no regression).
    // [:x | x + 1] value: 5 → let _Fun = ... in apply _Fun (5)
    let mut generator = CoreErlangGenerator::new("test");

    let block = Block::new(
        vec![BlockParameter::new("x", Span::new(1, 2))],
        vec![bare(Expression::Literal(
            Literal::Integer(0),
            Span::new(5, 6),
        ))],
        Span::new(0, 8),
    );
    let receiver = Expression::Block(block);
    let selector = MessageSelector::Keyword(vec![KeywordPart::new("value:", Span::new(9, 15))]);
    let arguments = vec![Expression::Literal(Literal::Integer(5), Span::new(16, 17))];

    let doc = generator
        .generate_message_send(&receiver, &selector, &arguments)
        .unwrap();
    let output = doc.to_pretty_string();

    assert_has("Block literal should use apply", &output, &["apply"]);
    assert_lacks(
        "Block literal should not emit is_function guard",
        &output,
        &["is_function"],
    );
    assert_lacks(
        "Block literal should not use send fallback",
        &output,
        &["beamtalk_primitive':'send'"],
    );
}

#[test]
fn test_value_value_keyword_erlang_ffi_receiver_routes_to_erlang_interop() {
    // `(Erlang maps) value: key value: default` must route through Erlang
    // interop, not block apply, for value:value: selector.
    let mut generator = CoreErlangGenerator::new("test");

    let erlang_proxy = Expression::MessageSend {
        receiver: Box::new(Expression::ClassReference {
            name: Identifier::new("Erlang", Span::new(0, 6)),
            span: Span::new(0, 6),
            package: None,
        }),
        selector: MessageSelector::Unary("maps".into()),
        arguments: vec![],
        is_cast: false,
        span: Span::new(0, 11),
    };
    let selector = MessageSelector::Keyword(vec![
        KeywordPart::new("value:", Span::new(12, 18)),
        KeywordPart::new("value:", Span::new(22, 28)),
    ]);
    let arguments = vec![
        Expression::Identifier(Identifier::new("key", Span::new(19, 22))),
        Expression::Identifier(Identifier::new("def", Span::new(29, 32))),
    ];

    let doc = generator
        .generate_message_send(&erlang_proxy, &selector, &arguments)
        .unwrap();
    let output = doc.to_pretty_string();

    assert_has(
        "value:value: FFI receiver should route through Erlang interop",
        &output,
        &["beamtalk_erlang_proxy"],
    );
    assert_lacks(
        "Should not emit is_function guard for FFI receiver",
        &output,
        &["is_function"],
    );
    assert_lacks(
        "Should not emit block apply for FFI receiver",
        &output,
        &["apply"],
    );
}

#[test]
fn test_value_value_value_keyword_unknown_receiver_emits_correct_selector() {
    // `someVar value: a value: b value: c` emits the full 'value:value:value:'
    // selector atom in the beamtalk_primitive:send fallback.
    let mut generator = CoreErlangGenerator::new("test");

    let receiver = Expression::Identifier(Identifier::new("someVar", Span::new(0, 7)));
    let selector = MessageSelector::Keyword(vec![
        KeywordPart::new("value:", Span::new(8, 14)),
        KeywordPart::new("value:", Span::new(18, 24)),
        KeywordPart::new("value:", Span::new(28, 34)),
    ]);
    let arguments = vec![
        Expression::Literal(Literal::Integer(1), Span::new(15, 16)),
        Expression::Literal(Literal::Integer(2), Span::new(25, 26)),
        Expression::Literal(Literal::Integer(3), Span::new(35, 36)),
    ];

    let doc = generator
        .generate_message_send(&receiver, &selector, &arguments)
        .unwrap();
    let output = doc.to_pretty_string();

    assert_has("Should emit is_function guard", &output, &["is_function"]);
    assert_has(
        "Fallback send must use the full 'value:value:value:' selector atom",
        &output,
        &["'value:value:value:'"],
    );
    assert_has(
        "Should emit apply for the function path",
        &output,
        &["apply"],
    );
}

#[test]
fn test_value_keyword_class_protocol_receiver_uses_is_function_guard() {
    // `(Erlang class) value: x` — class-protocol selectors must NOT be
    // treated as FFI module proxies; they fall through to the is_function guard.
    let mut generator = CoreErlangGenerator::new("test");

    let erlang_class = Expression::MessageSend {
        receiver: Box::new(Expression::ClassReference {
            name: Identifier::new("Erlang", Span::new(0, 6)),
            span: Span::new(0, 6),
            package: None,
        }),
        selector: MessageSelector::Unary("class".into()),
        arguments: vec![],
        is_cast: false,
        span: Span::new(0, 12),
    };
    let selector = MessageSelector::Keyword(vec![KeywordPart::new("value:", Span::new(13, 19))]);
    let arguments = vec![Expression::Literal(Literal::Integer(1), Span::new(20, 21))];

    let doc = generator
        .generate_message_send(&erlang_class, &selector, &arguments)
        .unwrap();
    let output = doc.to_pretty_string();

    // (Erlang class) is a metaclass, not a module proxy — must use the is_function guard,
    // NOT fall through to Erlang interop.
    assert_has(
        "Class-protocol receiver should use is_function guard",
        &output,
        &["is_function"],
    );
    assert_lacks(
        "Class-protocol receiver should not emit Erlang interop call",
        &output,
        &["beamtalk_erlang_proxy"],
    );
}

#[test]
fn test_non_block_message_uses_unified_dispatch() {
    // Regular message sends now use unified dispatch
    // actor increment → beamtalk_message_dispatch:send(actor, 'increment', [])
    let mut generator = CoreErlangGenerator::new("test");

    let receiver = Expression::Identifier(Identifier::new("actor", Span::new(0, 5)));
    let selector = MessageSelector::Unary("increment".into());

    let doc = generator
        .generate_message_send(&receiver, &selector, &[])
        .unwrap();
    let output = doc.to_pretty_string();
    assert_has(
        "Non-block unary messages should use unified dispatch",
        &output,
        &["beamtalk_message_dispatch':'send'("],
    );
}

#[test]
fn test_cascade_unary_messages() {
    // x negated; abs  (two unary messages to x)
    // Parser creates:
    // - receiver: MessageSend { receiver: Identifier(x), selector: Unary(negated), args: [] }
    // - messages: [CascadeMessage { selector: Unary(abs), args: [] }]
    let mut generator = CoreErlangGenerator::new("test");
    generator.push_scope();

    let x_ident = Expression::Identifier(Identifier::new("x", Span::new(0, 1)));
    let first_msg = Expression::MessageSend {
        receiver: Box::new(x_ident),
        selector: MessageSelector::Unary("negated".into()),
        arguments: vec![],
        is_cast: false,
        span: Span::new(0, 9),
    };

    let cascade = Expression::Cascade {
        receiver: Box::new(first_msg),
        messages: vec![CascadeMessage::new(
            MessageSelector::Unary("abs".into()),
            vec![],
            Span::new(11, 14),
        )],
        span: Span::new(0, 14),
    };

    let doc = generator.generate_expression(&cascade).unwrap();
    let output = doc.to_pretty_string();

    // Should bind the underlying receiver (x) once
    assert_has(
        "Should bind the underlying receiver x",
        &output,
        &["let _Receiver@1 = call 'maps':'get'('x', State) in"],
    );

    // Should send BOTH messages (negated AND abs) to the receiver via unified dispatch
    assert_has(
        "Should send first message 'negated'",
        &output,
        &["'negated'"],
    );
    assert_has("Should send second message 'abs'", &output, &["'abs'"]);

    // Should use unified dispatch for cascade messages
    assert_has(
        "Should send messages via unified dispatch",
        &output,
        &["call 'beamtalk_message_dispatch':'send'(_Receiver"],
    );

    generator.pop_scope();
}

#[test]
fn test_cascade_keyword_messages() {
    // collection at: 1 put: 'a'; at: 2 put: 'b'; size
    // Parser creates:
    // - receiver: MessageSend { receiver: Identifier(collection), selector: Keyword(at:put:), args: [1, 'a'] }
    // - messages: [CascadeMessage { selector: Keyword(at:put:), args: [2, 'b'] },
    //              CascadeMessage { selector: Unary(size), args: [] }]
    let mut generator = CoreErlangGenerator::new("test");
    generator.push_scope();

    let collection_ident = Expression::Identifier(Identifier::new("collection", Span::new(0, 10)));
    let first_msg = Expression::MessageSend {
        receiver: Box::new(collection_ident),
        selector: MessageSelector::Keyword(vec![
            KeywordPart::new("at:", Span::new(11, 14)),
            KeywordPart::new("put:", Span::new(16, 20)),
        ]),
        arguments: vec![
            Expression::Literal(Literal::Integer(1), Span::new(15, 16)),
            Expression::Literal(Literal::String("a".into()), Span::new(21, 24)),
        ],
        is_cast: false,
        span: Span::new(0, 24),
    };

    let cascade = Expression::Cascade {
        receiver: Box::new(first_msg),
        messages: vec![
            CascadeMessage::new(
                MessageSelector::Keyword(vec![
                    KeywordPart::new("at:", Span::new(26, 29)),
                    KeywordPart::new("put:", Span::new(31, 35)),
                ]),
                vec![
                    Expression::Literal(Literal::Integer(2), Span::new(30, 31)),
                    Expression::Literal(Literal::String("b".into()), Span::new(36, 39)),
                ],
                Span::new(26, 39),
            ),
            CascadeMessage::new(
                MessageSelector::Unary("size".into()),
                vec![],
                Span::new(41, 45),
            ),
        ],
        span: Span::new(0, 45),
    };

    let doc = generator.generate_expression(&cascade).unwrap();
    let output = doc.to_pretty_string();

    // Should bind the underlying receiver (collection) once
    assert_has(
        "Should bind the underlying receiver collection",
        &output,
        &["let _Receiver@1 = call 'maps':'get'('collection', State) in"],
    );

    // Should send all three messages
    assert_has(
        "Should send keyword message 'at:put:'",
        &output,
        &["'at:put:'"],
    );
    assert_has("Should send unary message 'size'", &output, &["'size'"]);

    generator.pop_scope();
}

#[test]
fn test_cascade_binary_selector_error() {
    // counter + 1; negated  (binary selector in cascade - should error)
    let mut generator = CoreErlangGenerator::new("test");
    generator.push_scope();

    let counter_ident = Expression::Identifier(Identifier::new("counter", Span::new(0, 7)));
    let first_msg = Expression::MessageSend {
        receiver: Box::new(counter_ident),
        selector: MessageSelector::Binary("+".into()),
        arguments: vec![Expression::Literal(Literal::Integer(1), Span::new(10, 11))],
        is_cast: false,
        span: Span::new(0, 11),
    };

    let cascade = Expression::Cascade {
        receiver: Box::new(first_msg),
        messages: vec![CascadeMessage::new(
            MessageSelector::Unary("negated".into()),
            vec![],
            Span::new(13, 20),
        )],
        span: Span::new(0, 20),
    };

    let result = generator.generate_expression(&cascade);

    // Binary selectors in cascades should return UnsupportedFeature error, not Internal
    assert!(result.is_err());
    let err = result.unwrap_err();
    assert!(
        matches!(err, CodeGenError::UnsupportedFeature { .. }),
        "Binary selectors in cascades should return UnsupportedFeature, got: {err:?}"
    );

    generator.pop_scope();
}

#[test]
fn test_cascade_field_assignment_arg_hoisted() {
    // obj msg1: (self.x := 5); msg2
    //
    // Before fix, `let State1 = maps:put(...)` was nested inside the first
    // send call's argument list and went out of scope. After fix, the binding
    // is hoisted before the send call.
    let mut generator = CoreErlangGenerator::new("test");
    generator.push_scope();

    let obj_ident = Expression::Identifier(Identifier::new("obj", Span::new(0, 3)));

    // First message: msg1: (self.x := 5)
    let field_assignment = Expression::Assignment {
        target: Box::new(Expression::FieldAccess {
            receiver: Box::new(Expression::Identifier(Identifier::new(
                "self",
                Span::new(10, 14),
            ))),
            field: Identifier::new("x", Span::new(15, 16)),
            span: Span::new(10, 16),
        }),
        value: Box::new(Expression::Literal(Literal::Integer(5), Span::new(20, 21))),
        type_annotation: None,
        span: Span::new(10, 21),
    };

    let first_msg = Expression::MessageSend {
        receiver: Box::new(obj_ident),
        selector: MessageSelector::Keyword(vec![KeywordPart::new("msg1:", Span::new(4, 9))]),
        arguments: vec![field_assignment],
        is_cast: false,
        span: Span::new(0, 22),
    };

    // Second message: msg2 (unary, no args)
    let cascade = Expression::Cascade {
        receiver: Box::new(first_msg),
        messages: vec![CascadeMessage::new(
            MessageSelector::Unary("msg2".into()),
            vec![],
            Span::new(24, 28),
        )],
        span: Span::new(0, 28),
    };

    let doc = render_threaded(&mut generator, &cascade);
    let output = doc.to_pretty_string();

    // The state binding must appear BEFORE the send call, not inside it.
    // _Receiver@1 takes temp var 1, so the val var is _Val@2.
    // Correct pattern:
    //   let _Val@2 = 5 in let State1 = call 'maps':'put'('x', _Val@2, State) in
    //   let _ = call 'beamtalk_message_dispatch':'send'(..., [_Val@2]) in ...
    assert_has(
        "State binding should be hoisted before send call.",
        &output,
        &["let _Val@2 = 5 in let State1 = call 'maps':'put'('x', _Val@2, State) in"],
    );

    // The argument to the send call should be the val var, not the full assignment
    assert_has(
        "Argument should be the val var _Val@2.",
        &output,
        &["'msg1:', [_Val@2]"],
    );

    // The second message should be able to reference State1 (it's in scope)
    // Just verify the second message is generated
    assert_has("Should have second message.", &output, &["'msg2'"]);

    generator.pop_scope();
}

#[test]
fn test_cascade_multiple_field_assignments_state_threading() {
    // obj msg1: (self.x := 5); msg2: (self.y := 10)
    //
    // The second field assignment should reference State1 (from the first),
    // and produce State2.
    let mut generator = CoreErlangGenerator::new("test");
    generator.push_scope();

    let obj_ident = Expression::Identifier(Identifier::new("obj", Span::new(0, 3)));

    // First message: msg1: (self.x := 5)
    let field_assign_x = Expression::Assignment {
        target: Box::new(Expression::FieldAccess {
            receiver: Box::new(Expression::Identifier(Identifier::new(
                "self",
                Span::new(10, 14),
            ))),
            field: Identifier::new("x", Span::new(15, 16)),
            span: Span::new(10, 16),
        }),
        value: Box::new(Expression::Literal(Literal::Integer(5), Span::new(20, 21))),
        type_annotation: None,
        span: Span::new(10, 21),
    };

    let first_msg = Expression::MessageSend {
        receiver: Box::new(obj_ident),
        selector: MessageSelector::Keyword(vec![KeywordPart::new("msg1:", Span::new(4, 9))]),
        arguments: vec![field_assign_x],
        is_cast: false,
        span: Span::new(0, 22),
    };

    // Second message: msg2: (self.y := 10)
    let field_assign_y = Expression::Assignment {
        target: Box::new(Expression::FieldAccess {
            receiver: Box::new(Expression::Identifier(Identifier::new(
                "self",
                Span::new(30, 34),
            ))),
            field: Identifier::new("y", Span::new(35, 36)),
            span: Span::new(30, 36),
        }),
        value: Box::new(Expression::Literal(Literal::Integer(10), Span::new(40, 42))),
        type_annotation: None,
        span: Span::new(30, 42),
    };

    let cascade = Expression::Cascade {
        receiver: Box::new(first_msg),
        messages: vec![CascadeMessage::new(
            MessageSelector::Keyword(vec![KeywordPart::new("msg2:", Span::new(24, 29))]),
            vec![field_assign_y],
            Span::new(24, 43),
        )],
        span: Span::new(0, 43),
    };

    let doc = render_threaded(&mut generator, &cascade);
    let output = doc.to_pretty_string();

    // _Receiver@1 takes temp var 1, so val vars are _Val@2 and _Val@3.
    // First field assignment: State → State1
    assert_has(
        "First assignment should produce State1.",
        &output,
        &["let State1 = call 'maps':'put'('x', _Val@2, State) in"],
    );

    // Second field assignment: State1 → State2
    assert_has(
        "Second assignment should reference State1 and produce State2.",
        &output,
        &["let State2 = call 'maps':'put'('y', _Val@3, State1) in"],
    );

    generator.pop_scope();
}

/// BT-4679: the former `test_erlang_interop_direct_call_keyword_single_arg`,
/// `..._keyword_multi_arg`, `..._zero_arg` and `..._parenthesized_receiver` tests:
/// `Erlang <module> <selector>` routes through `beamtalk_erlang_proxy:direct_call/4`
/// (binary→charlist coercion support) with no proxy map and no runtime dispatch.
/// `test_erlang_interop_direct_call_coercion_mode` already loops over its own table.
#[test]
fn test_erlang_interop_direct_call_table() {
    // (label, module, parenthesised receiver, selector, arguments, has, lacks)
    #[allow(clippy::type_complexity)]
    let cases: Vec<(
        &str,
        &str,
        bool,
        MessageSelector,
        Vec<Expression>,
        Vec<&str>,
        Vec<&str>,
    )> = vec![
        (
            // `Erlang lists reverse: xs`
            "keyword single argument",
            "lists",
            false,
            MessageSelector::Keyword(vec![KeywordPart::new("reverse:", Span::new(13, 21))]),
            vec![Expression::Identifier(Identifier::new(
                "xs",
                Span::new(22, 24),
            ))],
            vec!["call 'beamtalk_erlang_proxy':'direct_call'("],
            vec!["ErlangModule", "beamtalk_message_dispatch"],
        ),
        (
            // `Erlang lists seq: 1 with: 10`
            "keyword multiple arguments",
            "lists",
            false,
            MessageSelector::Keyword(vec![
                KeywordPart::new("seq:", Span::new(13, 17)),
                KeywordPart::new("with:", Span::new(20, 25)),
            ]),
            vec![
                Expression::Literal(Literal::Integer(1), Span::new(18, 19)),
                Expression::Literal(Literal::Integer(10), Span::new(26, 28)),
            ],
            vec!["call 'beamtalk_erlang_proxy':'direct_call'("],
            vec!["ErlangModule"],
        ),
        (
            // `Erlang erlang node`: unary selector, zero arguments
            "unary zero arguments",
            "erlang",
            false,
            MessageSelector::Unary("node".into()),
            vec![],
            vec!["call 'beamtalk_erlang_proxy':'direct_call'('erlang', 'node', [], 'stock')"],
            vec![],
        ),
        (
            // `(Erlang lists) reverse: xs` with a genuine `Parenthesized` AST node must
            // hit the same direct-call fast path as the unparenthesized form — the shared
            // `beamtalk_core::ffi_receiver::erlang_module_of_receiver` recognizer peels
            // parens so codegen and the LSP queries agree on this canonical form.
            "parenthesized receiver",
            "lists",
            true,
            MessageSelector::Keyword(vec![KeywordPart::new("reverse:", Span::new(15, 23))]),
            vec![Expression::Identifier(Identifier::new(
                "xs",
                Span::new(24, 26),
            ))],
            vec!["call 'beamtalk_erlang_proxy':'direct_call'("],
            vec!["ErlangModule", "beamtalk_message_dispatch"],
        ),
    ];
    for (label, module, parenthesized, selector, arguments, has, lacks) in &cases {
        let mut generator = CoreErlangGenerator::new("test");
        let inner = Expression::MessageSend {
            receiver: Box::new(Expression::ClassReference {
                name: Identifier::new("Erlang", Span::new(0, 6)),
                span: Span::new(0, 6),
                package: None,
            }),
            selector: MessageSelector::Unary((*module).into()),
            arguments: vec![],
            is_cast: false,
            span: Span::new(0, 12),
        };
        let receiver = if *parenthesized {
            Expression::Parenthesized {
                expression: Box::new(inner),
                span: Span::new(0, 14),
            }
        } else {
            inner
        };
        let output = generator
            .generate_message_send(&receiver, selector, arguments)
            .unwrap()
            .to_pretty_string();
        assert_has(label, &output, has);
        assert_lacks(label, &output, lacks);
    }
}

#[test]
fn test_bt2685_parenthesized_erlang_ffi_error_routes_to_proxy() {
    // `(Erlang beamtalk_console) error: msg` is an Erlang FFI call to a
    // function named `error`, NOT the `Object >> error:` error-signaling intrinsic.
    // The receiver is wrapped in `Parenthesized` (the canonical `(Erlang mod)` form),
    // which the FFI-receiver check must peel through. Regression for the bug where
    // `Console error:` raised a `user_error` instead of writing to stderr.
    let mut generator = CoreErlangGenerator::new("test");

    let inner_receiver = Expression::MessageSend {
        receiver: Box::new(Expression::ClassReference {
            name: Identifier::new("Erlang", Span::new(1, 7)),
            span: Span::new(1, 7),
            package: None,
        }),
        selector: MessageSelector::Unary("beamtalk_console".into()),
        arguments: vec![],
        is_cast: false,
        span: Span::new(1, 24),
    };
    // The parser wraps `(Erlang beamtalk_console)` in a Parenthesized node.
    let receiver = Expression::Parenthesized {
        expression: Box::new(inner_receiver),
        span: Span::new(0, 25),
    };
    let selector = MessageSelector::Keyword(vec![KeywordPart::new("error:", Span::new(26, 32))]);
    let arguments = vec![Expression::Literal(
        Literal::String("boom".into()),
        Span::new(33, 39),
    )];

    let doc = generator
        .generate_message_send(&receiver, &selector, &arguments)
        .unwrap();
    let output = doc.to_pretty_string();

    // The regression: error-signaling (`Object >> error:`) must NOT fire. It
    // routes to the Erlang FFI proxy instead (the parenthesized receiver compiles
    // to an `ErlangModule` proxy map dispatched at runtime to `beamtalk_console:error`).
    assert_lacks(
        "Must NOT generate the error-signaling intrinsic",
        &output,
        &["user_error", "with_message"],
    );
    assert!(
        output.contains("ErlangModule") || output.contains("beamtalk_erlang_proxy"),
        "Should route to the Erlang FFI proxy. Got: {output}"
    );
}

/// BT-4075: the body of method `name` in `code` (up to the next top-level fun).
fn method_body<'a>(code: &'a str, name: &str) -> &'a str {
    let start = code
        .match_indices(&format!("\n'{name}'/"))
        .map(|(at, _)| at + 1)
        .find(|&at| {
            code[at..]
                .lines()
                .next()
                .is_some_and(|l| l.contains(" = fun "))
        })
        .unwrap_or_else(|| panic!("no method {name}:\n{code}"));
    let rest = &code[start..];
    let end = rest[1..].find("\n'").map_or(rest.len(), |i| i + 1);
    &rest[..end]
}

#[test]
fn test_bt4075_error_on_untyped_receiver_guards_class_objects() {
    // `obj error:` with an untyped receiver: a class object whose class side
    // understands `error:` takes the ordinary send (`Result class>>error:`),
    // anything else raises in place.
    let code = codegen("Object subclass: Probe\n  raise: msg via: obj => obj error: msg\n");
    let body = method_body(&code, "raise:via:");
    assert_has(
        "untyped `error:` receiver must be guarded by class_object_understands",
        body,
        &["'beamtalk_class_dispatch':'class_object_understands'("],
    );
    assert_has(
        "class-object branch must send `error:`",
        body,
        &["'beamtalk_message_dispatch':'send'(", "'error:', ["],
    );
    assert_has(
        "instance branch must keep the user_error raise",
        body,
        &["'user_error'"],
    );
}

#[test]
fn test_bt4075_self_error_in_instance_method_stays_unguarded_intrinsic() {
    let code = codegen("Object subclass: Probe\n  boom => self error: \"x\"\n");
    let body = method_body(&code, "boom");
    assert_has(
        "`self error:` in an instance method must raise user_error",
        body,
        &["'user_error'"],
    );
    assert_lacks(
        "`self` in an instance method is never a class object",
        body,
        &["class_object_understands"],
    );
}

#[test]
fn test_bt4075_self_error_in_class_method_guards_class_side_send() {
    // `self` in a class method is a class object: a class-side `error:` takes a
    // class-side self-send, otherwise `Object>>error:` raises as before.
    let code = codegen("Object subclass: Probe\n  class boom => self error: \"x\"\n");
    let body = method_body(&code, "class_boom");
    assert_has(
        "class-method `self error:` must be guarded",
        body,
        &["'beamtalk_class_dispatch':'class_object_understands'("],
    );
    assert_has(
        "class-method `self error:` must self-send, not be a class send",
        body,
        &["'beamtalk_class_dispatch':'class_self_send'("],
    );
    assert_has(
        "class-method `self error:` without a class-side `error:` must still raise",
        body,
        &["'user_error'"],
    );
}

#[test]
fn test_bt4924_parenthesized_self_error_in_class_method_is_still_class_self() {
    // `(self) error:` is classified by the same paren-transparent rule as
    // `self error:` (`Expression::is_self`), so in a class method it is the
    // guarded class-side send, never the bare instance raise.
    let code = codegen("Object subclass: Probe\n  class boom => (self) error: \"x\"\n");
    let body = method_body(&code, "class_boom");
    assert_has(
        "class-method `(self) error:` must be guarded",
        body,
        &[
            "'beamtalk_class_dispatch':'class_object_understands'(",
            "'beamtalk_class_dispatch':'class_self_send'(",
        ],
    );
}

#[test]
fn test_bt4075_actor_error_on_untyped_receiver_replies_with_its_answer() {
    // A class object's class-side `error:` answers a value, so an actor
    // method ending in `obj error: msg` must reply with it (no bare
    // never-returns emission). `self error:` keeps the bare raise.
    let code = codegen(
        "Actor subclass: Probe\n  state: n = 0\n  raise: msg via: obj => obj error: msg\n  boom => self error: \"x\"\n",
    );
    let guarded = code
        .lines()
        .find(|l| l.contains("'class_object_understands'("))
        .unwrap_or_else(|| panic!("no guarded error: send:\n{code}"));
    assert_has(
        "`obj error:` as the last statement must reply with its answer",
        guarded,
        &["{'reply', _CellReply, "],
    );
    let raise = code
        .lines()
        .find(|l| l.contains("'user_error'") && !l.contains("class_object_understands"))
        .unwrap_or_else(|| panic!("no bare `self error:` raise:\n{code}"));
    assert!(
        raise
            .find("'raise'(")
            .is_some_and(|at| at < raise.find("'reply'").unwrap_or(usize::MAX)),
        "`self error:` raises before anything could reply. Got:\n{raise}"
    );
}

#[test]
fn test_bt4075_actor_logger_error_last_statement_replies() {
    // `Logger error:` answers nil: as the last statement it must reply, not
    // be emitted bare as a never-returning `error:`.
    let code = codegen("Actor subclass: Probe\n  state: n = 0\n  log: msg => Logger error: msg\n");
    let line = code
        .lines()
        .find(|l| l.contains("'beamtalk_logging_config':'log'"))
        .unwrap_or_else(|| panic!("no Logger log call:\n{code}"));
    assert_has(
        "`Logger error:` as the last statement must reply",
        line,
        &["{'reply', _CellReply, "],
    );
}

#[test]
fn test_erlang_interop_proxy_still_works_for_standalone() {
    // `Erlang lists` (standalone, no chained call) → proxy map (unchanged)
    let mut generator = CoreErlangGenerator::new("test");

    let receiver = Expression::ClassReference {
        name: Identifier::new("Erlang", Span::new(0, 6)),
        span: Span::new(0, 6),
        package: None,
    };
    let selector = MessageSelector::Unary("lists".into());

    let doc = generator
        .generate_message_send(&receiver, &selector, &[])
        .unwrap();
    let output = doc.to_pretty_string();

    assert_has(
        "Standalone Erlang lists should still create proxy",
        &output,
        &["ErlangModule"],
    );
    assert_has(
        "Proxy should contain module name",
        &output,
        &["'module' => 'lists'"],
    );
}

#[test]
fn test_erlang_interop_cached_proxy_uses_runtime_dispatch() {
    // `proxy reverse: xs` where proxy is an Identifier (cached proxy)
    // Should use runtime dispatch, not direct call
    let mut generator = CoreErlangGenerator::new("test");

    let receiver = Expression::Identifier(Identifier::new("proxy", Span::new(0, 5)));
    let selector = MessageSelector::Keyword(vec![KeywordPart::new("reverse:", Span::new(6, 14))]);
    let arguments = vec![Expression::Identifier(Identifier::new(
        "xs",
        Span::new(15, 17),
    ))];

    let doc = generator
        .generate_message_send(&receiver, &selector, &arguments)
        .unwrap();
    let output = doc.to_pretty_string();

    assert_has(
        "Cached proxy should use runtime dispatch",
        &output,
        &["beamtalk_message_dispatch"],
    );
    assert_lacks(
        "Cached proxy should not use direct call",
        &output,
        &["call 'lists'"],
    );
}

#[test]
fn test_erlang_interop_protocol_selectors_not_optimized() {
    // `(Erlang lists) printString` should NOT emit `call 'lists':'printString'()`
    // It should fall through to runtime dispatch for the proxy's inherited method.
    let mut generator = CoreErlangGenerator::new("test");

    let inner_receiver = Expression::MessageSend {
        receiver: Box::new(Expression::ClassReference {
            name: Identifier::new("Erlang", Span::new(0, 6)),
            span: Span::new(0, 6),
            package: None,
        }),
        selector: MessageSelector::Unary("lists".into()),
        arguments: vec![],
        is_cast: false,
        span: Span::new(0, 12),
    };
    let selector = MessageSelector::Unary("printString".into());

    let doc = generator
        .generate_message_send(&inner_receiver, &selector, &[])
        .unwrap();
    let output = doc.to_pretty_string();

    assert_lacks(
        "printString should not be optimized as direct Erlang call",
        &output,
        &["call 'lists':'printString'"],
    );
    assert!(
        output.contains("beamtalk_message_dispatch")
            || output.contains("beamtalk_primitive")
            || output.contains("ErlangModule"),
        "printString should use runtime dispatch or proxy. Got: {output}"
    );
}

#[test]
fn test_erlang_interop_direct_call_coercion_mode() {
    // BT-4153: the emitted direct_call/4 carries the precomputed coercion
    // mode — 'stock' for stock modules, 'beamtalk' for beamtalk_* and bt@*
    // modules.
    for (module, mode) in [
        ("lists", "stock"),
        ("beamtalk_stream", "beamtalk"),
        ("bt@stdlib@list", "beamtalk"),
    ] {
        let mut generator = CoreErlangGenerator::new("test");
        let inner_receiver = Expression::MessageSend {
            receiver: Box::new(Expression::ClassReference {
                name: Identifier::new("Erlang", Span::new(0, 6)),
                span: Span::new(0, 6),
                package: None,
            }),
            selector: MessageSelector::Unary(module.into()),
            arguments: vec![],
            is_cast: false,
            span: Span::new(0, 12),
        };
        let selector =
            MessageSelector::Keyword(vec![KeywordPart::new("reverse:", Span::new(13, 21))]);
        let arguments = vec![Expression::Identifier(Identifier::new(
            "xs",
            Span::new(22, 24),
        ))];

        let doc = generator
            .generate_message_send(&inner_receiver, &selector, &arguments)
            .unwrap();
        let output = doc.to_pretty_string();

        assert_has(
            &format!("Module {module} should emit mode '{mode}'"),
            &output,
            &[
                format!("'direct_call'('{module}', 'reverse', [").as_str(),
                format!("], '{mode}')").as_str(),
            ],
        );
    }
}

#[test]
fn test_erlang_interop_bare_class_protocol_selector_falls_through() {
    // `Erlang class` (receiver is directly the bare
    // `Erlang` class reference, selector is the class-protocol `class`) must
    // NOT construct an `ErlangModule` proxy for a module literally named
    // `class` — it falls through to normal class-side dispatch.
    let mut generator = CoreErlangGenerator::new("test");

    let receiver = Expression::ClassReference {
        name: Identifier::new("Erlang", Span::new(0, 6)),
        span: Span::new(0, 6),
        package: None,
    };
    let selector = MessageSelector::Unary("class".into());

    let doc = generator
        .generate_message_send(&receiver, &selector, &[])
        .unwrap();
    let output = doc.to_pretty_string();

    assert_lacks(
        "`Erlang class` must not build a module proxy",
        &output,
        &["ErlangModule"],
    );
    assert_lacks(
        "`Erlang class` must not be treated as a module named 'class'",
        &output,
        &["'module' => 'class'"],
    );
}

#[test]
fn test_erlang_interop_package_qualified_not_treated_as_ffi() {
    // `json@Erlang lists` — a package-qualified `Erlang` names a
    // different, package-scoped class, not the compiler's built-in FFI
    // bridge, so it must not be optimized as a direct Erlang call or
    // construct an `ErlangModule` proxy.
    let mut generator = CoreErlangGenerator::new("test");

    let receiver = Expression::ClassReference {
        name: Identifier::new("Erlang", Span::new(5, 11)),
        span: Span::new(0, 11),
        package: Some(Identifier::new("json", Span::new(0, 4))),
    };
    let selector = MessageSelector::Unary("lists".into());

    let doc = generator
        .generate_message_send(&receiver, &selector, &[])
        .unwrap();
    let output = doc.to_pretty_string();

    assert_lacks(
        "Package-qualified `Erlang` must not build an FFI module proxy",
        &output,
        &["ErlangModule"],
    );
}

#[test]
fn test_cross_file_value_object_subclass_without_index() {
    // Without the superclass index, a class whose parent is not in the hierarchy
    // defaults to actor codegen (the old broken behavior).
    let src = "MyParent subclass: MyChild\n  getValue => 42";
    let tokens = beamtalk_core::source_analysis::lex_with_eof(src);
    let (module, _diags) = beamtalk_core::source_analysis::parse(tokens);
    let result = generate_module(&module, CodegenOptions::new("my_child"));
    assert!(result.is_ok());
    let code = result.unwrap();
    // Without index, defaults to actor (gen_server)
    assert_has(
        "Without superclass index, unknown parent should default to actor.",
        &code,
        &["'gen_server'"],
    );
}

#[test]
fn test_cross_file_value_object_subclass_with_index() {
    // With the superclass index providing the chain MyParent → Object,
    // the compiler should generate value-type code (no gen_server).
    let src = "MyParent subclass: MyChild\n  getValue => 42";
    let tokens = beamtalk_core::source_analysis::lex_with_eof(src);
    let (module, _diags) = beamtalk_core::source_analysis::parse(tokens);
    let mut superclass_index = std::collections::HashMap::new();
    superclass_index.insert("MyParent".to_string(), "Object".to_string());
    let result = generate_module(
        &module,
        CodegenOptions::new("my_child").with_class_superclass_index(superclass_index),
    );
    assert!(result.is_ok());
    let code = result.unwrap();
    // With index, should be value-type (no gen_server)
    assert_lacks(
        "With superclass index showing MyParent → Object, should generate value-type code.",
        &code,
        &["'gen_server'"],
    );
}

#[test]
fn test_cross_file_actor_subclass_with_index() {
    // With the superclass index providing the chain MyActor → Actor,
    // the compiler should still generate actor code (gen_server).
    let src = "MyActor subclass: MySpecialActor\n  getValue => 42";
    let tokens = beamtalk_core::source_analysis::lex_with_eof(src);
    let (module, _diags) = beamtalk_core::source_analysis::parse(tokens);
    let mut superclass_index = std::collections::HashMap::new();
    superclass_index.insert("MyActor".to_string(), "Actor".to_string());
    let result = generate_module(
        &module,
        CodegenOptions::new("my_special_actor").with_class_superclass_index(superclass_index),
    );
    assert!(result.is_ok());
    let code = result.unwrap();
    // With index showing MyActor → Actor, should still be actor
    assert_has(
        "With superclass index showing MyActor → Actor, should generate actor code.",
        &code,
        &["'gen_server'"],
    );
}

#[test]
fn test_bt855_erlang_interop_wrapper_pure_block_no_warning() {
    // A pure block passed to an Erlang call site should generate a plain
    // Tier 1 fun with no wrapper and no warning.
    //
    // Beamtalk: `Erlang lists map: [:x | x + 1] to: items`
    // Expected: `call 'lists':'map'(fun(X) -> X + 1 end, Items)` — no wrapper
    let mut generator = CoreErlangGenerator::new("test");

    let inner_receiver = Expression::MessageSend {
        receiver: Box::new(Expression::ClassReference {
            name: Identifier::new("Erlang", Span::new(0, 6)),
            span: Span::new(0, 6),
            package: None,
        }),
        selector: MessageSelector::Unary("lists".into()),
        arguments: vec![],
        is_cast: false,
        span: Span::new(0, 12),
    };

    // Pure block: [:x | x + 1]
    let pure_block = Expression::Block(Block::new(
        vec![BlockParameter::new("x", Span::new(1, 2))],
        vec![bare(Expression::MessageSend {
            receiver: Box::new(Expression::Identifier(Identifier::new(
                "x",
                Span::new(5, 6),
            ))),
            selector: MessageSelector::Binary("+".into()),
            arguments: vec![Expression::Literal(Literal::Integer(1), Span::new(9, 10))],
            is_cast: false,
            span: Span::new(5, 10),
        })],
        Span::new(0, 11),
    ));

    let selector = MessageSelector::Keyword(vec![
        KeywordPart::new("map:", Span::new(13, 17)),
        KeywordPart::new("to:", Span::new(20, 23)),
    ]);
    let arguments = vec![
        pure_block,
        Expression::Identifier(Identifier::new("items", Span::new(24, 29))),
    ];

    let doc = generator
        .generate_message_send(&inner_receiver, &selector, &arguments)
        .unwrap();
    let output = doc.to_pretty_string();

    // Pure block — no wrapper, no extra let-binding for BtBlock
    assert_has(
        "Should emit proxy-routed Erlang call",
        &output,
        &["call 'beamtalk_erlang_proxy':'direct_call'('lists', 'map',"],
    );
    assert_lacks(
        "Pure block should not generate BtBlock wrapper",
        &output,
        &["BtBlock"],
    );
    // No warnings emitted for pure blocks
    assert!(
        generator.codegen_warnings.is_empty(),
        "Pure block at Erlang boundary should not emit a warning. Got: {:?}",
        generator.codegen_warnings
    );
}

#[test]
fn test_bt855_collect_pure_block_no_warning() {
    // `collect:` with a pure block should NOT emit a warning.
    // Pure blocks compile to Tier 1 and are passed directly to lists:map.
    let src = "
Actor subclass: Processor
  process: items =>
    items collect: [:x | x + 1]
";
    let tokens = beamtalk_core::source_analysis::lex_with_eof(src);
    let (module, _diags) = beamtalk_core::source_analysis::parse(tokens);
    let result = generate_module_with_warnings(&module, CodegenOptions::new("processor"));
    let generated = result.expect("codegen should succeed");

    // Pure block — no warnings
    assert!(
        generated.warnings.is_empty(),
        "Pure block at collect: should not emit a warning. Got: {:?}",
        generated.warnings
    );
    // The block should be passed directly to lists:map (Tier 1 path)
    assert_has(
        "collect: should use lists:map",
        &generated.code,
        &["'lists':'map'"],
    );
    // No BtBlock wrapper for pure blocks
    assert_lacks(
        "Pure block should not have BtBlock wrapper.",
        &generated.code,
        &["BtBlock"],
    );
}

#[test]
fn test_bt855_generate_erlang_interop_block_pure_returns_tier1() {
    // generate_erlang_interop_block on a pure block returns the plain Tier 1 fun.
    let mut generator = CoreErlangGenerator::new("test");

    let pure_block = Block::new(
        vec![BlockParameter::new("x", Span::new(0, 1))],
        vec![bare(Expression::MessageSend {
            receiver: Box::new(Expression::Identifier(Identifier::new(
                "x",
                Span::new(3, 4),
            ))),
            selector: MessageSelector::Binary("+".into()),
            arguments: vec![Expression::Literal(Literal::Integer(1), Span::new(7, 8))],
            is_cast: false,
            span: Span::new(3, 8),
        })],
        Span::new(0, 9),
    );

    let doc = generator
        .generate_erlang_interop_block(&pure_block)
        .unwrap();
    let output = doc.to_pretty_string();

    assert_has("Should generate a fun", &output, &["fun ("]);
    assert_lacks(
        "Pure block should not generate a BtBlock",
        &output,
        &["BtBlock"],
    );
    assert_lacks(
        "Pure block wrapper should not have StateAcc",
        &output,
        &["StateAcc"],
    );
}

#[test]
fn test_bt3986_generate_erlang_interop_block_stateful_is_internal_error() {
    // BT-3986: a block literal that writes a captured local never reaches an
    // Erlang call site (semantic analysis rejects it, ADR 0133 `Escape::Ffi`);
    // if one does, codegen raises an internal error rather than emitting a
    // wrapper that silently drops the write.
    let mut generator = CoreErlangGenerator::new("test");

    // Stateful block: [:x | count := count + x]
    let stateful_block = Block::new(
        vec![BlockParameter::new("x", Span::new(0, 1))],
        vec![bare(Expression::Assignment {
            target: Box::new(Expression::Identifier(Identifier::new(
                "count",
                Span::new(3, 8),
            ))),
            value: Box::new(Expression::MessageSend {
                receiver: Box::new(Expression::Identifier(Identifier::new(
                    "count",
                    Span::new(12, 17),
                ))),
                selector: MessageSelector::Binary("+".into()),
                arguments: vec![Expression::Identifier(Identifier::new(
                    "x",
                    Span::new(20, 21),
                ))],
                is_cast: false,
                span: Span::new(12, 21),
            }),
            type_annotation: None,
            span: Span::new(3, 21),
        })],
        Span::new(0, 22),
    );

    let err = generator
        .generate_erlang_interop_block(&stateful_block)
        .expect_err("a stateful block at an Erlang boundary is an internal error");
    assert!(
        matches!(&err, CodeGenError::Internal(m) if m.contains("count") && m.contains("Escape::Ffi")),
        "Got: {err:?}"
    );
}

/// BT-4679: the former `test_cast_send_to_non_self_receiver_uses_dispatch_cast`,
/// `test_cast_send_to_non_self_keyword_receiver_uses_dispatch_cast` and
/// `test_cast_self_send_routes_to_mailbox` tests: `generate_cast_send` on a built AST.
/// (`test_cast_send_in_actor_method_compiles` goes through source and stays separate.)
#[test]
fn test_generate_cast_send_table() {
    // (label, receiver name, selector, arguments, must contain, must not contain)
    #[allow(clippy::type_complexity)]
    let cases: Vec<(
        &str,
        &str,
        MessageSelector,
        Vec<Expression>,
        Vec<&str>,
        Vec<&str>,
    )> = vec![
        (
            // `someActor increment!` should generate beamtalk_message_dispatch:cast/3
            "unary cast to a non-self receiver",
            "someActor",
            MessageSelector::Unary("increment".into()),
            vec![],
            vec!["beamtalk_message_dispatch':'cast'(", "'increment'"],
            vec!["beamtalk_message_dispatch':'send'"],
        ),
        (
            // `someActor setValue: 42!` should generate beamtalk_message_dispatch:cast/3
            "keyword cast to a non-self receiver",
            "someActor",
            MessageSelector::Keyword(vec![KeywordPart::new("setValue:", Span::new(10, 19))]),
            vec![Expression::Literal(Literal::Integer(42), Span::new(20, 22))],
            vec!["beamtalk_message_dispatch':'cast'(", "'setValue:'", "42"],
            vec![],
        ),
        (
            // `self increment!` in actor context routes through the mailbox
            // (beamtalk_message_dispatch:cast/3), BT-3998, and is not dispatched inline.
            // CoreErlangGenerator::new defaults to Actor context: self-sends are valid.
            "self cast routes to the mailbox",
            "self",
            MessageSelector::Unary("increment".into()),
            vec![],
            vec!["'beamtalk_message_dispatch':'cast'(", "'increment'"],
            vec!["safe_dispatch"],
        ),
    ];
    for (label, receiver_name, selector, arguments, has, lacks) in &cases {
        let mut generator = CoreErlangGenerator::new("test");
        let receiver = Expression::Identifier(Identifier::new(*receiver_name, Span::new(0, 9)));
        let output = generator
            .generate_cast_send(&receiver, selector, arguments)
            .unwrap()
            .to_pretty_string();
        assert_has(label, &output, has);
        assert_lacks(label, &output, lacks);
    }
}

#[test]
fn test_cast_send_in_actor_method_compiles() {
    // `counter increment!` as a statement in an actor method compiles
    // to Core Erlang that calls beamtalk_message_dispatch:cast/3.
    let src = "Actor subclass: Sender\n  state: target = nil\n\n  fire =>\n    target increment!\n    \"done\"\n";
    let code = codegen_named(src, "sender");

    assert_has(
        "Should generate beamtalk_message_dispatch:cast/3 for cast send.",
        &code,
        &["beamtalk_message_dispatch':'cast'("],
    );
    assert_has(
        "Should include 'increment' selector atom.",
        &code,
        &["'increment'"],
    );
    // Verify the cast send is non-last (wrapped in let binding to discard result)
    assert_has(
        "Cast send should be wrapped in let to discard its result.",
        &code,
        &["let _Unit = let _ = call 'beamtalk_message_dispatch':'cast'("],
    );
    // BT-6186: the cast itself evaluates to `nil`, not the runtime's `ok`.
    assert_has(
        "A cast evaluates to nil.",
        &code,
        &["'increment', []) in 'nil' in"],
    );
}

#[test]
fn test_cast_as_last_statement_of_method_answers_nil() {
    // BT-6186: a cast is a statement; the last statement of a method body is
    // the method's value, so the method answers `nil`, never `ok`.
    let src = "Actor subclass: Sender\n  state: target = nil\n\n  fire => target increment!\n";
    let code = codegen_named(src, "sender");
    assert_has(
        "Trailing cast answers nil.",
        &code,
        &["'increment', []) in 'nil'"],
    );
}

#[test]
fn test_cast_as_last_statement_of_block_answers_nil() {
    // BT-6186: a block ending in a cast answers `nil`, as an empty block does.
    let src =
        "Actor subclass: Sender\n  state: target = nil\n\n  fire => [target increment!] value\n";
    let code = codegen_named(src, "sender");
    assert_has(
        "Block ending in a cast answers nil.",
        &code,
        &["'increment', []) in 'nil'"],
    );
}

#[test]
fn test_bt938_no_warning_when_binding_table_empty() {
    // With no binding table (empty), validation is skipped — no spurious warnings.
    let src = "
sealed Object subclass: Foo
  doIt => @primitive \"doIt\"
";
    let tokens = beamtalk_core::source_analysis::lex_with_eof(src);
    let (module, _diags) = beamtalk_core::source_analysis::parse(tokens);
    let result = generate_module_with_warnings(
        &module,
        CodegenOptions::new("bt@stdlib@foo").with_bindings(
            primitive_bindings::PrimitiveBindingTable::new(), // empty — no validation
        ),
    );
    let generated = result.expect("codegen should succeed");
    assert!(
        generated.warnings.is_empty(),
        "Empty binding table should skip module-existence validation. Got: {:?}",
        generated.warnings
    );
}

#[test]
fn test_bt938_no_warning_when_module_present_in_bindings() {
    // When the binding table knows about 'Foo', no warning is emitted.
    let src = "
sealed Object subclass: Foo
  doIt => @primitive \"doIt\"
";
    let tokens = beamtalk_core::source_analysis::lex_with_eof(src);
    let (module, _diags) = beamtalk_core::source_analysis::parse(tokens);

    // Build a binding table that includes Foo (so bt@stdlib@foo is known).
    let mut table = primitive_bindings::PrimitiveBindingTable::new();
    table.add_from_module(&module);

    let result = generate_module_with_warnings(
        &module,
        CodegenOptions::new("bt@stdlib@foo").with_bindings(table),
    );
    let generated = result.expect("codegen should succeed");
    assert!(
        generated.warnings.is_empty(),
        "Known module should produce no warning. Got: {:?}",
        generated.warnings
    );
}

#[test]
fn test_bt938_warning_when_module_absent_from_bindings() {
    // Foo has @primitive "doIt" but the binding table only knows about Bar.
    // bt@stdlib@foo is NOT in the known set → diagnostic warning expected.
    let src = "
sealed Object subclass: Foo
  doIt => @primitive \"doIt\"
";
    let tokens = beamtalk_core::source_analysis::lex_with_eof(src);
    let (module, _diags) = beamtalk_core::source_analysis::parse(tokens);

    // Build a binding table that only knows about a different class (Bar, not Foo).
    let other_src = "
sealed Object subclass: Bar
  barOp => @primitive \"barOp\"
";
    let other_tokens = beamtalk_core::source_analysis::lex_with_eof(other_src);
    let (other_module, _) = beamtalk_core::source_analysis::parse(other_tokens);
    let mut table = primitive_bindings::PrimitiveBindingTable::new();
    table.add_from_module(&other_module); // only Bar is known; Foo is absent

    let result = generate_module_with_warnings(
        &module,
        CodegenOptions::new("bt@stdlib@foo").with_bindings(table),
    );
    let generated = result.expect("codegen should succeed (warning, not error)");
    assert!(
        !generated.warnings.is_empty(),
        "Absent module should emit a warning diagnostic"
    );
    let msg = &generated.warnings[0].message;
    assert_has(
        "Warning should mention the missing module",
        msg,
        &["bt@stdlib@foo"],
    );
    assert_has("Warning should mention the selector", msg, &["doIt"]);
    assert_has(
        "Warning should explain the issue",
        msg,
        &["has not been compiled"],
    );
    // Verify the span points at the @primitive expression, not a dummy zero span.
    let primitive_span = match &module.classes[0].methods[0].body[0].expression {
        Expression::Primitive { span, .. } => *span,
        other => panic!("Expected Primitive expression, got: {other:?}"),
    };
    assert_eq!(
        generated.warnings[0].span, primitive_span,
        "Warning span should point at the @primitive expression"
    );
}

#[test]
fn test_bt938_no_warning_for_structural_intrinsics() {
    // @primitive blockValue (unquoted/structural) — no module-existence check needed.
    let src = "
sealed Object subclass: Block
  value => @primitive blockValue
";
    let tokens = beamtalk_core::source_analysis::lex_with_eof(src);
    let (module, _diags) = beamtalk_core::source_analysis::parse(tokens);

    // Binding table only knows about something else — but structurals skip the check.
    let other_src = "
sealed Object subclass: Other
  other => @primitive \"other\"
";
    let other_tokens = beamtalk_core::source_analysis::lex_with_eof(other_src);
    let (other_module, _) = beamtalk_core::source_analysis::parse(other_tokens);
    let mut table = primitive_bindings::PrimitiveBindingTable::new();
    table.add_from_module(&other_module);

    let options = CodegenOptions::new("bt@stdlib@block").with_bindings(table);
    // Use stdlib_mode-aware codegen — but structural intrinsics skip module check.
    let result = generate_module_with_warnings(&module, options);
    let generated = result.expect("codegen should succeed");
    // Structural intrinsics do not trigger the bt@stdlib@X module-existence check.
    let module_warnings: Vec<_> = generated
        .warnings
        .iter()
        .filter(|w| w.message.contains("has not been compiled"))
        .collect();
    assert!(
        module_warnings.is_empty(),
        "Structural intrinsics should not trigger module-existence warning. Got: {module_warnings:?}"
    );
}

#[test]
fn test_bt2233_unmapped_quoted_primitive_errors_in_stdlib_mode() {
    // In stdlib mode, a quoted @primitive in a value-type class with no
    // inline BIF lowering is a hard error (naming class + selector) instead of a
    // silent runtime-dispatch fallback that DNUs at runtime.
    let src = "
sealed Object subclass: Foo
  doIt => @primitive \"doIt\"
";
    let tokens = beamtalk_core::source_analysis::lex_with_eof(src);
    let (module, _diags) = beamtalk_core::source_analysis::parse(tokens);

    let options = CodegenOptions::new("bt@stdlib@foo").with_stdlib_mode(true);
    let result = generate_module_with_warnings(&module, options);
    let err = result.expect_err("unmapped quoted @primitive must fail the stdlib build");
    let msg = err.to_string();
    assert_has("error should name the selector", &msg, &["doIt"]);
    assert_has("error should name the class", &msg, &["Foo"]);
}

#[test]
fn test_bt2233_unmapped_quoted_primitive_warns_outside_stdlib_mode() {
    // Outside stdlib mode (e.g. user FFI @primitive via
    // --allow-primitives) the warn-and-fallback path is preserved — the
    // strict failure is scoped to the stdlib build it protects. The binding
    // table knows a different class, so `bt@stdlib@foo` is absent and the
    // fallback path emits a warning (not a hard error).
    let src = "
sealed Object subclass: Foo
  doIt => @primitive \"doIt\"
";
    let tokens = beamtalk_core::source_analysis::lex_with_eof(src);
    let (module, _diags) = beamtalk_core::source_analysis::parse(tokens);

    let other_src = "
sealed Object subclass: Bar
  barOp => @primitive \"barOp\"
";
    let other_tokens = beamtalk_core::source_analysis::lex_with_eof(other_src);
    let (other_module, _) = beamtalk_core::source_analysis::parse(other_tokens);
    let mut table = primitive_bindings::PrimitiveBindingTable::new();
    table.add_from_module(&other_module); // only Bar is known; Foo is absent

    let options = CodegenOptions::new("bt@stdlib@foo").with_bindings(table);
    let result = generate_module_with_warnings(&module, options);
    let generated = result
        .expect("non-stdlib quoted @primitive must not hard-error (BT-938 warn-and-fallback)");
    assert!(
        generated
            .warnings
            .iter()
            .any(|w| w.message.contains("bt@stdlib@foo")),
        "expected a BT-938 warning about the absent module, got: {:?}",
        generated.warnings
    );
}

// --- intrinsics that send to an actor ---

use super::codegen as codegen_source;

/// Returns `true` if the generated code contains a `beamtalk_actor:sync_send` call
/// with the given selector atom (e.g. `"'fieldNames'"`) as the second argument.
/// Used to assert selector-specific dispatch rather than module-wide presence.
fn has_sync_send_for_selector(code: &str, selector: &str) -> bool {
    code.match_indices("'beamtalk_actor':'sync_send'(")
        .any(|(idx, _)| {
            let end = (idx + 200).min(code.len());
            code[idx..end].contains(selector)
        })
}

/// True when `code` delegates `selector` to `beamtalk_message_dispatch:send/3`.
fn has_message_dispatch_send_for_selector(code: &str, selector: &str) -> bool {
    code.match_indices("'beamtalk_message_dispatch':'send'(")
        .any(|(idx, _)| {
            let end = (idx + 200).min(code.len());
            code[idx..end].contains(selector)
        })
}

/// One expectation on generated Core Erlang for [`FieldCase`].
enum Expect {
    /// `code` contains the text.
    Has(&'static str),
    /// A `beamtalk_message_dispatch:send/3` call carries the selector atom.
    Dispatches(&'static str),
    /// No `beamtalk_actor:sync_send` call carries the selector atom.
    NoSyncSend(&'static str),
}

/// One row of [`test_field_operation_codegen_table`]: a label, a source module and
/// the expectations on its generated code.
struct FieldCase {
    label: &'static str,
    src: &'static str,
    expect: &'static [Expect],
}

/// BT-4679: the former `test_field_names_*`, `test_field_at_*`, `test_field_at_put_*`,
/// `test_clear_field_*` and `test_has_field_*` tests (13 cases, 34 assertions). The
/// rationale for each row is its comment.
///
/// ADR 0124 §1/§4f/B4 — `clearField:`/`hasField:` mirror `fieldAt:put:`/`fieldAt:`'s
/// own sync_send-avoidance cases.
#[test]
#[allow(clippy::too_many_lines)] // a data table: one entry per former test
fn test_field_operation_codegen_table() {
    use Expect::{Dispatches, Has, NoSyncSend};
    let cases = [
        // fieldNames on a non-self receiver must go through
        // beamtalk_message_dispatch:send/3, which sync_sends actors, class_sends class objects, and answers primitive
        // values in-process. It must never pull `element(4, R)` from a receiver
        // it merely assumed to be an actor (BT-4264: badarg on Integer, Binary,
        // Bitstring, List, ...).
        FieldCase {
            label: "fieldNames on other receiver delegates to message dispatch",
            src: concat!(
                "Actor subclass: Srv\n",
                "  state: x = 0\n\n",
                "  run: other =>\n",
                "    other fieldNames\n",
            ),
            expect: &[Dispatches("'fieldNames'"), NoSyncSend("'fieldNames'")],
        },
        // BT-4148: a `#beamtalk_object{}` receiver of `fieldAt:` may be an actor
        // instance OR a class object; only `beamtalk_message_dispatch:send/3`
        // (`classify_receiver`) tells them apart. A direct `sync_send` sent a
        // class object the actor message shape and crashed its gen_server.
        // The primitive-receiver error stays inline.
        FieldCase {
            label: "fieldAt: on object receiver delegates to message dispatch",
            src: concat!(
                "Actor subclass: Srv\n",
                "  state: x = 0\n\n",
                "  run: other with: name =>\n",
                "    other fieldAt: name\n",
            ),
            expect: &[
                Dispatches("'fieldAt:'"),
                NoSyncSend("'fieldAt:'"),
                Has("'immutable_value'"),
            ],
        },
        // BT-4148: as `fieldAt:` above, for `fieldAt:put:`.
        FieldCase {
            label: "fieldAt:put: on object receiver delegates to message dispatch",
            src: concat!(
                "Actor subclass: Srv\n",
                "  state: x = 0\n\n",
                "  run: other with: name with: val =>\n",
                "    other fieldAt: name put: val\n",
            ),
            expect: &[
                Dispatches("'fieldAt:put:'"),
                NoSyncSend("'fieldAt:put:'"),
                Has("'immutable_value'"),
            ],
        },
        // `self fieldNames` inside an actor must NOT route through sync_send.
        // Self is a #beamtalk_object{..., pid: self()} tuple; sync_send(self()) would be
        // gen_server:call(self(), ...) → deadlock. Must use beamtalk_primitive:send(State).
        FieldCase {
            label: "self fieldNames does not sync_send",
            src: concat!(
                "Actor subclass: Srv\n",
                "  state: x = 0\n\n",
                "  getFieldNames =>\n",
                "    self fieldNames\n",
            ),
            expect: &[
                NoSyncSend("'fieldNames'"),
                Has("'beamtalk_primitive':'send'"),
            ],
        },
        // `self fieldAt: name` inside an actor must NOT route through sync_send.
        FieldCase {
            label: "self fieldAt: does not sync_send",
            src: concat!(
                "Actor subclass: Srv\n",
                "  state: x = 0\n\n",
                "  getField: name =>\n",
                "    self fieldAt: name\n",
            ),
            expect: &[
                NoSyncSend("'fieldAt:'"),
                Has("'beamtalk_reflection':'read_field'("),
            ],
        },
        // `self fieldAt: name put: val` inside an actor must NOT route through sync_send.
        // Must thread state update via maps:put so subsequent reads see the new value
        // (BT-1324).
        FieldCase {
            label: "self fieldAt:put: does not sync_send and writes the cell",
            src: concat!(
                "Actor subclass: Srv\n",
                "  state: x = 0\n\n",
                "  setField: name to: val =>\n",
                "    self fieldAt: name put: val\n",
            ),
            expect: &[
                NoSyncSend("'fieldAt:put:'"),
                Has("'beamtalk_actor_state':'put'(Self"),
            ],
        },
        // After `self fieldAt: #x put: val`, subsequent `self fieldAt: #x`
        // must read from the updated state, not the stale snapshot. The maps:put
        // must produce a new State variable (State1) and the subsequent fieldAt:
        // read must use State1, not State0.
        FieldCase {
            label: "self fieldAt:put: then fieldAt: reads the cell",
            src: concat!(
                "Actor subclass: Srv\n",
                "  state: x = 0\n\n",
                "  mutateAndRead =>\n",
                "    self fieldAt: #x put: 42.\n",
                "    self fieldAt: #x\n",
            ),
            expect: &[
                Has("'beamtalk_actor_state':'put'(Self"),
                Has("'beamtalk_reflection':'read_field'("),
            ],
        },
        // clearField: on a non-self receiver delegates to
        // beamtalk_message_dispatch:send/3 (NOT a hand-rolled is_tuple/is_map
        // check, unlike fieldAt:/fieldAt:put: above) — the general dispatcher
        // already classifies actor/class-object/value receivers correctly, so
        // a class-object receiver reaches `dispatch_class_method`'s
        // `'clearField:'` clause instead of being mistaken for a plain actor
        // instance and crashing it with the wrong message shape (found via
        // this issue's own "from outside" BUnit test).
        FieldCase {
            label: "clearField: on other receiver delegates to message dispatch",
            src: concat!(
                "Actor subclass: Srv\n",
                "  state: x = 0\n\n",
                "  run: other with: name =>\n",
                "    other clearField: name\n",
            ),
            expect: &[
                Has("'beamtalk_message_dispatch':'send'"),
                Has("'clearField:'"),
            ],
        },
        // `self clearField: name` inside an actor must NOT route through
        // sync_send (deadlock risk) — must thread state via maps:remove
        // (`lower_stmt_self_clear_field`, mirroring `fieldAt:put:`'s
        // `maps:put`; ADR 0124 §4f).
        FieldCase {
            label: "self clearField: does not sync_send and clears the cell field",
            src: concat!(
                "Actor subclass: Srv\n",
                "  state: x = 0\n\n",
                "  clear: name =>\n",
                "    self clearField: name\n",
            ),
            expect: &[
                NoSyncSend("'clearField:'"),
                Has("'beamtalk_actor_state':'clear'(Self"),
            ],
        },
        // After `self clearField: #x`, a subsequent `self fieldAt: #x` must
        // read from the updated (post-remove) state, not the stale snapshot.
        FieldCase {
            label: "self clearField: then fieldAt: reads the cell",
            src: concat!(
                "Actor subclass: Srv\n",
                "  state: x = 0\n\n",
                "  clearAndRead =>\n",
                "    self clearField: #x.\n",
                "    self fieldAt: #x\n",
            ),
            expect: &[
                Has("'beamtalk_actor_state':'clear'(Self"),
                Has("'beamtalk_reflection':'read_field'("),
            ],
        },
        // `self hasField: name` inside an actor must NOT route through
        // sync_send (deadlock risk) — a pure read via beamtalk_primitive:send,
        // mirroring `fieldAt:`.
        FieldCase {
            label: "self hasField: does not sync_send",
            src: concat!(
                "Actor subclass: Srv\n",
                "  state: x = 0\n\n",
                "  has: name =>\n",
                "    self hasField: name\n",
            ),
            expect: &[
                NoSyncSend("'hasField:'"),
                Has("'beamtalk_actor_state':'has'(Self"),
            ],
        },
        // hasField: on a non-self receiver delegates to
        // beamtalk_message_dispatch:send/3, as clearField: above (a class-object
        // receiver, not just a plain actor instance).
        FieldCase {
            label: "hasField: on other receiver delegates to message dispatch",
            src: concat!(
                "Actor subclass: Srv\n",
                "  state: x = 0\n\n",
                "  run: other with: name =>\n",
                "    other hasField: name\n",
            ),
            expect: &[
                Has("'beamtalk_message_dispatch':'send'"),
                Has("'hasField:'"),
            ],
        },
    ];
    for case in &cases {
        let code = codegen_source(case.src);
        for expect in case.expect {
            match expect {
                Has(text) => assert_has(case.label, &code, &[text]),
                Dispatches(selector) => assert!(
                    has_message_dispatch_send_for_selector(&code, selector),
                    "[{}] expected beamtalk_message_dispatch:send for {selector}. Got:\n{code}",
                    case.label
                ),
                NoSyncSend(selector) => assert!(
                    !has_sync_send_for_selector(&code, selector),
                    "[{}] must not beamtalk_actor:sync_send {selector}. Got:\n{code}",
                    case.label
                ),
            }
        }
    }
}

// --- State-mutation hoisting in block value: apply paths ---

#[test]
fn test_block_value_keyword_field_assignment_arg_hoisted() {
    // [:x | x] value: (self.y := 5)
    //
    // The field-assignment StateN binding must be hoisted before the
    // `let _Fun = ... in apply` wrapper, not nested inside it.
    let mut generator = CoreErlangGenerator::new("test");
    generator.push_scope();

    let field_assignment = Expression::Assignment {
        target: Box::new(Expression::FieldAccess {
            receiver: Box::new(Expression::Identifier(Identifier::new(
                "self",
                Span::new(0, 4),
            ))),
            field: Identifier::new("y", Span::new(5, 6)),
            span: Span::new(0, 6),
        }),
        value: Box::new(Expression::Literal(Literal::Integer(5), Span::new(10, 11))),
        type_annotation: None,
        span: Span::new(0, 11),
    };

    let block_param = BlockParameter {
        name: "x".into(),
        type_annotation: None,
        span: Span::new(0, 1),
    };
    let block = Expression::Block(Block::new(
        vec![block_param],
        vec![bare(Expression::Identifier(Identifier::new(
            "x",
            Span::new(3, 4),
        )))],
        Span::new(0, 5),
    ));

    let send = Expression::MessageSend {
        receiver: Box::new(block),
        selector: MessageSelector::Keyword(vec![KeywordPart::new("value:", Span::new(0, 6))]),
        arguments: vec![field_assignment],
        is_cast: false,
        span: Span::new(0, 20),
    };

    let doc = generator.generate_expression(&send).unwrap();
    let output = doc.to_pretty_string();

    // State binding must appear before the apply, not nested inside it.
    // _Fun@1 = fun_var, _x@2 = block param (from receiver codegen), _Val@3 = hoisted val.
    // Receiver is evaluated first, then args are hoisted.
    assert_has(
        "State binding should be hoisted before apply.",
        &output,
        &["let _Val@3 = 5 in let State1 = call 'maps':'put'('y', _Val@3, State) in"],
    );
    // The apply argument must be the val var, not the full assignment expression.
    assert_has(
        "Apply argument should be val var _Val@3.",
        &output,
        &["apply _Fun@1 (_Val@3)"],
    );
    // Receiver must be evaluated before arguments: Fun binding precedes State binding.
    assert!(
        output.contains("let _Fun@1 = ") && output.find("let _Fun@1 = ") < output.find("State1"),
        "Receiver (_Fun@1) must be bound before State1 mutation. Got:\n{output}"
    );

    generator.pop_scope();
}

#[test]
fn test_value_keyword_guard_field_assignment_arg_hoisted() {
    // someVar value: (self.y := 5)   (unknown receiver — triggers is_function guard)
    //
    // The StateN binding must be outside the `let _ValArgN = ...` binding so it
    // remains in scope after the case expression.
    let mut generator = CoreErlangGenerator::new("test");
    generator.push_scope();

    let field_assignment = Expression::Assignment {
        target: Box::new(Expression::FieldAccess {
            receiver: Box::new(Expression::Identifier(Identifier::new(
                "self",
                Span::new(0, 4),
            ))),
            field: Identifier::new("y", Span::new(5, 6)),
            span: Span::new(0, 6),
        }),
        value: Box::new(Expression::Literal(Literal::Integer(5), Span::new(10, 11))),
        type_annotation: None,
        span: Span::new(0, 11),
    };

    // Non-block, non-FFI receiver → triggers generate_value_keyword_guard
    let recv = Expression::Identifier(Identifier::new("someVar", Span::new(0, 7)));

    let send = Expression::MessageSend {
        receiver: Box::new(recv),
        selector: MessageSelector::Keyword(vec![KeywordPart::new("value:", Span::new(0, 6))]),
        arguments: vec![field_assignment],
        is_cast: false,
        span: Span::new(0, 20),
    };

    let doc = generator.generate_expression(&send).unwrap();
    let output = doc.to_pretty_string();

    // State binding must be hoisted before the _ValArgN binding.
    // _ValRecv@1 is first, _ValArg@2 allocated next (before field_assignment_open),
    // then _Val@3 + State1 from hoisting, then _ValArg@2 = _Val@3.
    assert_has(
        "State binding should be hoisted before _ValArgN binding.",
        &output,
        &["let _Val@3 = 5 in let State1 = call 'maps':'put'('y', _Val@3, State) in"],
    );
    // The _ValArgN should be bound to the val var, not the full assignment expression.
    assert_has(
        "_ValArg@2 should be bound to _Val@3.",
        &output,
        &["let _ValArg@2 = _Val@3 in"],
    );
    // The is_function guard must reference _ValRecv@1.
    assert_has(
        "Guard should check _ValRecv@1.",
        &output,
        &["call 'erlang':'is_function'(_ValRecv@1)"],
    );

    generator.pop_scope();
}

// --- Self-call state threading ---

#[test]
fn test_self_call_non_last_then_field_read_sees_the_callee_write() {
    // `self setup` followed by `self.value`: the self-send runs against the
    // cell, so the subsequent field read (an inline cell read) sees the write.
    let src = concat!(
        "Actor subclass: Srv\n",
        "  state: value = 0\n\n",
        "  setup =>\n",
        "    self.value := 42\n\n",
        "  doWork =>\n",
        "    self setup\n",
        "    self.value\n",
    );
    let code = codegen_source(src);
    assert_has(
        "The self-call runs the callee against the cell.",
        &code,
        &["call 'beamtalk_actor_send':'self_dispatch_cell'(Self, 'setup', [])"],
    );
    assert_has(
        "The field read after the self-call reads the cell.",
        &code,
        &[
            "'maps':'get'('value', call 'erlang':'element'(2, call 'erlang':'get'('$bt_actor_state')))",
        ],
    );
}

#[test]
fn test_self_call_as_last_expression_threads_state() {
    // `self setup` as the last expression must thread NewState
    // into the reply tuple so gen_server state is updated.
    let src = concat!(
        "Actor subclass: Srv\n",
        "  state: value = 0\n\n",
        "  setup =>\n",
        "    self.value := 42\n\n",
        "  doWork =>\n",
        "    self setup\n",
    );
    let code = codegen_source(src);
    // The reply tuple must use the threaded state
    assert_has(
        "Last self-call must extract NewState.",
        &code,
        &["'erlang':'element'(2,"],
    );
    // Reply should use element(1, ...) for the result
    assert_has(
        "Last self-call must extract result via element(1, ...).",
        &code,
        &["'erlang':'element'(1,"],
    );
}

#[test]
fn test_self_call_error_branch_handles_both_error_shapes() {
    // A self-send's error branch must handle TWO distinct shapes
    // returned by safe_dispatch/dispatch, not just one:
    //
    // 1. A caught exception: safe_dispatch/3's try/catch packs it as the
    //    3-tuple {'error', {Type, Reason, Stacktrace}, State} — must be
    //    destructured and routed through beamtalk_exception_handler:reraise/4
    //    (with a selector/class breadcrumb — see
    //    test_self_call_error_branch_threads_selector_class_breadcrumb below)
    //    (passing the whole triple straight to beamtalk_error:raise/1 crashes
    //    with function_clause, since raise/1 only accepts a raw
    //    #beamtalk_error{} record).
    // 2. A plain returned error: dispatch/4's DNU fallback (and other
    //    non-exception error paths) *return* {'error', Error, State} where
    //    Error is a bare #beamtalk_error{} record — never reaching
    //    safe_dispatch's try/catch at all. This shape must still fall through
    //    to a `call 'beamtalk_error':'raise'(Error)` clause, mirroring the
    //    two-clause pattern already used at the handle_cast/handle_info
    //    boundary (gen_server/callbacks.rs) — dropping this fallback clause
    //    would crash a self-send that resolves to DNU with case_clause.
    let src = concat!(
        "Actor subclass: Srv\n",
        "  state: value = 0\n\n",
        "  setup =>\n",
        "    self.value := 42\n\n",
        "  doWork =>\n",
        "    self setup\n",
        "    self.value\n",
    );
    let code = codegen_source(src);

    // Clause 1: destructured triple routed through reraise/4 (with a
    // selector/class breadcrumb).
    assert_has(
        "Self-dispatch error branch must destructure the caught-exception \
         triple via beamtalk_exception_handler:reraise/4",
        &code,
        &["call 'beamtalk_exception_handler':'reraise'("],
    );
    // Clause 2: fallback for a plain #beamtalk_error{} returned (not caught).
    assert_has(
        "Self-dispatch error branch must keep the plain-error fallback clause \
         (e.g. DNU returns from dispatch/4 that never reach safe_dispatch's \
         try/catch)",
        &code,
        &["call 'beamtalk_error':'raise'("],
    );
    // The buggy pre-fix form (raising the whole triple directly) must be gone.
    assert_lacks(
        "Self-dispatch must not pass the raw {Type, Reason, Stacktrace} \
         triple straight to beamtalk_error:raise/1",
        &code,
        &["call 'beamtalk_error':'raise'(SelfError"],
    );
}

#[test]
fn test_self_call_error_branch_threads_selector_class_breadcrumb() {
    // (follow-up): the caught-exception clause of a
    // self-dispatch error branch must call reraise/4 with a
    // #{selector => ..., class => ...} breadcrumb — mirroring
    // beamtalk_actor:sync_send_remote/3's cross-actor Context construction —
    // so a raw Erlang error escaping a forwarded self-send gets the same
    // `ClassName>>selector: ...` location prefix as the cross-actor case.
    //
    // `class` is now resolved via a runtime `lookup_class/1` call
    // on `self()` — not a compile-time literal atom baked in from
    // `class_name()` — so a self-send inside a method a subclass inherits
    // without overriding still reports the actor's actual runtime class,
    // not the compile-time defining class. Since the fix makes the
    // breadcrumb codegen entirely class-name-agnostic (it never emits a
    // literal atom for 'class' at all, regardless of which class is being
    // compiled), a single compile of one class is sufficient to prove the
    // mechanism.
    //
    // A BUnit e2e test (subclass instance invoking a purely-inherited,
    // non-overridden self-dispatch method that raises) was attempted but is
    // currently blocked by a separate, pre-existing bug: the runtime
    // hierarchy-walk fallback (`generate_hierarchy_walk` in
    // `gen_server/dispatch.rs`) discards the real error returned by
    // `beamtalk_dispatch:super/5` whenever an inherited method raises,
    // fabricating a bogus `does_not_understand` instead — masking this
    // fix's effect for any selector not matched locally.
    let src = concat!(
        "Actor subclass: Srv\n",
        "  state: value = 0\n\n",
        "  setup =>\n",
        "    self.value := 42\n\n",
        "  doWork =>\n",
        "    self setup\n",
        "    self.value\n",
    );
    let code = codegen_source(src);

    // reraise/4 (four args: Type, Reason, Stacktrace, Context) is used, not
    // the context-free reraise/3. The 4th arg is a breadcrumb map whose
    // 'selector' is the atom each send passes to `'$self_send_failed'/2`
    // (BT-7056: one error path per module) and whose 'class'
    // is a variable bound just above from a runtime lookup_class/1 call —
    // the exact fresh-var numbering is an implementation detail. Note the
    // capture group is `\w+` (no quotes) — this would fail to match a
    // literal quoted atom like 'Srv', so a successful match here already
    // proves 'class' is a variable, not a compile-time literal.
    let reraise_with_breadcrumb = regex::Regex::new(
        r"call 'beamtalk_exception_handler':'reraise'\([\w@]+, [\w@]+, [\w@]+, ~\{'selector' => Selector, 'class' => ([\w@]+)\}~\)",
    )
    .unwrap();
    let captures = reraise_with_breadcrumb.captures(&code).unwrap_or_else(|| {
        panic!(
            "Self-dispatch error branch must call reraise/4 with a \
             #{{selector => Selector, class => <runtime-lookup var>}} \
             breadcrumb map. Got:\n{code}"
        )
    });
    let class_term = &captures[1];

    // The 'class' value must come from a runtime lookup, not a literal
    // 'Srv' atom — the actor's actual runtime class is resolved via
    // beamtalk_actor:lookup_class/1, fixing the inheritance mismatch.
    let lookup_binding = regex::Regex::new(&format!(
        r"let {class_term} = call 'beamtalk_actor':'lookup_class'\(call 'erlang':'self'\(\)\) in"
    ))
    .unwrap();
    assert!(
        lookup_binding.is_match(&code),
        "Breadcrumb 'class' variable {class_term} must be bound from a \
         runtime beamtalk_actor:lookup_class(self()) call. Got:\n{code}"
    );
}

/// BT-7056: the error path of a self-send is in the module once, however many
/// sends there are, and not at all in an actor without one.
#[test]
fn self_sends_of_a_module_share_one_error_path() {
    let with_sends = |sends: usize| {
        let body = "    self setup\n".repeat(sends);
        codegen_source(&format!(
            "Actor subclass: Srv\n  state: value = 0\n\n  setup => self.value := 42\n\n  doWork =>\n{body}    1\n"
        ))
    };
    let definition = "'$self_send_failed'/2 = fun (Selector, Answer) ->";
    let one = with_sends(1);
    let nine = with_sends(9);
    assert_eq!(nine.matches(definition).count(), 1, "{nine}");
    assert_eq!(
        nine.matches("apply '$self_send_failed'/2('setup', ")
            .count(),
        9
    );
    for shared in ["'lookup_class'", "'reraise'(", "'build_stacktrace'"] {
        assert_eq!(
            nine.matches(shared).count(),
            one.matches(shared).count(),
            "{shared} must not grow with the sends"
        );
    }
    assert!(!with_sends(0).contains("$self_send_failed"));
}

#[test]
fn test_self_call_error_branch_builds_the_caught_stack_bt_4850() {
    // BT-4850: the caught raw trace is built (`primop 'build_stacktrace'`)
    // before `reraise/4`, which keeps only a list: a raw trace reads as empty and
    // the raise-site frames of a self-send's error were lost. (The line
    // annotations are pinned in `call_site_lines.rs`.)
    let src = concat!(
        "Actor subclass: Srv\n",
        "  state: value = 0\n\n",
        "  setup =>\n",
        "    self.value := 42\n\n",
        "  doWork =>\n",
        "    self setup\n",
        "    self.value\n",
    );
    let code = codegen_source(src);

    let built_then_reraise = regex::Regex::new(
        r"let ([\w@]+) = primop 'build_stacktrace'\([\w@]+\) in let [\w@]+ = call 'beamtalk_actor':'lookup_class'\(call 'erlang':'self'\(\)\) in call 'beamtalk_exception_handler':'reraise'\([\w@]+, [\w@]+, ([\w@]+), ~\{'selector' => Selector",
    )
    .unwrap();
    let captures = built_then_reraise.captures(&code).unwrap_or_else(|| {
        panic!(
            "The self-send error clause must build the caught stacktrace and \
             pass the built one to an annotated reraise/4. Got:\n{code}"
        )
    });
    assert_eq!(
        &captures[1], &captures[2],
        "reraise/4 must receive the built stacktrace. Got:\n{code}"
    );
}

#[test]
fn test_handle_call_error_arm_builds_the_caught_stack_bt_4850() {
    // BT-4850: the actor builds a caught exception's raw trace before replying,
    // so the caller's `ensure_wrapped` keeps the actor's raise-site frames.
    let src = concat!(
        "Actor subclass: Srv\n",
        "  state: value = 0\n\n",
        "  doWork =>\n",
        "    self.value\n",
    );
    let code = codegen_source(src);
    assert!(
        regex::Regex::new(
            r"let BuiltError = case Error of <\{ReplyType, ReplyReason, ReplyRaw\}> when 'true' -> let ReplyBuilt = call 'beamtalk_exception_handler':'capture_stacktrace'\(primop 'build_stacktrace'\(ReplyRaw\)\) in \{ReplyType, ReplyReason, ReplyBuilt\} <ReplyOther> when 'true' -> ReplyOther end in"
        )
        .unwrap()
        .is_match(&code),
        "handle_call's error arm must build a caught triple's stacktrace. Got:\n{code}"
    );
    assert_has(
        "handle_call must reclassify the built error.",
        &code,
        &["'maybe_reclassify_compiled_dispatch_error'(Args, BuiltError)"],
    );
}

#[test]
fn test_self_call_error_branch_sealed_direct_call_breadcrumb() {
    // generate_direct_sealed_call (a sealed class self-sending one
    // of its own sealed methods, in *closed* expression position — e.g. as
    // the receiver of another message) had no breadcrumb coverage at all.
    // A self-send nested inside a binary op forces codegen through the
    // closed generate_self_dispatch -> generate_sealed_self_dispatch ->
    // generate_direct_sealed_call path (the most optimized sealed-method
    // call, bypassing safe_dispatch/dispatch entirely) rather than the
    // top-level-statement `sequenced_self_dispatch` path already covered
    // by test_self_call_error_branch_threads_selector_class_breadcrumb.
    let src = concat!(
        "sealed Actor subclass: Srv\n",
        "  state: value = 0\n\n",
        "  setup => 42\n\n",
        "  doWork =>\n",
        "    self setup + 1\n",
    );
    let code = codegen_source(src);

    // Confirm this actually reached the direct __sealed_setup standalone
    // function call — otherwise the test wouldn't be exercising
    // generate_direct_sealed_call at all.
    assert_has(
        "Test setup must exercise generate_direct_sealed_call (direct \
         __sealed_setup call), not a different self-dispatch path",
        &code,
        &["'__sealed_setup'"],
    );
    assert_has(
        "generate_direct_sealed_call's error branch must resolve the \
         breadcrumb 'class' via a runtime lookup_class(self()) call",
        &code,
        &["call 'beamtalk_actor':'lookup_class'(call 'erlang':'self'())"],
    );
    assert!(
        code.contains("apply '$self_send_failed'/2('setup', "),
        "generate_direct_sealed_call must thread the selector/class \
         breadcrumb into reraise/4. Got:\n{code}"
    );
}

#[test]
fn test_sealed_method_logger_call_tags_own_selector() {
    // PR #3810 review follow-up: generate_sealed_method_functions_doc
    // now enters its prologue via MethodFrame::enter(..., MethodBoundary::Actor),
    // which sets current_method_selector unconditionally. Before that, the
    // hand-rolled prologue for sealed-method functions never set it, so a
    // Logger call inside a sealed method picked up whatever selector (or
    // None) generate_dispatch's per-method cleanup had already reset it to —
    // try_generate_logger_intrinsic falls back to the literal atom 'unknown'
    // when current_method_selector is None (see intrinsics.rs).
    //
    // Pins that a Logger call inside a sealed method's own body is tagged
    // with that method's own selector, not 'unknown'.
    let src = concat!(
        "sealed Actor subclass: Srv\n",
        "  state: value = 0\n\n",
        "  setup =>\n",
        "    Logger info: \"starting\"\n",
    );
    let code = codegen_source(src);

    // Confirm this actually reached the sealed-method-function codegen path
    // (generate_sealed_method_functions_doc), not some other shape.
    assert_has(
        "Test setup must exercise generate_sealed_method_functions_doc \
         (the '__sealed_setup' standalone function)",
        &code,
        &["'__sealed_setup'"],
    );

    assert!(
        code.contains("'beamtalk_selector' => 'setup'"),
        "Logger call inside a sealed method must tag beamtalk_selector with \
         the method's own selector ('setup'), not fall back to 'unknown'. \
         Got:\n{code}"
    );
    assert_lacks(
        "Logger call inside a sealed method must not tag beamtalk_selector \
         as 'unknown' — that was the pre-MethodFrame regression this test \
         pins",
        &code,
        &["'beamtalk_selector' => 'unknown'"],
    );
}

#[test]
fn test_logger_call_site_routes_through_runtime_string_unwrap() {
    // BT-4321: a Beamtalk String is the tagged `{beamtalk_string, Bin}` term,
    // which OTP's `~ts` cannot format. Call-site `Logger` sends must go through
    // `beamtalk_logging_config:log/3` (which unwraps message and metadata), never
    // straight into `logger:log`.
    let src = concat!(
        "Object subclass: Svc\n\n",
        "  run =>\n",
        "    Logger error: \"boom\"\n",
        "    Logger warn: \"retry\" metadata: #{\"attempt\" => 2}\n",
    );
    let code = codegen_source(src);
    assert_lacks(
        "Logger sends must not call logger:log directly (BT-4321).",
        &code,
        &["'logger':'log'"],
    );
    assert_has(
        "Logger error: must lower to beamtalk_logging_config:log/3.",
        &code,
        &["call 'beamtalk_logging_config':'log'('error', "],
    );
    assert_has(
        "Logger warn:metadata: must lower to beamtalk_logging_config:log/3.",
        &code,
        &["call 'beamtalk_logging_config':'log'('warning', "],
    );
    assert_has(
        "Injected metadata must still carry the caller's selector.",
        &code,
        &["'beamtalk_selector' => 'run'"],
    );
}

#[test]
fn test_logger_intrinsic_bodies_route_through_runtime_string_unwrap() {
    // BT-4321: the `@intrinsic logger*` method bodies (reached through
    // `perform:` and other dynamic sends) previously passed the tagged String
    // straight to `logger:log/3` as its message. They share the call-site
    // lowering now.
    let src = std::fs::read_to_string(concat!(
        env!("CARGO_MANIFEST_DIR"),
        "/../../stdlib/src/logger.bt"
    ))
    .expect("stdlib/src/logger.bt should be readable");
    let tokens = beamtalk_core::source_analysis::lex_with_eof(&src);
    let (module, _) = beamtalk_core::source_analysis::parse(tokens);
    let code = crate::core_erlang::generate_module(
        &module,
        crate::core_erlang::CodegenOptions::new("bt@stdlib@logger").with_stdlib_mode(true),
    )
    .expect("logger.bt codegen should succeed");
    assert_lacks(
        "Logger intrinsic bodies must not call logger:log directly (BT-4321).",
        &code,
        &["'logger':'log'"],
    );
    // BT-5090: `warning:` is canonical and `warn:` is its alias, each with a
    // plain and a metadata: form, so `warning` has two bodies per spelling.
    for (level, expected) in [("debug", 2), ("info", 2), ("warning", 4), ("error", 2)] {
        let needle = format!("call 'beamtalk_logging_config':'log'('{level}', ");
        assert_eq!(
            code.matches(&needle).count(),
            expected,
            "expected {expected} `{level}` bodies (plain and metadata: forms, one per \
             spelling) to lower to beamtalk_logging_config:log/3. Got:\n{code}"
        );
    }
}

#[test]
fn test_self_call_error_branch_tier2_self_send_breadcrumb() {
    // A self-send passing a stateful block argument — one that captures
    // and mutates an outer local, e.g. a user-defined HOM invocation like
    // `self eachItem: [:x | count := count + x]` — had no breadcrumb
    // coverage at all. (ADR 0133 rejects this shape; codegen tests skip
    // validation, so it still compiles here, as a plain self-send of a
    // Tier 2 fun.)
    let src = concat!(
        "Actor subclass: Srv\n",
        "  state: value = 0\n\n",
        "  eachItem: aBlock =>\n",
        "    last := nil\n",
        "    #(1, 2, 3) do: [:each | last := aBlock value: each]\n",
        "    last\n\n",
        "  doWork =>\n",
        "    count := 0\n",
        "    self eachItem: [:x | count := count + x]\n",
        "    count\n",
    );
    let code = codegen_source(src);

    assert_has(
        "The self-send's error branch must resolve the \
         breadcrumb 'class' via a runtime lookup_class(self()) call",
        &code,
        &["call 'beamtalk_actor':'lookup_class'(call 'erlang':'self'())"],
    );
    assert!(
        code.contains("apply '$self_send_failed'/2('eachItem:', "),
        "The self-send must thread the selector/class \
         breadcrumb into reraise/4. Got:\n{code}"
    );
}

/// A class literal is the class object itself, `{'$beamtalk_class', Name}`
/// (ADR 0167 §2, BT-6713), for a user class and a stdlib class alike: nothing
/// is looked up, and nothing is raised for a class that is not there.
#[test]
fn test_class_literal_is_the_class_object() {
    for class in ["Point", "String", "ErlangModule", "Object", "Missing"] {
        let mut generator = CoreErlangGenerator::new("bt@my_app@main");
        let output = generator.generate_class_reference(class).to_pretty_string();
        assert_eq!(output, format!("{{'$beamtalk_class', '{class}'}}"));
    }
}

/// `Foo class` is the metaclass object, as constant as the literal, and a
/// package-qualified name gives the same one. A computed receiver still asks
/// the runtime for its class.
#[test]
fn test_class_of_a_class_literal_is_the_metaclass_object() {
    let code =
        codegen_source("Object subclass: Probe\n  meta => Point class\n\n  other: x => x class\n");
    let meta = &code[code.find("'meta'/1 = fun").expect("meta compiled")..];
    let (meta, other) = meta.split_at(meta.find("'other:'/2 = fun").expect("other compiled"));
    assert_has(
        "a literal's class",
        meta,
        &["{'$beamtalk_metaclass', 'Point'}"],
    );
    assert_lacks("a literal's class", meta, &["'class_of_object'"]);
    assert_has(
        "a computed receiver's class",
        other,
        &["'class_of_object'("],
    );
}

/// BT-4411: every fixture row with a `target_module` that names a stdlib
/// class module is one the compiler resolves to that same module, so the
/// bake actually applies to it (a drift in either would silently fall back
/// to the run-time lookup).
#[test]
fn test_every_stdlib_pinned_row_is_its_class_module() {
    let generator = CoreErlangGenerator::new("bt@my_app@main");
    for row in crate::core_erlang::routing::rows() {
        let Some(target) = row.target_module else {
            continue;
        };
        if !target.starts_with("bt@stdlib@") {
            continue;
        }
        assert_eq!(
            generator.compiled_module_name(row.class),
            target,
            "{} pins {target}",
            row.class
        );
    }
}

// --- ADR 0070 Phase 2: Package-qualified class reference codegen tests ---

/// BT-4074: a package-qualified class reference in compiled (non-REPL) code
/// builds the canonical class object — name `'Parser'`, never
/// `'json@Parser'` — so it compares equal to the class object the
/// runtime builds for the same class (`3 class == stdlib@Integer`).
#[test]
fn test_qualified_class_reference_uses_canonical_tag() {
    let mut generator = CoreErlangGenerator::new("bt@my_app@main");
    let expr = Expression::ClassReference {
        name: Identifier::new("Parser", Span::new(5, 11)),
        package: Some(Identifier::new("json", Span::new(0, 4))),
        span: Span::new(0, 11),
    };
    let output = generator
        .generate_expression(&expr)
        .unwrap()
        .to_pretty_string();
    assert!(
        output.ends_with(" {'$beamtalk_class', 'Parser'}"),
        "{output}"
    );
}

/// What `source`, a unit of the package `app` that depends on `json`, compiles
/// to. `Ctr` is `app`'s, `Parser` is `json`'s and the package of `Loose` is
/// unknown.
fn core_with_package_classes(source: &str) -> String {
    use beamtalk_core::semantic_analysis::class_hierarchy::ClassInfo;
    let class = |name: &str, package: Option<&str>| ClassInfo {
        package: package.map(Into::into),
        ..ClassInfo::test(name, Some("Object"))
    };
    let (module, _) =
        beamtalk_core::source_analysis::parse(beamtalk_core::source_analysis::lex_with_eof(source));
    let options = CodegenOptions::new("bt@app@use").with_class_hierarchy(vec![
        class("Ctr", Some("app")),
        class("Parser", Some("json")),
        class("Loose", None),
    ]);
    generate_module(&module, options).expect("codegen")
}

/// BT-7121: a class name with a package is checked at run time in every place
/// it can stand, unless the compiler knows the class to be the package's.
#[test]
fn test_qualified_class_name_is_checked_unless_known() {
    for (body, selector) in [
        ("json@Loose k", "k"),
        ("json@Loose", "undefined"),
        ("json@Loose new", "new"),
        ("json@Loose spawn", "spawn"),
        ("json@Loose class", "class"),
        ("json@Loose >> #k", ">>"),
        ("3 isKindOf: json@Loose", "undefined"),
        ("[1] on: json@Loose do: [:e | e]", "undefined"),
        ("json@Loose k; j", "undefined"),
    ] {
        let code = core_with_package_classes(&format!("Object subclass: Use\n  run => {body}\n"));
        assert_has(body, &code, &["'require_class_of_package'("]);
        assert_has(body, &code, &[&format!(", 'Loose', '{selector}')")]);
    }
    for body in [
        "json@Parser k",
        "json@Parser",
        "stdlib@Integer",
        "Loose k",
        "Ctr k",
    ] {
        let code = core_with_package_classes(&format!("Object subclass: Use\n  run => {body}\n"));
        assert_lacks(body, &code, &["require_class_of_package"]);
    }
}

/// BT-7134: a superclass with a package is checked when the class is registered,
/// unless the compiler knows whose class it is.
#[test]
fn test_qualified_superclass_is_checked_unless_known() {
    for superclass in ["json@Loose", "json@Unheard"] {
        for native in ["", " native: my_backing"] {
            let class = format!("{superclass} subclass: Use{native}\n  k => 1\n");
            let code = core_with_package_classes(&class);
            assert_has(&class, &code, &["'superclassPackage' => "]);
        }
    }
    for superclass in ["json@Parser", "Loose", "Object"] {
        let code = core_with_package_classes(&format!("{superclass} subclass: Use\n  k => 1\n"));
        assert_lacks(superclass, &code, &["superclassPackage"]);
    }
}

/// BT-7121: another package's class is not taken for the stdlib's `Logger`,
/// whose sends compile to a log call.
#[test]
fn test_qualified_logger_is_checked() {
    let code =
        core_with_package_classes("Object subclass: Use\n  run => json@Logger info: \"x\"\n");
    assert_has("json@Logger", &code, &[", 'Logger', 'info:')"]);
}

/// BT-4074: an `on: json@ParseError do:` filter takes the name-only fast
/// path (BT-4295) like an unqualified literal — the bare name, never a
/// qualified atom.
#[test]
fn test_qualified_class_name_only_reference_uses_bare_name() {
    let mut generator = CoreErlangGenerator::new("bt@my_app@main");
    let expr = Expression::ClassReference {
        name: Identifier::new("ParseError", Span::new(5, 15)),
        package: Some(Identifier::new("json", Span::new(0, 4))),
        span: Span::new(0, 15),
    };
    let output = generator
        .class_name_only_reference(&expr)
        .expect("a compiled-context qualified literal takes the name-only path")
        .to_pretty_string();
    assert_has(
        "qualified filter must resolve to the bare class name",
        &output,
        &["'class_exists'('ParseError')", "-> 'ParseError'"],
    );
    assert_lacks(
        "no package-qualified atom may be emitted.",
        &output,
        &["json@"],
    );
}

/// BT-4679: the former `test_qualified_class_method_call`, `test_qualified_actor_spawn`,
/// `test_qualified_actor_spawn_with_args` and `test_qualified_class_reference_multi_word`
/// tests (ADR 0070 Phase 2): a package-qualified class receiver (`pkg@Class`) sent a
/// message from `bt@my_app@main`. The other `test_qualified_*` tests use different
/// codegen entry points (`generate_expression`, `class_name_only_reference`) and stay
/// separate.
#[test]
fn test_qualified_receiver_message_send_table() {
    // (label, package, class, selector, arguments, expected substring)
    #[allow(clippy::type_complexity)]
    let cases: Vec<(&str, &str, &str, MessageSelector, Vec<Expression>, &str)> = vec![
        (
            // Should name the class by its short name...
            "class method call names the class by its short name",
            "json",
            "Parser",
            MessageSelector::Keyword(vec![KeywordPart::new("parse:", Span::new(12, 18))]),
            vec![Expression::Identifier(Identifier::new(
                "input",
                Span::new(19, 24),
            ))],
            "'class_send'('Parser', 'parse:', [",
        ),
        (
            // ...and dispatch via class_send.
            "class method call dispatches via class_send",
            "json",
            "Parser",
            MessageSelector::Keyword(vec![KeywordPart::new("parse:", Span::new(12, 18))]),
            vec![Expression::Identifier(Identifier::new(
                "input",
                Span::new(19, 24),
            ))],
            "'beamtalk_object_class':'class_send'",
        ),
        (
            "spawn uses the fully-qualified BEAM module name",
            "json",
            "Worker",
            MessageSelector::Unary("spawn".into()),
            vec![],
            "<'bt@json@worker'> when 'true' -> 'bt@json@worker' <_>",
        ),
        (
            "spawnWith: uses the fully-qualified BEAM module name",
            "json",
            "Worker",
            MessageSelector::Keyword(vec![KeywordPart::new("spawnWith:", Span::new(12, 22))]),
            vec![Expression::Literal(Literal::Integer(42), Span::new(23, 25))],
            ":'spawn'(42)",
        ),
        (
            "multi-word class name uses snake_case in the module name",
            "utils",
            "MyClass",
            MessageSelector::Unary("spawn".into()),
            vec![],
            "<'bt@utils@my_class'> when 'true' -> 'bt@utils@my_class' <_>",
        ),
    ];
    for (label, package, class, selector, arguments, expected) in &cases {
        let mut generator = CoreErlangGenerator::new("bt@my_app@main");
        let receiver = Expression::ClassReference {
            name: Identifier::new(*class, Span::new(5, 11)),
            package: Some(Identifier::new(*package, Span::new(0, 4))),
            span: Span::new(0, 11),
        };
        let output = generator
            .generate_message_send(&receiver, selector, arguments)
            .unwrap()
            .to_pretty_string();
        assert_has(label, &output, &[expected]);
    }
}

#[test]
fn test_unqualified_class_reference_unchanged() {
    // ADR 0070 Phase 2: Unqualified class references should continue to
    // work exactly as before — no regressions.
    let mut generator = CoreErlangGenerator::new("bt@my_app@main");

    let receiver = Expression::ClassReference {
        name: Identifier::new("Counter", Span::new(0, 7)),
        package: None,
        span: Span::new(0, 7),
    };
    let selector = MessageSelector::Unary("spawn".into());

    let doc = generator
        .generate_message_send(&receiver, &selector, &[])
        .unwrap();
    let output = doc.to_pretty_string();

    // Unqualified spawn should use the existing heuristic module name
    assert_has(
        "Unqualified spawn should use package heuristic.",
        &output,
        &[&module_read("Counter", "bt@my_app@counter"), ":'spawn'()"],
    );
}

// ---------------------------------------------------------------------------
// classMethods: block arity validation (compile-time).
// A `classMethods:` block whose parameter count does not match the selector
// (`self` plus one per selector slot) must be rejected with a clear
// BlockArityError naming the selector, not silently lowered to a wrong-arity
// fun that crashes with an opaque `error:undef` only when first called.
// ---------------------------------------------------------------------------

/// Parse `src` as a single top-level cascade expression and run it through
/// `expression_doc` (the path the REPL / workspace evaluator takes for a bare
/// `Object classBuilder …; register` cascade). Returns the codegen Result so
/// failures can be asserted.
fn try_codegen(src: &str) -> std::result::Result<String, CodeGenError> {
    let tokens = beamtalk_core::source_analysis::lex_with_eof(src);
    let (module, _diags) = beamtalk_core::source_analysis::parse(tokens);
    let expr = module
        .expressions
        .into_iter()
        .next()
        .expect("expected one top-level expression")
        .expression;
    let mut generator = CoreErlangGenerator::new("test");
    generator
        .expression_doc(&expr)
        .map(|doc| doc.to_pretty_string())
}

/// BT-4806: the former `test_bt2276_class_methods_{zero_arg,keyword_wrong_arity}_block_rejected` pair.
/// A literal `classMethods:` block whose parameter count does not match the selector's
/// (`self` plus one per keyword) is a compile-time `BlockArityError` naming the selector.
#[test]
#[allow(clippy::type_complexity)] // a data table: one entry per former test
fn test_bt2276_class_methods_wrong_arity_block_rejected_table() {
    // (label, source, selector needle, expected arity, declared params, hint needle)
    let cases: [(&str, &str, &str, &str, usize, Option<&str>); 2] = [
        (
            // `#greet => [42]` forgot the leading `:self`: a unary class-method block
            // needs exactly one parameter (`self`).
            "unary, zero params",
            "Object classBuilder name: #BT2276Z; superclass: Object; \
             classMethods: #{ #greet => [42] }; register",
            "greet",
            "1",
            0,
            None,
        ),
        (
            // Keyword selector `scale:` needs `self` + one arg = 2 params; the block
            // declares only `self`.
            "keyword, one param",
            "Object classBuilder name: #BT2276K; superclass: Object; \
             classMethods: #{ #scale: => [:self | 1] }; register",
            "scale:",
            "2",
            1,
            Some("classMethods:"),
        ),
    ];
    for (label, src, selector_needle, want_expected, want_actual, hint_needle) in cases {
        match try_codegen(src) {
            Err(CodeGenError::BlockArityError {
                selector,
                expected,
                actual,
                hint,
            }) => {
                assert_has(
                    &format!("[{label}] error should name the selector"),
                    &selector,
                    &[selector_needle],
                );
                assert_eq!(expected, want_expected, "[{label}] expected arity");
                assert_eq!(actual, want_actual, "[{label}] declared parameter count");
                if let Some(needle) = hint_needle {
                    assert_has(
                        &format!("[{label}] hint should mention {needle}"),
                        &hint,
                        &[needle],
                    );
                }
            }
            other => panic!("[{label}] expected BlockArityError, got: {other:?}"),
        }
    }
}

/// BT-4806: the former `test_bt2276_class_methods_{computed_fun_passes_compile,correct_block_unaffected}` pair.
/// A well-formed `classMethods:` value compiles. A computed (non-block) value cannot have
/// its arity checked at compile time, so it must NOT be rejected — its arity is validated at
/// registration time (`beamtalk_class_builder`). A correct literal block lowers to a
/// class-method fun that takes no `ClassVars` parameter (a class has no state
/// of its own, ADR 0153).
#[test]
fn test_bt2276_class_methods_accepted_values_compile_table() {
    // (label, source, must contain, must not contain)
    let cases: [(&str, &str, &[&str], &[&str]); 2] = [
        (
            "computed fun",
            "Object classBuilder name: #BT2276C; superclass: Object; \
             classMethods: #{ #greet => someFun }; register",
            &[],
            &[],
        ),
        (
            "correct literal blocks",
            "Object classBuilder name: #BT2276OK; superclass: Object; \
             classMethods: #{ #answer => [:self | 42], #scale: => [:self :n | n * 3] }; register",
            &["fun (ClassSelf) ->", "fun (ClassSelf, "],
            &["ClassVars"],
        ),
    ];
    for (label, src, has, lacks) in cases {
        let code = try_codegen(src)
            .unwrap_or_else(|e| panic!("[{label}] classMethods value must compile: {e:?}"));
        assert_has(label, &code, has);
        assert_lacks(label, &code, lacks);
    }
}

/// BT-4806: the former `test_class_method_self_send_{in_sealed_class_is_guarded,in_open_class_passes_and_rebinds_nothing,in_open_class_with_fields_has_no_unwrap}`
/// trio (ADR 0130 §3 / BT-4301). A class-side self-send is a guarded direct call plus a
/// runtime walk, and passes nothing and rebinds nothing: no extra argument and no result unwrap.
#[test]
#[allow(clippy::type_complexity)] // a data table: one entry per former test
fn test_class_method_self_send_shape_table() {
    // (label, source, function whose body is inspected (whole module when None),
    //  must contain, must not contain)
    let cases: [(&str, &str, Option<&str>, &[&str], &[&str]); 2] = [
        (
            // A sealed class's self-send passes its own `ClassSelf` to the guarded direct
            // call and to the walk alike.
            "sealed class is guarded",
            "sealed Object subclass: SealedCls\n  class foo => 1\n\n  class bar => self foo\n",
            None,
            &[
                "call 'test':'class_foo'(ClassSelf",
                "call 'beamtalk_class_dispatch':'class_self_send'(ClassSelf, 'foo', [])",
            ],
            &[],
        ),
        (
            // Both branches of the guarded fast path are one plain reply.
            "open class passes and rebinds nothing",
            "Object subclass: OpenCls\n  class foo => 1\n\n  class bar => self foo\n",
            Some("'class_bar'/1 = fun"),
            &[
                "class_self_direct_ok",
                "call 'test':'class_foo'(ClassSelf)",
                "'class_self_send'(",
                "'foo', [])",
            ],
            &["ClassVars"],
        ),
    ];
    for (label, src, function, has, lacks) in cases {
        let code = codegen_source(src);
        let inspected = match function {
            Some(header) => {
                let start = code
                    .find(header)
                    .unwrap_or_else(|| panic!("[{label}] {header} present"));
                let rest = &code[start..];
                let end = rest[1..].find("\n'").map_or(rest.len(), |e| e + 1);
                &rest[..end]
            }
            None => code.as_str(),
        };
        assert_has(label, inspected, has);
        assert_lacks(label, inspected, lacks);
    }
}

#[test]
fn test_class_method_self_send_long_selector_uses_hashed_atom() {
    // Inside a class-side method, a self-send whose
    // selector would form a 'class_<selector>' atom exceeding Erlang's 255-byte
    // hard limit must hash via safe_class_method_fn_name, not emit the raw
    // overlong atom that erlc's core_scan rejects at BEAM-compile time.
    // The `class` keyword declares a class-side method; `self <sel>` inside it
    // triggers generate_class_method_self_send → line 1267 → the fixed path.
    // "class_" (6 bytes) + 250 'a's = 256 bytes — one over the limit.
    let long_sel = "a".repeat(250);
    // `sealed`: BT-3666 routes an open class's class-side self-send through the
    // runtime hierarchy walk (a subclass may override); only a sealed class
    // keeps the static `class_<sel>` call this test is about.
    let src = format!(
        "sealed Actor subclass: LongSel\n  state: x = 0\n\n  class {long_sel} => 42\n\n  class go => self {long_sel}\n"
    );
    let code = codegen_source(&src);

    // The raw 'class_<selector>' atom (256 bytes) must NOT appear anywhere —
    // erlc's atom scanner rejects atoms > 255 bytes at BEAM-compile time.
    let raw_class_atom = format!("class_{long_sel}");
    assert_lacks(
        "oversized 'class_<selector>' atom must not appear in generated code",
        &code,
        &[raw_class_atom.as_str()],
    );
    // The self-send call in `go` must use the hashed 'class_kw_<hex>' form,
    // not the raw oversized atom. codegen_source uses module name "test".
    assert_has(
        "class method self-send must use hashed call target 'class_kw_<hex>'.",
        &code,
        &["call 'test':'class_kw_"],
    );
}

#[test]
fn test_value_type_long_class_method_selector_exports_hashed_atom() {
    // BT-3894: a Value-type module must export the same hashed `class_kw_<hex>`
    // name it defines for an over-long class-method selector, not the raw atom.
    let long_sel = "a".repeat(250);
    let src = format!("Value subclass: LongVal\n  class {long_sel} => 42\n");
    let code = codegen_source(&src);
    assert_lacks(
        "oversized 'class_<selector>' atom must not appear",
        &code,
        &[format!("class_{long_sel}").as_str()],
    );
    assert_has("hashed export missing.", &code, &["'class_kw_"]);
    super::assert_compiles_through_erlc("test", &code);
}

/// BT-3666: in an open class a class-side self-send to a selector the class
/// itself defines is a guarded direct call: the fast branch is only taken when
/// the receiver is this very class and nothing shadows the compiled method;
/// every other receiver (a subclass running an inherited method) falls through
/// to the runtime hierarchy walk so a subclass override is reached.
#[test]
fn test_class_method_self_send_in_open_class_is_guarded_direct_call() {
    let src = "Object subclass: OpenCls\n  class foo => 1\n\n  class bar => self foo\n";
    let code = codegen_source(src);
    let guard = "call 'beamtalk_class_dispatch':'class_self_direct_ok'(call 'erlang':'element'(2, ClassSelf), 'OpenCls class', 'OpenCls', 'foo')";
    let start = code
        .find("'class_bar'/1 = fun")
        .expect("class_bar function present");
    let bar = &code[start..];
    let guard_at = bar
        .find(guard)
        .unwrap_or_else(|| panic!("guard call missing. Got:\n{bar}"));
    let direct_at = bar[guard_at..]
        .find("<'true'> when 'true' -> call 'test':'class_foo'(ClassSelf")
        .unwrap_or_else(|| panic!("direct branch must follow the true clause. Got:\n{bar}"));
    let walk_at = bar[guard_at..]
        .find("<_> when 'true' -> call 'beamtalk_class_dispatch':'class_self_send'(")
        .unwrap_or_else(|| panic!("walk branch must be the catch-all clause. Got:\n{bar}"));
    assert!(
        direct_at < walk_at,
        "direct branch precedes the walk fallback. Got:\n{bar}"
    );
}

/// BT-3666: arguments are bound once before the guarded `case`, so a nested
/// block argument's body is emitted exactly once (not once per branch, which
/// would grow as 2^depth for nested DSL-style sends).
#[test]
fn test_class_method_self_send_fast_path_does_not_duplicate_block_args() {
    let src = "Object subclass: OpenCls\n  class foo => 1\n\n  class section: aBlock => aBlock value\n\n  class go => self section: [self section: [self section: [self foo]]]\n";
    let code = codegen_source(src);
    let start = code
        .find("'class_go'/1 = fun")
        .expect("class_go function present");
    let go = &code[start..];
    let end = go[1..].find("\n'").map_or(go.len(), |e| e + 1);
    let go = &go[..end];
    assert_eq!(
        go.matches("'foo')").count(),
        1,
        "innermost block body must appear once. Got:\n{go}"
    );
    assert_eq!(
        go.matches("class_self_direct_ok").count(),
        4,
        "one guard per send (3 section: + foo), no duplication. Got:\n{go}"
    );
}

/// BT-4301 (ADR 0142 §2): no class-side direct call is unguarded. A sealed
/// class's self-send, a `class sealed` selector's and an explicit own-class
/// reference all carry the `class_self_direct_ok/4` guard, so a class-side
/// extension or runtime fun shadowing the method is honoured (BT-4133).
#[test]
fn test_every_class_side_self_send_carries_the_guard() {
    for src in [
        "Object subclass: OpenCls\n  class foo => 1\n\n  class bar => OpenCls foo\n",
        "Object subclass: OpenCls\n  class sealed foo => 1\n\n  class bar => self foo\n",
        "sealed Object subclass: OpenCls\n  class foo => 1\n\n  class bar => self foo\n",
    ] {
        let code = codegen_source(src);
        assert_has(
            "a class-side direct call must carry the guard.",
            &code,
            &["'class_self_direct_ok'"],
        );
        assert!(
            code.contains("'class_self_send'(") || code.contains("'class_self_dispatch_local'("),
            "the guard's fallback is a runtime lookup. Got:\n{code}"
        );
    }
}

/// BT-4301: an explicit own-class reference (`OpenCls foo`) binds the method
/// to the named class, never late-bound on the receiver. In the receiver-is-
/// `OpenCls` arm (BT-4317) the guard checks only shadows on the named class,
/// and its fallback resolves `foo` from the named class.
#[test]
fn test_class_method_explicit_class_reference_binds_the_named_class() {
    let src = "Object subclass: OpenCls\n  class foo => 1\n\n  class bar => OpenCls foo\n";
    let code = codegen_source(src);
    assert_has(
        "the guard does not depend on the receiver.",
        &code,
        &["'class_self_direct_ok'('OpenCls', 'OpenCls class', 'OpenCls', 'foo')"],
    );
    assert_has(
        "the guarded arm passes the receiver, which is OpenCls in this arm.",
        &code,
        &["call 'test':'class_foo'(ClassSelf)"],
    );
    assert_has(
        "the fallback resolves from the named class",
        &code,
        &[
            "call 'beamtalk_class_dispatch':'class_self_dispatch_local'('OpenCls', 'foo', [], ClassSelf)",
        ],
    );
}

/// BT-4317: a class literal always denotes that class. `Base who` inside a
/// class method of `Base` cases on the running receiver's tag: the own-class
/// direct path when it is `Base` (no class send), the ordinary literal class send to `Base` otherwise (an
/// inherited method running for a subclass), so `who` runs with
/// `self == Base` either way. The argument is bound once ahead of the `case`
/// and both arms read the same variable.
#[test]
fn test_explicit_own_class_send_cases_on_the_receiver_tag() {
    let src = "Object subclass: Base\n  class who: x => x\n\n  class run => Base who: 1 + 2\n";
    let code = codegen_source(src);
    let start = code
        .find("'class_run'/1 = fun")
        .expect("class_run function present");
    let run = &code[start..];
    let end = run[1..].find("\n'").map_or(run.len(), |e| e + 1);
    let run = &run[..end];
    let tag_case = run
        .find("case call 'erlang':'element'(2, ClassSelf) of <'Base'> when 'true' ->")
        .unwrap_or_else(|| panic!("the send cases on the receiver tag. Got:\n{run}"));
    let literal_arm = tag_case
        + run[tag_case..]
            .find("<_> when 'true' -> let _StaticSelf")
            .unwrap_or_else(|| panic!("the other arm is the literal class send. Got:\n{run}"));
    let own_arm = &run[tag_case..literal_arm];
    assert_has(
        "the Base arm is the own-class direct path",
        own_arm,
        &[
            "call 'test':'class_who:'(ClassSelf, ",
            "'class_self_dispatch_local'('Base', 'who:', [",
        ],
    );
    assert_lacks(
        "the Base arm never makes a class send.",
        own_arm,
        &["'class_send'"],
    );
    let literal = &run[literal_arm..];
    assert_has(
        "the literal arm is the guarded direct call with Base's own reference",
        literal,
        &[
            "'class_who:', 'Base class'} := ",
            "'static_call_target'(",
            ":'class_who:'(_StaticSelf",
            "'class_send'('Base', 'who:', [",
        ],
    );
    assert_eq!(
        run.matches("call 'erlang':'+'(").count(),
        1,
        "the argument is compiled once, before the case. Got:\n{run}"
    );
    assert!(
        run.find("call 'erlang':'+'(").unwrap() < tag_case,
        "the argument is bound ahead of the case. Got:\n{run}"
    );
}

/// BT-4317: own-class sends nested in block arguments grow linearly. Each
/// send's arguments (here a block holding the next send) are compiled once,
/// ahead of its receiver-tag `case`, so the innermost body appears once and
/// each send emits one own-class guard and one literal-send guard.
#[test]
fn test_nested_own_class_sends_in_block_args_compile_once() {
    let src = "Object subclass: Base\n  class foo => 1\n\n  class at: k section: aBlock => aBlock value\n\n  class go => Base at: 1 section: [Base at: 2 section: [Base at: 3 section: [Base foo]]]\n";
    let code = codegen_source(src);
    let start = code
        .find("'class_go'/1 = fun")
        .expect("class_go function present");
    let go = &code[start..];
    let end = go[1..].find("\n'").map_or(go.len(), |e| e + 1);
    let go = &go[..end];
    assert_eq!(
        go.matches("'class_self_direct_ok'").count(),
        4,
        "one own-class guard per send. Got:\n{go}"
    );
    assert_eq!(
        go.matches("'beamtalk_class_shadow_flags':'static_call_target'(")
            .count(),
        4,
        "one literal-send guard per send. Got:\n{go}"
    );
    assert_eq!(
        go.matches("<'Base'> when 'true'").count(),
        4,
        "one receiver-tag case per send. Got:\n{go}"
    );
}

/// BT-4317: `self foo` still late-binds to the receiver: it is not an own-class
/// literal send, so it has no literal-class arm (no static call target) and any
/// other receiver walks from the receiver. (ADR 0166 Decision 4 gives it an
/// inline name match in front of the key read; the match is the guard's own.)
#[test]
fn test_self_send_in_class_method_has_no_receiver_tag_case() {
    let src = "Object subclass: Base\n  class who => 1\n\n  class run => self who\n";
    let code = codegen_source(src);
    assert_lacks(
        "self sends are not own-class literal sends.",
        &code,
        &["'static_call_target'("],
    );
    assert_has(
        "self who walks from the receiver.",
        &code,
        &["'class_self_send'(ClassSelf, 'who', [])"],
    );
}

/// ADR 0166 Decision 4: a class-side self-send reads the derived key inline
/// behind an exact-class name match, and on a miss takes today's
/// `class_self_direct_ok/4` guard unchanged.
#[test]
fn test_class_method_self_send_reads_the_derived_key_inline() {
    let src = "Object subclass: OpenCls\n  class foo => 1\n\n  class bar => self foo\n";
    let code = codegen_source(src);
    let start = code
        .find("'class_bar'/1 = fun")
        .expect("class_bar function present");
    let bar = &code[start..];
    let end = bar[1..].find("\n'").map_or(bar.len(), |e| e + 1);
    let bar = &bar[..end];
    let expected = [
        "case call 'erlang':'element'(2, ClassSelf) of <'OpenCls'> when 'true' -> ",
        "case call 'persistent_term':'get'('OpenCls class', 'false') of ",
        "<'true'> when 'true' -> call 'test':'class_foo'(ClassSelf) ",
        "<_> when 'true' -> case call 'beamtalk_class_dispatch':'class_self_direct_ok'(call 'erlang':'element'(2, ClassSelf), 'OpenCls class', 'OpenCls', 'foo') of ",
    ];
    let mut at = 0;
    for piece in expected {
        let found = bar[at..]
            .find(piece)
            .unwrap_or_else(|| panic!("missing, in order: {piece}\nGot:\n{bar}"));
        at += found + piece.len();
    }
    // The name-miss arm is the runtime walk, reached with no read at all.
    assert_eq!(
        bar.matches("'persistent_term':'get'").count(),
        1,
        "one inline read per send. Got:\n{bar}"
    );
    assert_eq!(
        bar.matches("'class_self_send'(ClassSelf, 'foo', [])")
            .count(),
        2,
        "the walk is the name-miss arm and the guard's miss arm. Got:\n{bar}"
    );
}

/// ADR 0166 Decision 4: an own-class literal send (`OpenCls foo` in `OpenCls`)
/// reads the key with no name match (the tag is the class's own) and keeps
/// `class_self_dispatch_local/4` as the miss arm's fallback.
#[test]
fn test_own_class_literal_send_reads_the_derived_key_without_a_name_match() {
    let src = "Object subclass: OpenCls\n  class foo => 1\n\n  class bar => OpenCls foo\n";
    let code = codegen_source(src);
    let start = code
        .find("'class_bar'/1 = fun")
        .expect("class_bar function present");
    let bar = &code[start..];
    let end = bar[1..].find("\n'").map_or(bar.len(), |e| e + 1);
    let bar = &bar[..end];
    let read = bar
        .find("case call 'persistent_term':'get'('OpenCls class', 'false') of ")
        .unwrap_or_else(|| panic!("inline read missing. Got:\n{bar}"));
    let guard = bar
        .find("'class_self_direct_ok'('OpenCls', 'OpenCls class', 'OpenCls', 'foo')")
        .unwrap_or_else(|| panic!("guard missing. Got:\n{bar}"));
    assert!(read < guard, "the read precedes the guard. Got:\n{bar}");
    // The only receiver-tag case is the literal-send one (BT-4317), and it
    // sits outside the read.
    assert!(
        bar.find("of <'OpenCls'> when 'true' ->").unwrap() < read,
        "the BT-4317 receiver-tag case wraps the own-class arm. Got:\n{bar}"
    );
    assert_eq!(
        bar.matches("of <'OpenCls'> when 'true'").count(),
        1,
        "no extra name match for the read. Got:\n{bar}"
    );
    assert_has(
        "the miss arm's fallback is still the local dispatch.",
        bar,
        &[
            "call 'beamtalk_class_dispatch':'class_self_dispatch_local'('OpenCls', 'foo', [], ClassSelf)",
        ],
    );
}

/// ADR 0166 Decision 4: `TestCase` keeps today's call. Its test-execution
/// selector check stays in Erlang, so no key is read for it.
#[test]
fn test_testcase_class_self_send_keeps_the_guard_call() {
    let src = "Object subclass: TestCase\n  class foo => 1\n\n  class bar => self foo\n";
    let code = codegen_source(src);
    assert_has(
        "TestCase keeps the guard call.",
        &code,
        &[
            "'class_self_direct_ok'(call 'erlang':'element'(2, ClassSelf), 'TestCase class', 'TestCase', 'foo')",
        ],
    );
    assert_lacks(
        "TestCase never reads the derived key inline.",
        &code,
        &["'persistent_term':'get'"],
    );
}

/// ADR 0166 Decision 4 (conformance): the key the compiled read spells is the
/// one `beamtalk_class_shadow_flags:derived_key/1` answers. The Erlang side
/// asserts the same fixture in
/// `beamtalk_class_direct_call_ok_tests` (`derived_key/1` equals the fixture's
/// `tag`).
#[test]
fn class_self_send_read_key_matches_derived_key_fixture() {
    let path = crate::core_erlang::tests::repo_root()
        .join("runtime/apps/beamtalk_runtime/test/fixtures/class_object_conformance.json");
    let raw = std::fs::read_to_string(&path)
        .unwrap_or_else(|e| panic!("read fixture {}: {e}", path.display()));
    let cases: Vec<serde_json::Value> =
        serde_json::from_str(&raw).expect("fixture is a JSON array");
    let mut checked = 0;
    for case in &cases {
        let class = case["class"].as_str().expect("case.class");
        // A plain identifier only: the source has to parse as a class name.
        if !class.chars().all(|c| c.is_ascii_alphanumeric()) {
            continue;
        }
        let src =
            format!("Object subclass: {class}\n  class foo => 1\n\n  class bar => self foo\n");
        let code = codegen_source(&src);
        let tag = case["tag"].as_str().expect("case.tag");
        let read = format!("call 'persistent_term':'get'('{tag}', 'false')");
        assert!(
            code.contains(&read),
            "the inline read must spell the runtime's derived key {tag}. Got:\n{code}"
        );
        checked += 1;
    }
    assert!(checked > 0, "fixture must have a plain class name");
}

/// BT-3666: a sealed Actor cannot be subclassed, so its self-sends stay
/// statically bound (direct `dispatch/4`, no `'__class_mod__'` lookup).
#[test]
fn test_actor_self_send_in_sealed_class_stays_static() {
    let src = "sealed Actor subclass: SealedActor\n  foo => 1\n\n  bar => self foo\n";
    let code = codegen_source(src);
    assert_lacks(
        "sealed actor self-send must not look up the instance class module.",
        &code,
        &["call 'maps':'get'('__class_mod__', "],
    );
}

// ─── gen_server/spawn.rs coverage ────────────────────────────────────────────

#[test]
fn test_abstract_actor_spawn_raises_instantiation_error() {
    // Abstract Actor subclasses must emit spawn/0 and spawn/1 as
    // instantiation_error stubs — not real safe_spawn calls.
    let code = codegen_named(
        "abstract Actor subclass: AbstractQueue\n",
        "bt@abstract_queue",
    );

    assert_has(
        "Abstract actor spawn/0 must have arity-0 fun signature.",
        &code,
        &["'spawn'/0 = fun () ->"],
    );
    assert_lacks(
        "Abstract actor spawn must NOT call safe_spawn.",
        &code,
        &["'beamtalk_actor':'safe_spawn'"],
    );
    assert_has(
        "Abstract actor spawn must raise instantiation_error for the class.",
        &code,
        &["call 'beamtalk_error':'new'('instantiation_error', 'AbstractQueue')"],
    );
    assert_has(
        "spawn/0 error stub must name selector 'spawn'.",
        &code,
        &["call 'beamtalk_error':'with_selector'(Error0, 'spawn')"],
    );
    assert_has(
        "Abstract actor spawn/1 must discard InitArgs (_InitArgs).",
        &code,
        &["'spawn'/1 = fun (_InitArgs) ->"],
    );
    assert_has(
        "spawn/1 error stub must name selector 'spawnWith:'.",
        &code,
        &["call 'beamtalk_error':'with_selector'(Error0, 'spawnWith:')"],
    );
    let abstract_hint = beamtalk_cerl_doc::binary::binary_string_literal(
        "Abstract classes cannot be instantiated. Subclass it first.",
    );
    assert_eq!(
        code.matches(abstract_hint.as_str()).count(),
        6,
        "spawn, spawn_monitored and spawn_monitored_async /0,1 stubs must all include the abstract-class hint. Got:\n{code}"
    );
    // BT-4477: spawn_monitored_async/0,1 are abstract stubs too.
    assert_has(
        "Abstract actor must emit spawn_monitored_async/0,1 stubs",
        &code,
        &[
            "'spawn_monitored_async'/0 = fun () ->",
            "'spawn_monitored_async'/1 = fun (_InitArgs) ->",
        ],
    );
    // BT-4104: spawn_monitored/0,1 are abstract stubs too, naming their own selectors.
    assert_has(
        "Abstract actor must emit spawn_monitored/0,1 stubs",
        &code,
        &[
            "'spawn_monitored'/0 = fun () ->",
            "'spawn_monitored'/1 = fun (_InitArgs) ->",
        ],
    );
    assert_has(
        "spawn_monitored stubs must name the monitored selectors.",
        &code,
        &[
            "call 'beamtalk_error':'with_selector'(Error0, 'spawnMonitored')",
            "call 'beamtalk_error':'with_selector'(Error0, 'spawnMonitoredWith:')",
        ],
    );
    assert_lacks(
        "Abstract actor must NOT call safe_spawn_monitored.",
        &code,
        &["'beamtalk_actor':'safe_spawn_monitored'"],
    );
    // Abstract stubs must never emit an instance-registration call.
    assert_lacks(
        "Abstract actor spawn stubs must not register instances.",
        &code,
        &["'beamtalk_object_instances':'register'"],
    );
}

#[test]
fn test_actor_spawn_does_not_register_instance() {
    // ADR 0150 (BT-4951): no generated `spawn*` function touches the
    // instance registry. The actor's own `init/1` writes the
    // `'$beamtalk_actor'` marker; readers scan for it.
    let code = codegen_named("Actor subclass: Counter\n", "counter");

    for needle in ["'spawn'/0 = fun () ->", "'spawn'/1 = fun (InitArgs) ->"] {
        assert!(code.contains(needle), "{needle} must be generated");
    }
    assert_lacks(
        "no spawn variant may register the instance (ADR 0150).",
        &code,
        &[
            "beamtalk_object_instances",
            "beamtalk_instance_registry",
            "beamtalk_instance_class",
            "_InstReg",
            "_RegOk",
        ],
    );
}

#[test]
fn test_native_facade_spawn_does_not_register_instance() {
    // ADR 0150 (BT-4951): a `native:` facade's `spawn/0,1` starts the backing
    // module and answers the object; it no longer registers the pid. Readers
    // find a native actor through its `'$initial_call'`.
    let code = codegen_named(
        "Actor subclass: Wrapper native: my_mod\n  doIt => self delegate\n",
        "wrapper",
    );
    assert_has(
        "native facade must start the backing module",
        &code,
        &["'beamtalk_actor':'safe_spawn'('wrapper', Config)"],
    );
    assert_lacks(
        "native facade spawn must not register the instance (ADR 0150).",
        &code,
        &["beamtalk_object_instances", "_InstReg", "_RegOk"],
    );
}

#[test]
fn test_spawn_with_args_validates_map_argument() {
    // spawn/1 must guard InitArgs with erlang:is_map before calling
    // safe_spawn. A non-map raises type_error with the 'spawnWith:' selector
    // and a descriptive hint.
    let code = codegen_named("Actor subclass: Counter\n", "counter");

    assert_has(
        "spawn/1 must guard InitArgs with erlang:is_map.",
        &code,
        &["case call 'erlang':'is_map'(InitArgs)"],
    );
    assert_has(
        "spawn/1 must have a false branch for non-map InitArgs.",
        &code,
        &["<'false'> when 'true' ->"],
    );
    assert_has(
        "spawn/1 false-branch must raise type_error for the class.",
        &code,
        &["call 'beamtalk_error':'new'('type_error', 'Counter')"],
    );
    assert_has(
        "type_error must name selector 'spawnWith:'.",
        &code,
        &["call 'beamtalk_error':'with_selector'(TypeErr0, 'spawnWith:')"],
    );
    let dict_hint = beamtalk_cerl_doc::binary::binary_string_literal(
        "spawnWith: expects a Dictionary argument",
    );
    assert_has(
        "type_error must include the Dictionary hint",
        &code,
        &[dict_hint.as_str()],
    );
}

// --- ADR 0153: a class has no slots; class methods and class-side self-sends
// neither read nor write class state ---

/// ADR 0153: a `self.x := v` inside a `classMethods:` fun is rejected (the
/// builder's `classVars:` names no longer make `self.x` a class variable).
#[test]
fn test_builder_class_method_field_write_is_rejected() {
    let src = "Object classBuilder name: #ShadowB; superclass: Object; \
               classMethods: #{ #bump => [:self | self.runs := self.runs + 1] }; register";
    assert!(
        try_codegen(src).is_err(),
        "a class-side field write must not compile"
    );
}

/// ADR 0130 §3 / BT-4301: a `ClassBuilder` `super` / self-send passes the LIVE
/// receiver (`ClassSelf` itself), so a subclass receiver runs the superclass
/// method as itself instead of as the static builder class, and the runtime
/// rebuilds nothing from a tag.
#[test]
fn test_builder_super_and_self_send_pass_live_receiver() {
    let src = "Object classBuilder name: #BT3709Sup; superclass: Object; \
               classMethods: #{ #bump => [:self | super bump], #twice => [:self | self bump] }; \
               register";
    let code = try_codegen(src).expect("builder super/self-send must compile");
    assert_has(
        "builder `super` must pass the live receiver",
        &code,
        &[
            "call 'beamtalk_class_dispatch':'class_super_dispatch'('BT3709Sup', 'bump', [], \
             ClassSelf)",
        ],
    );
    assert_has(
        "builder self-send must pass the live receiver",
        &code,
        &[
            "call 'beamtalk_class_dispatch':'class_self_dispatch_local'('BT3709Sup', 'bump', [], \
             ClassSelf)",
        ],
    );
}

/// BT-4001: a `super` send in a compiled class method (not only a `ClassBuilder`
/// fun) walks the metaclass chain through `class_super_dispatch/4`, keyed on the
/// defining class with the live receiver tag. It must never take the instance
/// `beamtalk_dispatch:super/5` path, whose `Self`/`State` a class method does
/// not bind (erlc rejected the module with `unbound variable 'Self'`). Covered
/// at method level and inside a closure, for Actor, Object and Value classes,
/// and for a sealed class's direct-called `class sealed` method.
#[test]
fn test_class_method_super_uses_class_super_dispatch() {
    let headers = [
        "Actor subclass: C",
        "Object subclass: C",
        "Value subclass: C",
        "sealed Object subclass: C",
    ];
    let bodies = [
        "class run => super peek: 1",
        "class run => #(1, 2) collect: [:x | super peek: x]",
        "class sealed run => super peek: 1",
        "class sealed run => #(1, 2) collect: [:x | [super peek: x] on: Error do: [:e | 0]]",
    ];
    let mut rows = Vec::new();
    for header in headers {
        for body in bodies {
            let src = format!("{header}\n  {body}\n");
            let code = super::compile(&src)
                .unwrap_or_else(|e| panic!("class-side super must compile: {e}\n{src}"));
            assert_has(
                &format!("class-side `super` must route through class_super_dispatch/4:\n{src}"),
                &code,
                &[
                    "call 'beamtalk_class_dispatch':'class_super_dispatch'('C', 'peek:', [",
                    "], ClassSelf)",
                ],
            );
            assert_lacks(
                &format!("class-side `super` must not take the instance super path:\n{src}"),
                &code,
                &[
                    "'beamtalk_dispatch':'super'",
                    "'beamtalk_dispatch':'super_reply'",
                    "'beamtalk_dispatch':'super_value'",
                ],
            );
            rows.push((src, code));
        }
    }
    assert_all_compile_through_erlc(&rows);
}

/// BT-4252: a Behaviour-protocol selector self-sent from a class method
/// (`self name`, `self superclass`, `self includesSelector:`) takes the
/// virtual `class_self_send/3` path, whose class-object protocol fallthrough
/// answers what the external `C name` answers. No call site reaches a
/// `beamtalk_behaviour_intrinsics` function directly: one runtime lookup, the
/// same `Class` chain the type checker resolves the selector against.
#[test]
fn test_class_method_behaviour_protocol_self_send_uses_class_self_send() {
    let headers = [
        "Actor subclass: C",
        "Object subclass: C",
        "Value subclass: C",
        "sealed Object subclass: C",
    ];
    let sends = [
        ("self name", "'name', ["),
        ("self superclass", "'superclass', ["),
        ("self includesSelector: #foo", "'includesSelector:', ["),
    ];
    let mut rows = Vec::new();
    for header in headers {
        for (send, call_tail) in sends {
            for method in ["class run", "class sealed run"] {
                let src = format!("{header}\n  {method} => {send}\n");
                let code = super::compile(&src)
                    .unwrap_or_else(|e| panic!("class-side self-send must compile: {e}\n{src}"));
                assert_has(
                    &format!(
                        "Behaviour-protocol self-send must route through class_self_send/3:\n{src}"
                    ),
                    &code,
                    &[
                        "call 'beamtalk_class_dispatch':'class_self_send'(",
                        call_tail,
                    ],
                );
                assert_lacks(
                    &format!(
                        "Behaviour-protocol self-send must not call an intrinsic directly:\n{src}"
                    ),
                    &code,
                    &["call 'beamtalk_behaviour_intrinsics':"],
                );
                rows.push((src, code));
            }
        }
    }
    assert_all_compile_through_erlc(&rows);
}

/// A builder cascade lexically inside a block still lowers the fun as a class
/// method's own top frame (`block_depth` is reset and restored around it).
#[test]
fn test_builder_cascade_at_block_depth_still_lowers_a_class_method_fun() {
    let src = "Object classBuilder name: #ShadowBlk; superclass: Object; \
               classMethods: #{ #twice => [:self | self bump] }; register";
    let tokens = beamtalk_core::source_analysis::lex_with_eof(src);
    let (module, _diags) = beamtalk_core::source_analysis::parse(tokens);
    let expr = module
        .expressions
        .into_iter()
        .next()
        .expect("expected one top-level expression")
        .expression;
    let mut generator = CoreErlangGenerator::new("test");
    generator.block_depth = 1; // Simulate the cascade sitting inside a block
    let code = generator
        .expression_doc(&expr)
        .expect("classMethods block must compile")
        .to_pretty_string();
    assert_has(
        "builder fun lowered from inside a block is a class-method fun.",
        &code,
        &["'twice' => fun (ClassSelf)"],
    );
    assert_eq!(
        generator.block_depth, 1,
        "block_depth must be restored after lowering the builder fun"
    );
}

/// ADR 0130 §3: an explicit own-class reference or a `class sealed` selector
/// in an open class is a guarded direct call (BT-4301) that passes and
/// rebinds nothing either.
#[test]
fn test_open_class_static_class_self_send_is_a_plain_direct_call() {
    for body in [
        "class foo => 1\n\n  class bar => self foo\n\n  class baz => OpenCls bar\n",
        "class foo => 1\n\n  class sealed bar => self foo\n\n  class baz => self bar\n",
    ] {
        let src = format!("Object subclass: OpenCls\n  {body}");
        let code = codegen_source(&src);
        let start = code
            .find("'class_baz'/1 = fun")
            .expect("class_baz function present");
        let rest = &code[start..];
        let end = rest[1..].find("\n'").map_or(rest.len(), |e| e + 1);
        let baz = &rest[..end];
        assert_has(
            "static open-class call is a plain direct call",
            baz,
            &["call 'test':'class_bar'("],
        );
        assert_lacks(
            "static open-class call is a plain direct call",
            baz,
            &["ClassVars"],
        );
    }
}

// --- direct Value construction (cross-class `new` / keyword ctors) ---
//
// An unqualified class reference in a fresh generator is never an
// own-class reference (no class is being compiled), so it reaches
// `generate_class_method_call` — the cross-class path. Own-class
// construction (`Pt new` inside `Pt`) routes to the self-send path
// instead, which was already direct (keyword shape,
// `try_instantiation_intrinsic` for `new`).

/// Builds a generator with a hand-planted verdict for one class:
/// `keyword` joins the direct-call selector set (the generic
/// `class_<sel>` shape), `direct_new0`/`direct_new1` ride the dedicated
/// flags — what `compute_direct_call_eligible` produces for a stateless
/// Value subclass. Planting the map directly tests emission without
/// depending on hierarchy construction.
fn generator_with_direct_constructors(
    class: &str,
    keyword: Option<&str>,
    direct_new0: bool,
    direct_new1: bool,
) -> CoreErlangGenerator {
    let mut generator = CoreErlangGenerator::new("bt@test@main");
    let mut selectors = std::collections::HashSet::new();
    if let Some(kw) = keyword {
        selectors.insert(kw.to_string());
    }
    generator.direct_call_eligible.insert(
        class.to_string(),
        DirectCallClassInfo {
            module_name: "bt@test@pt".into(),
            selectors,
            direct_new0,
            direct_new1,
        },
    );
    generator
}

fn unqualified_class_reference(name: &str) -> Expression {
    let end = u32::try_from(name.len()).expect("fixture name fits in a span");
    Expression::ClassReference {
        name: Identifier::new(name, Span::new(0, end)),
        package: None,
        span: Span::new(0, end),
    }
}

/// One row of [`test_direct_constructor_codegen_table`].
struct DirectCtorCase {
    label: &'static str,
    /// keyword constructor selector baked into the class metadata, if any
    keyword: Option<&'static str>,
    /// `new0` / keyword-constructor eligibility flags for `generator_with_direct_constructors`
    flags: (bool, bool),
    selector: MessageSelector,
    arguments: Vec<Expression>,
    has: &'static [&'static str],
    lacks: &'static [&'static str],
    /// `(needle, expected occurrence count)`
    counts: &'static [(&'static str, usize)],
}

/// BT-4679: the former `test_direct_new0_emits_guarded_module_new_call`,
/// `test_direct_new0_flag_off_falls_back_to_class_send`,
/// `test_direct_keyword_constructor_emits_class_fn_call` and
/// `test_direct_new1_stays_on_class_send` tests (ADR 0170 §2 changed the last one): how a send to an unqualified `Pt` class
/// reference compiles for each constructor eligibility configuration.
#[test]
#[allow(clippy::too_many_lines)] // a data table: one entry per former test
fn test_direct_constructor_codegen_table() {
    let cases = vec![
        // BT-4409: `Pt new` on an eligible Value builds via a direct `Module:'new'()` call
        // behind the static call key `{Module, 'new', Tag}` (BT-4316's shape), whose miss
        // path asks the runtime with arity 0 (`new/0` takes no `ClassSelf`) and whose
        // fallback is `class_send`.
        DirectCtorCase {
            label: "eligible `Pt new` is guarded by its static call key",
            keyword: None,
            flags: (true, false),
            selector: MessageSelector::Unary("new".into()),
            arguments: vec![],
            has: &[
                "case call 'persistent_term':'get'('Pt class static calls', ~{}~) of <~{{'bt@test@pt', 'new', 'Pt class'} := ",
                "<_> when 'true' -> call 'beamtalk_class_shadow_flags':'static_call_target'({'bt@test@pt', 'new', 'Pt class'}, 'Pt', 'new', 0)",
                // the hit arm calls the synthesized builder directly
                "<_> when 'true' -> call 'bt@test@pt':'new'()",
                // a declined key falls back to class_send of `new`
                "'beamtalk_object_class':'class_send'(",
                "'new', [])",
            ],
            lacks: &[],
            counts: &[("call 'bt@test@pt':'new'()", 1)],
        },
        // The map entry may exist (e.g. for the keyword ctor) while `new` itself is
        // ineligible (custom `new`); the send must fall back.
        DirectCtorCase {
            label: "ineligible `Pt new` falls back to class_send",
            keyword: Some("x:y:"),
            flags: (false, false),
            selector: MessageSelector::Unary("new".into()),
            arguments: vec![],
            has: &["call 'beamtalk_object_class':'class_send'('Pt', 'new', [])"],
            lacks: &[":'new'()", "class_exists"],
            counts: &[],
        },
        // `Pt x: 1 y: 2` on an eligible Value uses the generic guarded direct-call shape
        // (`class_x:y:/3` ignores its `ClassSelf` arg, but gets the class reference like
        // every class method, BT-4301). BT-4316/BT-4442: the hit path is one read of the
        // class's static call map, matched on the call target's key, whose value is the
        // class reference; a miss asks the runtime, which installs it only while the guard
        // holds. The direct call is the case's last arm, in tail position, passed the
        // key's value as `ClassSelf`; no `try` wraps it. The hit path calls nothing else:
        // no flag read, no `function_exported/3`, no `class_exists/1`.
        DirectCtorCase {
            label: "eligible keyword constructor calls class_x:y:/3 behind a static call key",
            keyword: Some("x:y:"),
            flags: (true, true),
            selector: MessageSelector::Keyword(vec![
                KeywordPart::new("x:", Span::new(3, 5)),
                KeywordPart::new("y:", Span::new(9, 11)),
            ]),
            arguments: vec![
                Expression::Literal(Literal::Integer(1), Span::new(6, 7)),
                Expression::Literal(Literal::Integer(2), Span::new(12, 13)),
            ],
            has: &[
                "case call 'persistent_term':'get'('Pt class static calls', ~{}~) of <~{{'bt@test@pt', 'class_x:y:', 'Pt class'} := ",
                "<_> when 'true' -> call 'beamtalk_class_shadow_flags':'static_call_target'({'bt@test@pt', 'class_x:y:', 'Pt class'}, 'Pt', 'x:y:', 3)",
                "<_> when 'true' -> call 'bt@test@pt':'class_x:y:'(_StaticSelf",
                // a declined key falls back to class_send
                "of <'false'> when 'true' -> call 'beamtalk_object_class':'class_send'('Pt', 'x:y:', [",
            ],
            // no `nil` class self (BT-4037); the hit path is the key read only
            lacks: &[
                "'nil'",
                "direct_call_ok",
                "function_exported",
                "try ",
                "class_exists",
            ],
            counts: &[("call 'bt@test@pt':'class_x:y:'(", 1)],
        },
        // ADR 0170 §2: `Pt new: #{}` calls the generated `new/1` behind its own key, with
        // arity 1; nothing tests an argument that is written as a map.
        DirectCtorCase {
            label: "eligible `Pt new: #{}` is guarded by its static call key",
            keyword: None,
            flags: (true, true),
            selector: MessageSelector::Keyword(vec![KeywordPart::new("new:", Span::new(3, 7))]),
            arguments: vec![Expression::MapLiteral {
                pairs: vec![],
                span: Span::new(8, 11),
            }],
            has: &[
                "case call 'persistent_term':'get'('Pt class static calls', ~{}~) of <~{{'bt@test@pt', 'new:', 'Pt class'} := ",
                "<_> when 'true' -> call 'beamtalk_class_shadow_flags':'static_call_target'({'bt@test@pt', 'new:', 'Pt class'}, 'Pt', 'new:', 1)",
                "of <'false'> when 'true' -> call 'beamtalk_object_class':'class_send'('Pt', 'new:', [",
                "<_> when 'true' -> call 'bt@test@pt':'new'(",
            ],
            lacks: &["is_map"],
            counts: &[
                ("call 'bt@test@pt':'new'(", 1),
                ("'beamtalk_object_class':'class_send'(", 1),
            ],
        },
        // An argument that may be no map is tested; the dynamic path answers one that is not.
        DirectCtorCase {
            label: "eligible `Pt new: 1` tests its argument",
            keyword: None,
            flags: (true, true),
            selector: MessageSelector::Keyword(vec![KeywordPart::new("new:", Span::new(3, 7))]),
            arguments: vec![Expression::Literal(Literal::Integer(1), Span::new(8, 9))],
            has: &[
                "case call 'erlang':'is_map'(",
                "<'true'> when 'true' -> call 'bt@test@pt':'new'(",
                "<'false'> when 'true' -> call 'beamtalk_object_class':'class_send'('Pt', 'new:', [",
            ],
            lacks: &[],
            counts: &[
                ("call 'bt@test@pt':'new'(", 1),
                ("'beamtalk_object_class':'class_send'(", 2),
            ],
        },
        DirectCtorCase {
            label: "ineligible `Pt new: #{}` falls back to class_send",
            keyword: None,
            flags: (true, false),
            selector: MessageSelector::Keyword(vec![KeywordPart::new("new:", Span::new(3, 7))]),
            arguments: vec![Expression::MapLiteral {
                pairs: vec![],
                span: Span::new(8, 11),
            }],
            has: &["'beamtalk_object_class':'class_send'('Pt', 'new:', ["],
            lacks: &[":'new'(", "static_call_target"],
            counts: &[],
        },
    ];
    for case in cases {
        let mut generator =
            generator_with_direct_constructors("Pt", case.keyword, case.flags.0, case.flags.1);
        let receiver = unqualified_class_reference("Pt");
        let output = generator
            .generate_message_send(&receiver, &case.selector, &case.arguments)
            .unwrap()
            .to_pretty_string();
        assert_has(case.label, &output, case.has);
        assert_lacks(case.label, &output, case.lacks);
        for (needle, expected) in case.counts {
            assert_eq!(
                output.matches(needle).count(),
                *expected,
                "[{}] occurrences of {needle:?}. Got:\n{output}",
                case.label
            );
        }
    }
}

#[test]
fn test_new_without_eligible_entry_falls_back_to_class_send() {
    // a class with no verdict at all (unknown, stateful,
    // actor) keeps today's behavior — fail closed to `class_send`.
    let mut generator = CoreErlangGenerator::new("bt@test@main");
    let receiver = unqualified_class_reference("Pt");
    let selector = MessageSelector::Unary("new".into());

    let doc = generator
        .generate_message_send(&receiver, &selector, &[])
        .unwrap();
    let output = doc.to_pretty_string();

    assert_has(
        "`new` with no eligibility entry must dispatch via class_send.",
        &output,
        &["'beamtalk_object_class':'class_send'"],
    );
}

#[test]
fn test_value_meta_bakes_direct_constructors() {
    // end to end: a stateless Value subclass bakes its
    // constructor verdicts into `__beamtalk_meta` — `new` (and `new:`,
    // whose chain here is just the builtin-Value router) under
    // `direct_constructors`. The keyword ctor is an ordinary class method
    // (BT-4301: no `direct_class_methods` table is baked any more).
    let src = "Value subclass: Pt\n  field: x = 0\n  field: y = 0\n";
    let code = codegen_source(src);
    assert_has(
        "stateless Value must bake new/new: verdicts.",
        &code,
        &["'direct_constructors' => ['new', 'new:']"],
    );
    assert_lacks(
        "no direct_class_methods table is baked (BT-4301).",
        &code,
        &["direct_class_methods"],
    );
    super::assert_compiles_through_erlc("test", &code);
}

/// BT-4132: an indirect Value subclass (here under the abstract stdlib
/// `Collection`, whose chain has no user `new:`) bakes the same verdicts as a
/// direct `Value subclass:`, and a `TestCase` subclass does too.
#[test]
fn test_indirect_value_meta_bakes_direct_constructors() {
    let code = codegen_source("Collection subclass: MyBag\n  field: n = 0\n");
    assert_has(
        "an indirect Value subclass must bake new/new: verdicts.",
        &code,
        &["'direct_constructors' => ['new', 'new:']"],
    );
    super::assert_compiles_through_erlc("test", &code);
    let test_case = codegen_source("TestCase subclass: MyTest\n  testOne => nil\n");
    assert_has(
        "a TestCase subclass is an indirect Value subclass.",
        &test_case,
        &["'direct_constructors' => ['new', 'new:']"],
    );
}

/// BT-4409: every class bakes its own `defines_user_class_new1` fact (the
/// one `ClassHierarchy::defines_user_class_new1` rule): false for a plain
/// Value subclass, true for a class defining a class-side `new:`.
#[test]
fn test_meta_bakes_defines_user_class_new1() {
    let plain = codegen_source("Value subclass: Pt\n  field: x = 0\n");
    assert_has(
        "a class without a user `new:` bakes false.",
        &plain,
        &["'defines_user_class_new1' => 'false'"],
    );
    let custom = codegen_source("Object subclass: Custom\n\n  class new: m => m\n");
    assert_has(
        "a class with a user class-side `new:` bakes true.",
        &custom,
        &["'defines_user_class_new1' => 'true'"],
    );
    super::assert_compiles_through_erlc("test", &plain);
}

/// BT-4479: every class bakes its own `defines_user_class_new0` fact (the
/// one `ClassHierarchy::defines_user_class_new0` rule): false for a plain
/// class, true for a class defining a class-side `new`.
#[test]
fn test_meta_bakes_defines_user_class_new0() {
    let plain = codegen_source("Value subclass: Pt\n  field: x = 0\n");
    assert_has(
        "a class without a user `new` bakes false.",
        &plain,
        &["'defines_user_class_new0' => 'false'"],
    );
    let custom = codegen_source("Object subclass: Custom\n\n  class new => 1\n");
    assert_has(
        "a class with a user class-side `new` bakes true.",
        &custom,
        &["'defines_user_class_new0' => 'true'"],
    );
}

#[test]
fn test_value_with_custom_new_omits_it_from_baked_constructors() {
    // fail-closed: a user-defined class-side `new` removes only
    // `new` from the baked verdicts.
    let src = "Value subclass: Custom\n  field: x = 0\n\n  class new => self x: 41\n";
    let code = codegen_source(src);
    assert_lacks(
        "custom `new` must not bake a direct `new` verdict.",
        &code,
        &["'direct_constructors' => ['new'"],
    );
}

/// BT-4464: an explicit class-side `new` that is a plain FFI forward (the
/// `Reference new` shape) bakes a direct `new` verdict, so a dynamic
/// `Tag new` builds in the caller behind the BT-4409 guard, and the
/// module's own static `Tag new` takes the guarded `Module:new()` call.
#[test]
fn test_explicit_ffi_class_new_bakes_direct_new() {
    let src = "sealed Object subclass: Tag\n\n  class sealed new -> Tag => (Erlang erlang) make_ref\n\n  class fresh -> Tag => Tag new\n";
    let code = codegen_source(src);
    assert_has(
        "an FFI-forward class `new` bakes a direct `new` verdict.",
        &code,
        &["'direct_constructors' => ['new']"],
    );
    assert_has(
        "the module's own static `Tag new` uses the guarded constructor key.",
        &code,
        &["'Tag class static calls', ~{}~) of <~{{'bt@tag', 'new', 'Tag class'}"],
    );
    super::assert_compiles_through_erlc("test", &code);

    // The verdict is sound only because `new/0` is the `class_new` delegate
    // a dynamic `new` would call: pin that shape for
    // both accepted bodies, so a change to `generate_delegating_new` cannot
    // leave the verdict stale silently.
    let native = codegen_source(
        "Value subclass: Q native: beamtalk_queue\n\n  class sealed new -> Q => self delegate\n",
    );
    for (what, class, module) in [
        ("FFI forward", "Tag", &code),
        ("native `self delegate`", "Q", &native),
    ] {
        assert_has(
            &format!("{what}: bakes a direct `new` verdict"),
            module,
            &["'direct_constructors' => ['new']"],
        );
        assert_has(
            &format!("{what}: `new/0` must delegate to `class_new/1`"),
            module,
            &[&format!(
                "'new'/0 = fun () ->\n    call 'test':'class_new'({{'$beamtalk_class', '{class}'}})"
            )],
        );
    }

    // A body that sends to `self` is not called directly.
    let basic = codegen_source("Object subclass: Tag\n\n  class new => self basicNew\n");
    assert_lacks(
        "`self basicNew` must not bake a direct `new` verdict.",
        &basic,
        &["'direct_constructors' => ['new'"],
    );
}

/// BT-4475: an explicit class-side `new:` forwarding to one of the class's
/// own in-caller class methods leaves `new:` out of the class's published
/// `process_bound_class_selectors`, so a `new:` send takes the ADR 0142
/// in-caller path; any other `new:` keeps the full list.
#[test]
fn test_explicit_forwarding_class_new1_is_not_process_bound() {
    let full = "'process_bound_class_selectors' => ['new', 'new:', ";
    let without = "'process_bound_class_selectors' => ['new', 'startLink', ";
    let code = codegen_source(
        "Object subclass: Bag2\n\n  class withAll: xs => (Erlang lists) reverse: xs\n\n  class new: xs => self withAll: xs\n",
    );
    assert_has(
        "a forwarding `new:` is not process-bound",
        &code,
        &[without],
    );
    assert_lacks("a forwarding `new:` is not process-bound", &code, &[full]);
    super::assert_compiles_through_erlc("test", &code);
    let basic = codegen_source("Object subclass: Tag\n\n  class new: xs => self basicNew\n");
    assert_has(
        "`self basicNew` keeps `new:` process-bound",
        &basic,
        &[full],
    );
}

/// ADR 0167 §4: a class-side constructor leaves the class's published
/// `process_bound_class_selectors` only when every call it makes is on the
/// safe table, and `startLink` / `startLink:` follow the same rule as `new:`.
#[test]
fn test_unproven_constructors_stay_process_bound() {
    let published = |source: &str| {
        let code = codegen_source(source);
        let list = code
            .lines()
            .find_map(|l| l.split("'process_bound_class_selectors' => [").nth(1))
            .and_then(|rest| rest.split(']').next())
            .expect("process_bound_class_selectors in meta")
            .to_string();
        ["new:", "startLink", "startLink:"]
            .into_iter()
            .filter(|s| list.split(", ").any(|entry| entry == format!("'{s}'")))
            .collect::<Vec<_>>()
    };
    assert_eq!(
        published(
            "Object subclass: Tag\n\n  class new: x => (Erlang lists) reverse: x\n\n  class startLink => (Erlang erlang) make_ref\n\n  class startLink: x => (Erlang lists) reverse: x\n",
        ),
        Vec::<&str>::new(),
        "proven constructors run in the caller"
    );
    assert_eq!(
        published(
            "Object subclass: Tag\n\n  class new: x => (Erlang my_native) open: x\n\n  class startLink => (Erlang my_native) start_link\n\n  class startLink: x => (Erlang my_native) start_link: x\n",
        ),
        ["new:", "startLink", "startLink:"],
        "a call nobody has looked at goes to the constructor owner"
    );
}

/// BT-4501: the compile-time rule and the published per-class list agree.
/// For every stdlib class, `ClassHierarchy::runs_class_method_in_caller(c,
/// "new:")` (read by block-escape analysis, `actor-state-abroad` and the
/// class-method FFI lints, here through the generated builtin snapshot a
/// referencing module sees) is `true` exactly when codegen leaves `new:` out
/// of that class's `process_bound_class_selectors`.
#[test]
fn test_runs_class_method_in_caller_new1_agrees_with_published_list_over_stdlib() {
    use beamtalk_core::semantic_analysis::class_hierarchy::ClassHierarchy;
    let dir = beamtalk_workspace::cargo_workspace_root!().join("stdlib/src");
    let hierarchy = ClassHierarchy::with_builtins();
    let mut in_caller = Vec::new();
    let mut checked = 0;
    for entry in std::fs::read_dir(&dir).expect("read stdlib/src") {
        let path = entry.expect("dir entry").path();
        if path.extension().is_none_or(|e| e != "bt") {
            continue;
        }
        let source = std::fs::read_to_string(&path).expect("read stdlib source");
        let tokens = beamtalk_core::source_analysis::lex_with_eof(&source);
        let (module, _) = beamtalk_core::source_analysis::parse(tokens);
        let [class] = module.classes.as_slice() else {
            continue;
        };
        let name = class.name.name.as_str();
        let Ok(code) = crate::core_erlang::generate_module(
            &module,
            crate::core_erlang::CodegenOptions::new("test"),
        ) else {
            continue;
        };
        let list = code
            .lines()
            .find_map(|l| l.split("'process_bound_class_selectors' => [").nth(1))
            .and_then(|rest| rest.split(']').next())
            .unwrap_or_else(|| panic!("{name}: no process_bound_class_selectors in meta"));
        let published_bound = list.split(", ").any(|s| s == "'new:'");
        let rule = hierarchy.runs_class_method_in_caller(name, "new:");
        assert_eq!(
            rule,
            !published_bound,
            "{name}: runs_class_method_in_caller(\"new:\") = {rule}, but codegen {} `new:` \
             from process_bound_class_selectors",
            if published_bound { "keeps" } else { "omits" }
        );
        if rule {
            in_caller.push(name.to_string());
        }
        checked += 1;
    }
    assert!(checked > 50, "expected to check the stdlib, got {checked}");
    in_caller.sort();
    assert_eq!(
        in_caller,
        ["Array", "AtomicCounter", "List", "Set", "Tuple"]
    );
}

/// BT-4640: with the superclass in a sibling file, a caller file that only has
/// the Pass 1 `ClassInfo`s (and, for the `add_external_superclasses` branch,
/// just the superclass index) answers `runs_class_method_in_caller(c, "new:")`
/// exactly as the defining module's codegen publishes
/// `process_bound_class_selectors`.
#[test]
fn test_new1_verdict_agrees_across_files_with_sibling_parent() {
    use beamtalk_core::semantic_analysis::class_hierarchy::ClassHierarchy;
    use std::collections::HashMap;
    let parse = |src: &str| {
        let tokens = beamtalk_core::source_analysis::lex_with_eof(src);
        beamtalk_core::source_analysis::parse(tokens).0
    };
    let fwd_src = "Base subclass: Fwd\n  class withAll: xs => (Erlang lists) reverse: xs\n  class new: xs => self withAll: xs\n";
    let fwd = parse(fwd_src);
    let published_bound = |code: &str| {
        let list = code
            .lines()
            .find_map(|l| l.split("'process_bound_class_selectors' => [").nth(1))
            .and_then(|rest| rest.split(']').next())
            .expect("process_bound_class_selectors in meta");
        list.split(", ").any(|s| s == "'new:'")
    };
    let index: HashMap<String, String> = HashMap::from([
        ("Fwd".to_string(), "Base".to_string()),
        ("Base".to_string(), "Object".to_string()),
    ]);
    let cases = [
        ("Object subclass: Base\n", true),
        ("Actor subclass: Base\n", false),
        ("Value subclass: Base\n", true),
    ];
    for (base_src, with_infos_expected) in cases {
        let base = parse(base_src);
        for use_infos in [true, false] {
            // Defining module's codegen.
            let mut options = crate::core_erlang::CodegenOptions::new("test")
                .with_class_superclass_index(index.clone());
            if use_infos {
                options = options.with_class_hierarchy(ClassHierarchy::extract_class_infos(&base));
            }
            let code = crate::core_erlang::generate_module(&fwd, options).expect("codegen");
            let codegen_in_caller = !published_bound(&code);
            // A sibling caller's view: its own module, plus the same injection.
            let caller = parse("Object subclass: Caller\n");
            let (mut h, _) = ClassHierarchy::build(&caller);
            let mut infos = ClassHierarchy::extract_class_infos(&fwd);
            if use_infos {
                infos.extend(ClassHierarchy::extract_class_infos(&base));
            }
            h.add_from_beam_meta(infos);
            h.add_external_superclasses(&index);
            assert_eq!(
                h.runs_class_method_in_caller("Fwd", "new:"),
                codegen_in_caller,
                "use_infos={use_infos}, base={base_src}"
            );
            if use_infos {
                assert_eq!(codegen_in_caller, with_infos_expected, "{base_src}");
            }
        }
    }
}

/// BT-4644: a superclass-index stub ancestor (`add_external_superclasses`)
/// is a cross-file parent with an unknown surface, so neither codegen nor
/// analysis treats the subclass's explicit `new:` as in-caller (ADR 0153
/// removed the class-variable half of that doubt; the constructor chain rule
/// still fails closed). Both must agree through the self-sufficient `generate_module`
/// path with a sibling superclass known only from `class_superclass_index`.
#[test]
fn test_stub_ancestor_new1_is_process_bound_and_verdicts_agree() {
    use beamtalk_core::semantic_analysis::class_hierarchy::ClassHierarchy;
    let src = "Sibling subclass: Kid\n  class new: xs => (Erlang lists) reverse: xs\n";
    let tokens = beamtalk_core::source_analysis::lex_with_eof(src);
    let (module, _) = beamtalk_core::source_analysis::parse(tokens);
    let mut index = std::collections::HashMap::new();
    index.insert("Sibling".to_string(), "Object".to_string());
    let code = generate_module(
        &module,
        CodegenOptions::new("kid").with_class_superclass_index(index.clone()),
    )
    .expect("codegen");
    let list = code
        .lines()
        .find_map(|l| l.split("'process_bound_class_selectors' => [").nth(1))
        .and_then(|rest| rest.split(']').next())
        .expect("process_bound_class_selectors in meta");
    let published_bound = list.split(", ").any(|s| s == "'new:'");
    assert!(
        published_bound,
        "stub ancestor must keep `new:` bound: {list}"
    );

    // Analysis side, as `generate_module` builds it: register `Kid`, inject
    // the index stub, then ask about `Kid`.
    let (built, _) = ClassHierarchy::build(&module);
    let mut hierarchy = built;
    let _ = hierarchy.add_external_superclasses(&index);
    // An ordinary class method of the stub runs in the caller (ADR 0153).
    assert!(hierarchy.runs_class_method_in_caller("Sibling", "foo"));
    assert_eq!(
        hierarchy.runs_class_method_in_caller("Kid", "new:"),
        !published_bound,
        "analysis and codegen must agree on Kid's new:"
    );
}

#[test]
fn test_actor_meta_omits_direct_constructors() {
    // actor classes have no constructor anchor, so no key is
    // baked at all (only eligible classes change).
    let src = "Actor subclass: Srv\n  state: value = 0\n";
    let code = codegen_source(src);
    assert_lacks(
        "actor modules must not bake a direct_constructors key.",
        &code,
        &["direct_constructors"],
    );
}

#[test]
fn test_long_keyword_ctor_bakes_hashed_meta_key() {
    // a keyword ctor over many fields exceeds Erlang's 255-char
    // atom limit; its `class_method_info` key must be the hashed
    // `kw_<hash>` form (like send sites and `class_method_info` keys), or
    // the module's own `.core` fails to scan (`core_scan_error` — this
    // broke BUnit fixtures such as `value_many_fields.bt`).
    use std::fmt::Write as _;
    let mut src = String::from("Value subclass: WideVal\n");
    for i in 0..32 {
        writeln!(src, "  field: field{i:02} = 0").expect("write to String cannot fail");
    }
    let code = codegen_source(&src);
    let raw_kw: String = (0..32).fold(String::new(), |mut acc, i| {
        write!(acc, "field{i:02}:").expect("write to String cannot fail");
        acc
    });
    assert!(
        raw_kw.len() > 255,
        "test setup must build an over-long keyword (got {} chars)",
        raw_kw.len()
    );
    assert_lacks(
        "over-long keyword ctor selector must not appear raw anywhere",
        &code,
        &[raw_kw.as_str()],
    );
    assert_has(
        "baked direct entry must use the hashed 'kw_<hash>' key.",
        &code,
        &["'kw_"],
    );
    super::assert_compiles_through_erlc("test", &code);
}

// --- primitive dispatch/3 target module ---

/// The `dispatch/3` an actor with `@primitive` methods emits delegates to the
/// actor's own Erlang module. For a class whose name already starts with
/// `Beamtalk` that module is `beamtalk_<rest>`, never `beamtalk_beamtalk_<rest>`.
#[test]
fn test_primitive_dispatch_3_targets_unprefixed_module_for_beamtalk_class() {
    let src = concat!(
        "Actor subclass: BeamtalkRuntime\n",
        "  doIt => @primitive \"doIt\"\n",
    );
    let code = codegen_source(src);
    assert_has(
        "dispatch/3 must delegate to 'beamtalk_runtime'.",
        &code,
        &["call 'beamtalk_runtime':'dispatch'(Selector, Args, Self)"],
    );
    assert_lacks(
        "module name must not be double-prefixed.",
        &code,
        &["beamtalk_beamtalk_runtime"],
    );
}

#[test]
fn test_primitive_dispatch_3_targets_prefixed_module_for_plain_class() {
    let src = concat!(
        "Actor subclass: HttpRouter\n",
        "  doIt => @primitive \"doIt\"\n",
    );
    let code = codegen_source(src);
    assert_has(
        "dispatch/3 must delegate to 'beamtalk_http_router'.",
        &code,
        &["call 'beamtalk_http_router':'dispatch'(Selector, Args, Self)"],
    );
}

/// ADR 0156 Phase 2b (BT-5979): `self` slot reflection in a cell-mode method
/// reads and writes the cell, not the `State` variable, and keeps no threaded
/// opt-out.
#[test]
fn test_self_slot_reflection_lowers_in_cell_mode() {
    let code = codegen(concat!(
        "Actor subclass: Srv\n",
        "  state: x = 0\n\n",
        "  go: name =>\n",
        "    self fieldAt: name put: 42.\n",
        "    self clearField: name.\n",
        "    (self hasField: name) ifTrue: [^self fieldAt: name].\n",
        "    7\n",
    ));
    assert_has(
        "slot reflection goes through the cell helpers",
        &code,
        &[
            "call 'beamtalk_actor_state':'put'(Self,",
            "call 'beamtalk_actor_state':'clear'(Self,",
            "call 'beamtalk_actor_state':'has'(Self,",
            "call 'beamtalk_reflection':'read_field'(",
        ],
    );
    assert_lacks(
        "no threaded State read for slot reflection",
        &code,
        &["'beamtalk_primitive':'send'(State"],
    );
    super::assert_compiles_through_erlc("test", &code);
}

/// BT-5979: the closure forms: `fieldAt:` reads the creation-time capture away
/// from home, `hasField:` answers from it (`has/3`), and the module compiles.
#[test]
fn test_self_slot_reflection_in_closure_lowers_in_cell_mode() {
    let code = codegen(concat!(
        "Actor subclass: Srv\n",
        "  state: x = 0\n\n",
        "  go: name =>\n",
        "    [self fieldAt: name put: 1] value.\n",
        "    [self clearField: name] value.\n",
        "    [self fieldAt: name] value.\n",
        "    [self hasField: name] value\n",
    ));
    assert_has(
        "closure slot reflection goes through the cell helpers",
        &code,
        &[
            "call 'beamtalk_actor_state':'put'(Self,",
            "call 'beamtalk_actor_state':'clear'(Self,",
            "call 'beamtalk_actor_state':'view'(Self,",
            "call 'beamtalk_actor_state':'has'(Self, ",
        ],
    );
    super::assert_compiles_through_erlc("test", &code);
}

/// BT-5979: `hasField:` in a closure answers from the capture away from home
/// (`has/3`), where the method body reads the cell (`has/2`).
#[test]
fn test_self_has_field_in_closure_uses_capture() {
    let code = codegen(concat!(
        "Actor subclass: Srv\n",
        "  state: x = 0\n\n",
        "  go => [self hasField: #x]\n",
    ));
    assert_has(
        "closure hasField: passes the capture",
        &code,
        &["call 'beamtalk_actor_state':'has'(Self, "],
    );
    // The call is `has(Self, Name, Capture)`: three arguments, so one comma
    // after `Self, `. The name is a fresh variable, so the arity is what tells
    // `has/3` from the home-only `has/2`.
    let call = "call 'beamtalk_actor_state':'has'(Self, ";
    let args = code
        .split(call)
        .nth(1)
        .and_then(|rest| rest.split(')').next())
        .expect("a has call");
    assert_eq!(
        args.matches(',').count(),
        1,
        "closure hasField: must be has/3 (Self, Name, Capture), got args `Self, {args}`"
    );
    super::assert_compiles_through_erlc("test", &code);
}

/// BT-6195: a primitive class whose ancestor (not `Object`) declares
/// `fieldNames` — `Class`/`Metaclass` under `Behaviour` — must neither answer
/// it with the hard-coded `[]` reflection arm nor claim it in `has_method/1`:
/// both leave it to the superclass delegation. Pinned on the emitted output.
#[test]
fn test_bt6195_inherited_field_names_is_neither_dispatched_nor_claimed() {
    let src = "Behaviour subclass: Bt6195Meta\n  foo => 1";
    let tokens = beamtalk_core::source_analysis::lex_with_eof(src);
    let (module, _diags) = beamtalk_core::source_analysis::parse(tokens);
    let code = generate_module(&module, CodegenOptions::new("bt@stdlib@bt6195_meta"))
        .expect("codegen should succeed");
    assert_lacks(
        "an inherited `fieldNames` must not be answered by `dispatch/3` or listed by `has_method/1`",
        &code,
        &["'fieldNames'"],
    );
}

/// BT-6195: the declaring class routes `fieldNames` to its own method, and a
/// class with no ancestor declaration keeps the reflection arm.
#[test]
fn test_bt6195_own_and_default_field_names_arms() {
    let own = "Object subclass: Bt6195Own\n  fieldNames => #(#x)";
    let tokens = beamtalk_core::source_analysis::lex_with_eof(own);
    let (module, _diags) = beamtalk_core::source_analysis::parse(tokens);
    let code = generate_module(&module, CodegenOptions::new("bt@stdlib@bt6195_own"))
        .expect("codegen should succeed");
    assert_has(
        "a class declaring `fieldNames` answers through its own method",
        &code,
        &["call 'bt@stdlib@bt6195_own':'fieldNames'(Self)"],
    );

    // No ancestor below `Object` declares it: the reflection arm answers `[]`.
    let plain = "Object subclass: Bt6195Plain\n  foo => 1";
    let tokens = beamtalk_core::source_analysis::lex_with_eof(plain);
    let (module, _diags) = beamtalk_core::source_analysis::parse(tokens);
    let code = generate_module(&module, CodegenOptions::new("bt@stdlib@bt6195_plain"))
        .expect("codegen should succeed");
    assert_has(
        "a plain primitive class keeps the `[]` reflection arm",
        &code,
        &["<'fieldNames'> when 'true' ->\n            []"],
    );
}

// ---------------------------------------------------------------------------
// BT-6693: `super` in a ClassBuilder instance-method block.
// ---------------------------------------------------------------------------

#[test]
fn super_in_builder_instance_block_starts_above_the_built_class() {
    let code = try_codegen(
        "Object classBuilder name: #BT6693; superclass: Object; \
         methods: #{ #a => [:inst | super a], #b: => [:inst :x | [super b: x] value] }; \
         addMethod: #c body: [:inst | super class]; register",
    )
    .expect("should compile");
    assert_has(
        "super in a method block dispatches from the built class",
        &code,
        &[
            "call 'beamtalk_primitive':'builder_super_send'('a', [], ",
            "call 'beamtalk_primitive':'builder_super_send'('b:', [",
            "'BT6693')",
        ],
    );
    assert!(
        !code.contains("super_reply"),
        "no state-threading super send in a method block:\n{code}"
    );
}

#[test]
fn super_in_builder_instance_block_needs_a_literal_name() {
    let src = "Object classBuilder name: aName; superclass: Object; \
               methods: #{ #a => [:inst | super a] }; register";
    match try_codegen(src) {
        Err(CodeGenError::UnsupportedFeature { feature, .. }) => assert_has(
            "the error names the missing literal name",
            &feature,
            &["literal `name:` symbol"],
        ),
        other => panic!("expected UnsupportedFeature, got: {other:?}"),
    }
}

#[test]
fn a_nested_builders_super_is_not_the_computed_name_builders() {
    let src = "Object classBuilder name: aName; superclass: Object; methods: #{ #a => [:inst | \
               Object classBuilder name: #Inner; superclass: Object; \
               methods: #{ #b => [:j | super b] }; register] }; register";
    try_codegen(src).expect("the inner `super` has a literal-named class to start above");
}

#[test]
fn a_super_outside_a_nested_builders_method_blocks_is_the_computed_name_builders() {
    let src = "Object classBuilder name: aName; superclass: Object; methods: #{ #a => [:inst | \
               Object classBuilder name: #Inner; superclass: (super a); register] }; register";
    match try_codegen(src) {
        Err(CodeGenError::UnsupportedFeature { .. }) => {}
        other => panic!("expected UnsupportedFeature, got: {other:?}"),
    }
}

#[test]
fn a_nested_builders_class_method_super_is_not_the_computed_name_builders() {
    let src = "Object classBuilder name: aName; superclass: Object; methods: #{ #a => [:inst | \
               Object classBuilder name: #Inner; superclass: Object; \
               classMethods: #{ #b => [:s | super b] }; register] }; register";
    try_codegen(src).expect("the inner `super` is the nested class method's");
}

#[test]
fn a_nested_builders_added_class_method_super_is_not_the_computed_name_builders() {
    let src = "Object classBuilder name: aName; superclass: Object; methods: #{ #a => [:inst | \
               Object classBuilder name: #Inner; superclass: Object; \
               addClassMethod: #b body: [:s | super b]; register] }; register";
    try_codegen(src).expect("the inner `super` is the nested class method's");
}

#[test]
fn a_super_in_a_nested_builders_computed_key_class_method_is_the_computed_name_builders() {
    for setter in [
        "classMethods: #{ aKey => [:s | super b] }",
        "addClassMethod: #'at:put' body: [:s | super b]",
    ] {
        let src = format!(
            "Object classBuilder name: aName; superclass: Object; methods: #{{ #a => [:inst | \
             Object classBuilder name: #Inner; superclass: Object; {setter}; register] }}; register"
        );
        match try_codegen(&src) {
            Err(CodeGenError::UnsupportedFeature { .. }) => {}
            other => panic!("{setter}: expected UnsupportedFeature, got: {other:?}"),
        }
    }
}
