// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Actor `initialize`/`handle_continue` chaining (ADR 0078) and
//! typed-field-without-default validation, including inherited and
//! cross-file ancestor `ClassInfo` lookups.

use super::*;

// ── initialize chain codegen coverage ────────────────────────────

/// `init/1` never calls `initialize` inline. As a subclass's state helper
/// (`__skip_initialize__`) it answers the state alone, else
/// `beamtalk_actor_chain:init_result/3`, which defers the chain to
/// `handle_continue/2`, so that a send to `self` in `initialize` cannot deadlock.
#[test]
fn test_actor_init_defers_initialize_to_the_runtime() {
    let code = codegen_named(
        concat!(
            "Actor subclass: Counter\n",
            "  state: value = 0\n\n",
            "  initialize =>\n",
            "    self.value := 10\n\n",
            "  getValue => self.value\n",
        ),
        "counter",
    );
    assert_has(
        "init/1 answers the state alone to a subclass, and else defers",
        &code,
        &[
            "'__skip_initialize__', FinalState",
            "{'ok', CleanState}",
            "call 'beamtalk_actor_chain':'init_result'('Counter', FinalState, _ChainFacts)",
        ],
    );
    assert_has(
        "handle_continue/2 runs the chain",
        &code,
        &[
            "'handle_continue'/2 = fun (Continue, State) ->",
            "<'initialize'> when 'true' ->",
            "call 'beamtalk_actor_chain':'run_initialize'('Counter', State)",
            "{'noreply', InitCleanState}",
        ],
    );
}

/// BT-7119: what the superclass chain decides about a start is read when the actor
/// starts. So the generated callbacks are the same whatever `initialize`,
/// `terminate:`, `onLinkedExit:reason:` and fields without a default there are.
#[test]
fn test_actor_chain_is_not_fixed_in_the_generated_code() {
    use beamtalk_core::semantic_analysis::class_hierarchy::{ClassInfo, DeclaredType};
    let callbacks = |src: &str, mid: ClassInfo| {
        let tokens = beamtalk_core::source_analysis::lex_with_eof(src);
        let (module, _) = beamtalk_core::source_analysis::parse(tokens);
        let code = generate_module(
            &module,
            CodegenOptions::new("leaf").with_class_hierarchy(vec![mid]),
        )
        .expect("codegen should succeed");
        [
            "'init'/1 = fun",
            "'handle_continue'/2 = fun",
            "'handle_info'/2 = fun",
        ]
        .map(|start| {
            let body = extract_core_fn(&code, start).expect(start);
            // The committed-state guard (BT-4113) names the fields, and is checked
            // at run time.
            body.lines()
                .filter(|l| !l.contains("'__class_mod__' := _Key0"))
                .collect::<Vec<_>>()
                .join("\n")
        })
    };
    let plain = ClassInfo {
        state: vec!["need".into()],
        ..ClassInfo::test("Mid", Some("Server"))
    };
    let mut with_field = plain.clone();
    with_field
        .state_types
        .insert("need".into(), DeclaredType::parse("Integer"));
    with_field.state_has_default.insert("need".into(), false);
    let expected = callbacks("Mid subclass: Leaf\n  other => nil\n", plain.clone());
    assert_eq!(
        callbacks("Mid subclass: Leaf\n  other => nil\n", with_field),
        expected
    );
    for method in [
        "initialize => nil",
        "terminate: _reason => nil",
        "onLinkedExit: _pid reason: _reason => nil",
    ] {
        let src = format!("Mid subclass: Leaf\n  {method}\n");
        assert_eq!(callbacks(&src, plain.clone()), expected, "{method}");
    }
}

/// When a class inherits from a user-defined Actor (not directly
/// from `Actor`), `init/1` must call the parent's `init/1` to accumulate
/// inherited state, then merge the child's own fields on top, and propagate
/// any `{error, Reason}` the parent returns.
///
/// This is also the cross-file inherited-state regression coverage.
/// The parent (`Counter`) is compiled in a *separate* module — its AST is absent
/// here — yet the child correctly pulls the parent's state via `bt@counter:init/1`.
/// This is why the old AST-only `collect_inherited_fields` was removed: the
/// super-init chain already handles cross-file / stdlib / package parents.
#[test]
fn test_init_parent_actor_subclass_calls_parent_init() {
    // LoggingCounter extends Counter (itself an Actor subclass).
    // Compiling only LoggingCounter — Counter's AST is absent, but the
    // superclass name "Counter" != "Actor" triggers the parent-init path.
    let src = concat!(
        "Counter subclass: LoggingCounter\n",
        "  state: logCount = 0\n",
    );
    let code = codegen_named(src, "logging_counter");

    // init/1 must delegate to the parent module's init/1.
    assert_has(
        "init/1 must call parent bt@counter:init/1",
        &code,
        &["'bt@counter':'init'("],
    );

    // The parent's returned state is bound and then merged with child fields.
    assert_has(
        "init/1 must bind parent state as ParentState",
        &code,
        &["ParentState"],
    );
    assert_has(
        "init/1 must create ChildFields map for child-only state",
        &code,
        &["ChildFields"],
    );
    assert_has(
        "init/1 must merge parent and child state into MergedState",
        &code,
        &["MergedState"],
    );
    assert_has(
        "init/1 must produce FinalState (MergedState + InitArgs overrides)",
        &code,
        &["FinalState"],
    );

    // Parent init errors must be propagated, not swallowed.
    assert_has(
        "init/1 must propagate parent {error, Reason} without modification",
        &code,
        &["{'error', Reason}"],
    );

    // The child's own state field must appear in ChildFields.
    assert_has(
        "ChildFields must include the child's own logCount state field",
        &code,
        &["'logCount'"],
    );
}

/// BT-3534 (ADR 0123 Phase 0): every generated actor `init/1` must stamp
/// `'__shape_version__' => 1` into its default state — the base-class
/// `DefaultState` map, alongside `'__class_mod__'`. `shapeVersion:` itself
/// is a later phase, so every class is version 1 today; this test pins the
/// key/value pair the generator must emit regardless.
#[test]
fn test_init_base_actor_writes_shape_version_one() {
    let src = concat!(
        "Actor subclass: Counter\n", //
        "  state: value = 0\n",
    );
    let code = codegen_named(src, "counter");

    assert_has(
        "init/1's DefaultState must stamp '__shape_version__' => 1",
        &code,
        &["'__shape_version__' => 1"],
    );
}

/// BT-3534: the same stamp must appear in a subclass's `ChildFields` map
/// (the parent-init path), not just the base-class `DefaultState` map.
#[test]
fn test_init_subclass_actor_writes_shape_version_one() {
    let src = concat!(
        "Counter subclass: LoggingCounter\n",
        "  state: logCount = 0\n",
    );
    let code = codegen_named(src, "logging_counter");

    assert_has(
        "init/1's ChildFields must stamp '__shape_version__' => 1",
        &code,
        &["'__shape_version__' => 1"],
    );
}

/// ADR 0123 §1 (BT-3537): once `shapeVersion:` is declared, `init/1` writes
/// the class's own declared value, not the Phase 0 hardcoded `1`.
#[test]
fn test_init_actor_with_declared_shape_version_writes_real_value() {
    let src = concat!(
        "Actor subclass: Cart\n",
        "  shapeVersion: 3\n",
        "  state: items = #()\n",
    );
    let code = codegen_named(src, "cart");

    assert_has(
        "init/1's DefaultState must stamp the declared shapeVersion: 3, not the default",
        &code,
        &["'__shape_version__' => 3"],
    );
    assert_lacks(
        "init/1 must not also stamp the default 1 for a class declaring shapeVersion: 3",
        &code,
        &["'__shape_version__' => 1"],
    );
}

// ── Fields that need a value ─────────────────────────────────────────────────

/// Shared helper: a single-class Actor Module with one typed-no-default state field.
fn make_actor_typed_no_default(field_name: &str, ty: TypeAnnotation) -> Module {
    let s = Span::new(0, 0);
    let class = ClassDefinition {
        state: vec![StateDeclaration {
            type_annotation: Some(ty),
            slot_kind: beamtalk_core::ast::SlotKind::default(),
            is_internal: false,
            ..StateDeclaration::new(Identifier::new(field_name, s), s)
        }],
        ..ClassDefinition::test_at("TestActor", Some("Actor"), ClassKind::Actor, s)
    };
    Module {
        pipeline_sends: beamtalk_core::ast::PipelineSends::default(),
        literal_comments: beamtalk_core::ast::LiteralComments::default(),
        classes: vec![class],
        span: s,
        ..empty_module()
    }
}

/// The `init_required_fields` entry of the metadata of an actor with one field
/// `slot` of type `ty` without a default: what `beamtalk_actor_chain` checks after
/// `initialize`, with the type as the error shows it.
fn init_required_fields(ty: TypeAnnotation) -> Option<String> {
    let module = make_actor_typed_no_default("slot", ty);
    let code = generate_module(&module, CodegenOptions::new("bt@test_actor"))
        .expect("codegen should succeed");
    code.lines()
        .find_map(|l| l.trim().strip_prefix("'init_required_fields' => "))
        .map(|l| l.trim_end_matches(',').to_string())
}

#[test]
fn test_meta_lists_the_fields_an_actor_start_checks() {
    let s = Span::new(0, 0);
    let simple = |name: &'static str| TypeAnnotation::simple(name, s);
    let cases = [
        (simple("Integer"), "Integer"),
        (
            TypeAnnotation::Singleton {
                name: "ok".into(),
                span: s,
            },
            "#ok",
        ),
        (TypeAnnotation::SelfType { span: s }, "Self"),
        (TypeAnnotation::SelfClass { span: s }, "Self class"),
        (
            TypeAnnotation::generic(Identifier::new("Collection", s), vec![simple("Integer")], s),
            "Collection(Integer)",
        ),
        (
            TypeAnnotation::ClassOf {
                class_name: Identifier::new("Actor", s),
                span: s,
            },
            "Actor class",
        ),
        (
            TypeAnnotation::union(vec![simple("Integer"), simple("False")], s),
            "Integer | False",
        ),
    ];
    for (ty, text) in cases {
        let expected = docvec!["[{'slot', ", leaf::binary_lit(text), "}]"].to_pretty_string();
        assert_eq!(init_required_fields(ty), Some(expected), "{text}");
    }
}

/// A field whose type admits `nil` (ADR 0124 §7) needs no value.
#[test]
fn test_meta_leaves_out_fields_that_admit_nil() {
    let s = Span::new(0, 0);
    let simple = |name: &'static str| TypeAnnotation::simple(name, s);
    for ty in [
        simple("Nil"),
        TypeAnnotation::union(vec![simple("Integer"), simple("Nil")], s),
        TypeAnnotation::union(vec![simple("String"), simple("UndefinedObject")], s),
    ] {
        assert_eq!(init_required_fields(ty.clone()), None, "{ty:?}");
    }
}

/// Neither does one with a default, without a type, or declared `late`; and a
/// `Value`, which has no `initialize`, has another list.
#[test]
fn test_meta_leaves_out_fields_that_need_no_value() {
    let code = codegen_named(
        "Actor subclass: Plain\n  state: a :: Integer = 0\n  state: b\n  late state: c :: Integer\n",
        "plain",
    );
    assert_lacks("an actor", &code, &["init_required_fields"]);
    let code = codegen_named("Value subclass: Point\n  field: x :: Integer\n", "point");
    assert_lacks("a value", &code, &["init_required_fields"]);
}

#[test]
fn test_bt_2720_native_object_instance_delegate_lowers_to_native_call() {
    // ADR 0101: an instance-side `self delegate` on a `native:`
    // Object lowers through beamtalk_erlang_proxy:native_call/4, prepending
    // Self and carrying {Class, Sel} context.
    let src = concat!(
        "Object subclass: Stream native: beamtalk_stream\n",
        "  select: predicate :: Block -> Object => self delegate\n",
        "  asList -> Object => self delegate\n",
    );
    let code = super::codegen(src);
    assert!(
        code.contains(
            "call 'beamtalk_erlang_proxy':'native_call'('beamtalk_stream', 'select', [Self, "
        ),
        "select: should lower to native_call('beamtalk_stream', 'select', [Self, Pred], ...). Got:\n{code}"
    );
    assert_has(
        "native_call should carry {Class, Sel} = {'Stream', 'select:'}",
        &code,
        &["{'Stream', 'select:'}"],
    );
    // Unary delegate: asList -> native_call(..., 'asList', [Self], {'Stream', 'asList'})
    assert_has(
        "asList should lower to native_call('beamtalk_stream', 'asList', [Self], {'Stream', 'asList'}, 'beamtalk')",
        &code,
        &[
            "call 'beamtalk_erlang_proxy':'native_call'('beamtalk_stream', 'asList', [Self], {'Stream', 'asList'}, 'beamtalk')",
        ],
    );
    // Must NOT emit a bare module:fn call for the delegate body.
    assert_lacks(
        "native: delegate must route through the proxy, not a bare beamtalk_stream:select",
        &code,
        &["call 'beamtalk_stream':'select'"],
    );
}

#[test]
fn test_bt_2720_native_object_class_delegate_omits_self() {
    // ADR 0101: a class-side `self delegate` omits self from the arg
    // list (class methods are not instances).
    let src = concat!(
        "Object subclass: Stream native: beamtalk_stream\n",
        "  class from: start :: Integer -> Object => self delegate\n",
    );
    let code = super::codegen(src);
    assert!(
        code.contains("call 'beamtalk_erlang_proxy':'native_call'('beamtalk_stream', 'from', [")
            && code.contains("], {'Stream', 'from:'}, 'beamtalk')"),
        "class from: should lower to native_call('beamtalk_stream', 'from', [Start], {{'Stream', 'from:'}}, 'beamtalk'). Got:\n{code}"
    );
    // The class-side arg list must omit ClassSelf (class methods
    // are not instances).
    assert_lacks(
        "class-side native_call must omit ClassSelf from the arg list",
        &code,
        &["'native_call'('beamtalk_stream', 'from', [ClassSelf"],
    );
}

/// BT-nightly: When an Actor subclass has BOTH an intermediate parent (`has_parent_init=true`)
/// AND its own `initialize` method (`has_initialize=true`), `init/1` must call the parent's
/// init, merge state, and then use the `__skip_initialize__` guard to defer initialize
/// dispatch to `handle_continue` — not call it inline.
#[test]
fn test_actor_with_parent_init_and_initialize_defers_to_handle_continue() {
    let src = concat!(
        "Counter subclass: LoggingInitCounter\n",
        "  state: logCount = 0\n\n",
        "  initialize =>\n",
        "    self.logCount := 0\n\n",
        "  increment =>\n",
        "    self.logCount := self.logCount + 1\n",
        "    super increment\n\n",
        "  getLogCount => self.logCount\n",
    );
    let code = codegen_named(src, "logging_init_counter");

    // init/1 must delegate to the parent module's init/1.
    assert_has(
        "init/1 must call parent bt@counter:init/1",
        &code,
        &["'bt@counter':'init'("],
    );

    // Parent state must be merged with child fields.
    assert_has(
        "init/1 must bind parent state as ParentState",
        &code,
        &["ParentState"],
    );
    assert_has("init/1 must produce FinalState", &code, &["FinalState"]);

    // Because initialize is defined, init/1 must use the __skip_initialize__ guard
    // and defer to handle_continue — NOT call initialize inline.
    assert_has(
        "init/1 must guard initialize dispatch with __skip_initialize__",
        &code,
        &["'__skip_initialize__'"],
    );
    assert_has(
        "init/1 must defer initialize to the runtime",
        &code,
        &["'init_result'('LoggingInitCounter', FinalState, _ChainFacts)"],
    );

    // handle_continue must exist and dispatch initialize.
    assert_has(
        "Module must export handle_continue/2",
        &code,
        &["'handle_continue'/2"],
    );
    assert_has(
        "handle_continue must run the initialize chain",
        &code,
        &["call 'beamtalk_actor_chain':'run_initialize'('LoggingInitCounter', State)"],
    );
}
