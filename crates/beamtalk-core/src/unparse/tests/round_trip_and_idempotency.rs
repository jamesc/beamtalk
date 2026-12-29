// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Parse → unparse → parse round-tripping, idempotency (including against the
//! `getting-started` examples and `fixtures/` corpus), and identity
//! (already-canonical source is a formatting no-op) tests.

use super::common::*;

// --- Round-trip: parse → unparse → parse ---

#[test]
fn round_trip_simple_expression() {
    let source = "42";
    let module = parse_source(source);
    let unparsed = unparse_module(&module);
    let module2 = parse_source(&unparsed);
    assert_eq!(module.expressions.len(), module2.expressions.len());
    // Expressions should be structurally equivalent (ignoring spans)
    for (a, b) in module.expressions.iter().zip(module2.expressions.iter()) {
        assert!(
            expressions_equivalent(&a.expression, &b.expression),
            "Round-trip mismatch:\n  original: {a:?}\n  after round-trip: {b:?}"
        );
    }
}

#[test]
fn round_trip_assignment() {
    let source = "x := 42";
    let module = parse_source(source);
    let unparsed = unparse_module(&module);
    let module2 = parse_source(&unparsed);
    assert_eq!(module.expressions.len(), module2.expressions.len());
    for (a, b) in module.expressions.iter().zip(module2.expressions.iter()) {
        assert!(expressions_equivalent(&a.expression, &b.expression));
    }
}

#[test]
fn round_trip_message_send() {
    let source = "x size";
    let module = parse_source(source);
    let unparsed = unparse_module(&module);
    let module2 = parse_source(&unparsed);
    assert_eq!(module.expressions.len(), module2.expressions.len());
    for (a, b) in module.expressions.iter().zip(module2.expressions.iter()) {
        assert!(
            expressions_equivalent(&a.expression, &b.expression),
            "Round-trip mismatch:\n  original: {a:?}\n  after round-trip: {b:?}"
        );
    }
}

#[test]
fn round_trip_class_definition() {
    let source = "Actor subclass: Counter\n  state: value = 0\n\n  getValue => self.value";
    let module = parse_source(source);
    let unparsed = unparse_module(&module);
    let module2 = parse_source(&unparsed);
    // Class count must match
    assert_eq!(
        module.classes.len(),
        module2.classes.len(),
        "Class count mismatch after round-trip.\n  unparsed: {unparsed:?}"
    );
    // Class name must match
    assert_eq!(module.classes[0].name.name, module2.classes[0].name.name);
    // Method count must match
    assert_eq!(
        module.classes[0].methods.len(),
        module2.classes[0].methods.len()
    );
}

#[test]
fn round_trip_class_with_native_keyword() {
    let source = "Actor subclass: Foo native: my_module\n  doIt => 42";
    let module = parse_source(source);
    let unparsed = unparse_module(&module);
    let module2 = parse_source(&unparsed);
    assert_eq!(module2.classes.len(), 1);
    assert_eq!(
        module2.classes[0]
            .backing_module
            .as_ref()
            .map(|id| id.name.as_str()),
        Some("my_module"),
        "backing_module lost after round-trip.\n  unparsed: {unparsed:?}"
    );
    assert_eq!(module2.classes[0].methods.len(), 1);
}

/// Structural equivalence check ignoring spans.
fn expressions_equivalent(a: &Expression, b: &Expression) -> bool {
    match (a, b) {
        (Expression::Literal(la, _), Expression::Literal(lb, _)) => la == lb,
        (Expression::Identifier(ia), Expression::Identifier(ib)) => ia.name == ib.name,
        (
            Expression::Assignment {
                target: ta,
                value: va,
                ..
            },
            Expression::Assignment {
                target: tb,
                value: vb,
                ..
            },
        ) => expressions_equivalent(ta, tb) && expressions_equivalent(va, vb),
        (
            Expression::MessageSend {
                receiver: ra,
                selector: sa,
                arguments: aa,
                is_cast: ca,
                ..
            },
            Expression::MessageSend {
                receiver: rb,
                selector: sb,
                arguments: ab,
                is_cast: cb,
                ..
            },
        ) => {
            ca == cb
                && sa == sb
                && expressions_equivalent(ra, rb)
                && aa.len() == ab.len()
                && aa.iter().zip(ab).all(|(x, y)| expressions_equivalent(x, y))
        }
        _ => false,
    }
}

// --- Idempotency tests with realistic source strings ---

#[test]
fn idempotent_line_comment() {
    assert_idempotent("// a line comment\nx := 42\n");
}

#[test]
fn idempotent_license_header() {
    assert_idempotent(
        "// Copyright 2026 James Casey\n// SPDX-License-Identifier: Apache-2.0\nx := 1\n",
    );
}

#[test]
fn idempotent_class_with_line_comment() {
    assert_idempotent("// A useful class\nObject subclass: Foo\n  bar => 42\n");
}

#[test]
fn idempotent_class_definition() {
    assert_idempotent("Actor subclass: Counter\n  state: value = 0\n\n  getValue => self.value\n");
}

// --- `late` modifier (ADR 0124 §1) ---

#[test]
fn idempotent_late_state_declaration() {
    assert_idempotent(
        "typed Actor subclass: CodexClient\n  late state: proc :: Subprocess\n\n  launch => self.proc\n",
    );
}

#[test]
fn round_trip_late_state_slot_kind() {
    let source = "typed Actor subclass: CodexClient\n  late state: proc :: Subprocess\n  state: nextId :: Integer\n";
    let module = parse_source(source);
    let unparsed = unparse_module(&module);
    let module2 = parse_source(&unparsed);
    let class = &module2.classes[0];
    assert_eq!(class.state.len(), 2);
    assert_eq!(
        class.state[0].slot_kind,
        crate::ast::SlotKind::Late,
        "unparsed:\n{unparsed}"
    );
    assert_eq!(class.state[0].name.name, "proc");
    assert_eq!(
        class.state[1].slot_kind,
        crate::ast::SlotKind::Eager,
        "unparsed:\n{unparsed}"
    );
}

// --- `internal` fields (ADR 0071, BT-7391) ---

#[test]
fn internal_slots_keep_their_modifiers_in_one_order() {
    let source = "Actor subclass: Machine\n  internal state: gears = 1  // turned\n  late   internal state: pump :: Pump\n\n  /// Doc.\n  internal late state: engine :: Engine\n\n  internal turn => 1\n";
    let formatted = unparse_module(&parse_source(source));
    assert_eq!(
        formatted,
        source.replace("late   internal state:", "internal late state:")
    );
    assert_idempotent(source);
}

// --- Blank line round-trip ---

#[test]
fn idempotent_method_body_blank_lines() {
    assert_idempotent("Object subclass: Foo\n\n  doStuff =>\n    x := 1\n\n    x + 1\n");
}

#[test]
fn idempotent_method_body_no_blank_lines() {
    assert_idempotent("Object subclass: Foo\n\n  doStuff =>\n    x := 1\n    x + 1\n");
}

#[test]
fn consecutive_blank_lines_collapsed() {
    // Multiple blank lines should collapse to a single one
    let source = "Object subclass: Foo\n\n  doStuff =>\n    x := 1\n\n\n\n    x + 1\n";
    let pass1 = unparse_module(&parse_source(source));
    // Count actual blank lines between x := 1 and x + 1
    let between = pass1
        .split("x := 1")
        .nth(1)
        .unwrap()
        .split("x + 1")
        .next()
        .unwrap();
    let newline_count = between.chars().filter(|&c| c == '\n').count();
    // Should have exactly 2 newlines (one for end of `x := 1` line, one blank line)
    assert_eq!(
        newline_count, 2,
        "Expected 2 newlines (= 1 blank line) between statements, got {newline_count} in: {between:?}"
    );
    // And it should be idempotent after that
    let pass2 = unparse_module(&parse_source(&pass1));
    assert_eq!(pass1, pass2, "Not idempotent after blank line collapse");
}

#[test]
fn idempotent_module_level_blank_lines() {
    assert_idempotent("x := 1\n\ny := 2\n");
}

// --- Block formatting ---

#[test]
fn short_block_renders_inline() {
    // A short single-statement block fits within 80 columns → inline
    let source = "x ifTrue: [^1]";
    let module = parse_source(source);
    let out = unparse_module(&module);
    assert_eq!(out, "x ifTrue: [^1]");
}

#[test]
fn short_block_with_param_renders_inline() {
    let source = "coll do: [:x | x println]";
    let module = parse_source(source);
    let out = unparse_module(&module);
    assert_eq!(out, "coll do: [:x | x println]");
}

#[test]
fn multi_statement_block_always_breaks() {
    let source = "[\n  x println.\n  y println\n]";
    let module = parse_source(source);
    let out = unparse_module(&module);
    // Multi-statement: always broken, newlines separate statements (no dots)
    assert!(
        out.contains("x println\n  y println"),
        "expected broken multi-stmt block without dots in: {out:?}"
    );
}

#[test]
fn long_block_breaks() {
    // A block whose body cannot fit on the send's line breaks: body on the
    // next line with 2-space indent, `]` on its own line, and the lone block
    // argument still hugs the receiver.
    let long_name = "aVeryLongVariableNameThatDefinitelyExceedsTheLineWidthLimitWhenInsideABlock";
    let source = format!("x ifTrue: [{long_name} foo: {long_name} bar: 1]");
    let module = parse_source(&source);
    let out = unparse_module(&module);
    assert!(
        out.starts_with("x ifTrue: [\n  "),
        "expected the lone block argument to hug the receiver: {out:?}"
    );
    assert!(
        out.ends_with("\n]"),
        "expected `]` on its own line: {out:?}"
    );
}

// --- Idempotency tests for block formatting ---

#[test]
fn idempotent_short_block_inline() {
    assert_idempotent("x ifTrue: [^1]\n");
}

#[test]
fn idempotent_block_with_param() {
    assert_idempotent("coll do: [:x | x println]\n");
}

#[test]
fn idempotent_multi_statement_block() {
    assert_idempotent("[\n  x println.\n  y println\n]\n");
}

#[test]
fn idempotent_iftrue_guard() {
    assert_idempotent("flag ifTrue: [^42]\n");
}

// --- Idempotency tests using example .bt files ---

#[test]
fn idempotent_hello_bt() {
    assert_idempotent(include_str!(
        "../../../../../examples/getting-started/src/hello.bt"
    ));
}

#[test]
fn idempotent_hanoi_bt() {
    assert_idempotent(include_str!(
        "../../../../../examples/getting-started/src/hanoi.bt"
    ));
}

#[test]
fn idempotent_point_bt() {
    assert_idempotent(include_str!(
        "../../../../../examples/getting-started/src/point.bt"
    ));
}

// --- Identity tests: first-pass must be a no-op on canonical source ---

#[test]
fn identity_hello_bt() {
    assert_identity(include_str!(
        "../../../../../examples/getting-started/src/hello.bt"
    ));
}

#[test]
fn identity_hanoi_bt() {
    assert_identity(include_str!(
        "../../../../../examples/getting-started/src/hanoi.bt"
    ));
}

#[test]
fn identity_point_bt() {
    assert_identity(include_str!(
        "../../../../../examples/getting-started/src/point.bt"
    ));
}

#[test]
fn identity_counter_bt() {
    assert_identity(include_str!(
        "../../../../../examples/getting-started/src/counter.bt"
    ));
}

#[test]
fn identity_logging_counter_bt() {
    assert_identity(include_str!(
        "../../../../../examples/getting-started/src/logging_counter.bt"
    ));
}

#[test]
fn identity_protoobject_proxy_bt() {
    assert_identity(include_str!(
        "../../../../../examples/getting-started/src/transparent_proxy.bt"
    ));
}

// --- Identity tests: fixture files ---

#[test]
fn identity_fixture_value_class() {
    assert_identity(include_str!("../fixtures/value_class.bt"));
}

#[test]
fn identity_fixture_actor_class() {
    assert_identity(include_str!("../fixtures/actor_class.bt"));
}

#[test]
fn identity_fixture_method_comments() {
    assert_identity(include_str!("../fixtures/method_comments.bt"));
}

#[test]
fn identity_fixture_blocks() {
    assert_identity(include_str!("../fixtures/blocks.bt"));
}

#[test]
fn identity_fixture_standalone_methods() {
    assert_identity(include_str!("../fixtures/standalone_methods.bt"));
}

#[test]
fn identity_fixture_package_qualified_superclass() {
    assert_identity(include_str!("../fixtures/package_qualified_superclass.bt"));
}

#[test]
fn identity_fixture_keyword_blocks() {
    assert_identity(include_str!("../fixtures/keyword_blocks.bt"));
}

#[test]
fn identity_fixture_long_keyword_messages() {
    assert_identity(include_str!("../fixtures/long_keyword_messages.bt"));
}

#[test]
fn identity_empty_source() {
    assert_identity("");
}

#[test]
fn identity_fixture_tuple_literals() {
    assert_identity(include_str!("../fixtures/tuple_literals.bt"));
}

#[test]
fn tuple_literal_trailing_comma_is_normalised_away() {
    let formatted = format_source("x := {#a, 1,}\n").expect("format");
    assert_eq!(formatted, "x := {#a, 1}\n");
    let formatted = format_source("{a, b,} := t\n").expect("format");
    assert_eq!(formatted, "{a, b} := t\n");
}

#[test]
fn tuple_literal_interpolation_keeps_padding() {
    // `"{{a, b}}"` would be rejected by the lexer, so the unparser must
    // keep (or add) the padding when the interpolation starts with `{`.
    assert_identity("x := \"x { {a, b} } y\"\n");
    assert_identity("x := \"x { {a, b} size } y\"\n");
    assert_identity("x := \"x {a} y\"\n");
}

// --- Round-trip: type annotations preserved (BT-4108) ---

/// Assert `source` (already canonical, trailing newline included) survives
/// a parse → unparse → parse round-trip with a byte-identical AST:
///
/// - `format_source` must succeed (no error diagnostics) and be a no-op,
///   so the re-parse below sees identical bytes and identical spans;
/// - the re-parsed [`Module`] must equal the original, proving no
///   annotation (or anything else) was lost or altered.
#[track_caller]
fn assert_annotation_round_trip(source: &str) {
    let formatted = format_source(source).expect("test source must parse without errors");
    assert_eq!(
        formatted, source,
        "formatter changed canonical annotated source.\n\noriginal:\n{source}\n\nformatted:\n{formatted}"
    );
    let module = parse_source(source);
    let module2 = parse_source(&formatted);
    assert_eq!(
        module, module2,
        "AST changed by parse → unparse → parse round-trip.\n\nsource:\n{source}"
    );
}

#[test]
fn round_trip_typed_block_param_simple() {
    // The BT-4108 repro: `[:x :: Integer | x + 1]` must keep its annotation.
    assert_annotation_round_trip("#(1, 2, 3) collect: [:x :: Integer | x + 1]\n");
}

#[test]
fn round_trip_typed_block_params_multiple() {
    assert_annotation_round_trip(
        "d inject: 0 into: [:acc :: Integer :each :: Integer | acc + each]\n",
    );
}

#[test]
fn round_trip_typed_block_param_generic() {
    assert_annotation_round_trip("xs do: [:each :: List(Integer) | each println]\n");
}

#[test]
fn round_trip_typed_block_param_block_type() {
    assert_annotation_round_trip("self run: [:f :: Block(Integer, String) | f value: 1]\n");
}

#[test]
fn round_trip_typed_block_param_union() {
    // A top-level union would swallow the block's `|` separator, so the
    // unparser keeps the grouping parens the source needs to re-parse.
    assert_annotation_round_trip("[:x :: (Integer | String) | x]\n");
}

#[test]
fn round_trip_typed_block_param_singleton() {
    assert_annotation_round_trip("[:s :: #north | s]\n");
}

#[test]
fn round_trip_typed_block_param_difference() {
    // Like unions, `&`/`\` chains only re-parse in annotation position
    // inside grouping parens.
    assert_annotation_round_trip("[:s :: (Symbol \\ #foo) | s]\n");
    assert_annotation_round_trip("[:p :: (Printable & Comparable) | p]\n");
}

// --- Round-trip: the other annotation sites (BT-4108 sweep) ---

#[test]
fn round_trip_method_param_annotations() {
    assert_annotation_round_trip(
        "Object subclass: Calc\n\n  add: x :: Integer to: y :: Integer -> Integer => x + y\n",
    );
}

#[test]
fn round_trip_method_return_type_annotation() {
    assert_annotation_round_trip("Object subclass: Box\n\n  size -> Integer => 42\n");
}

#[test]
fn round_trip_state_and_field_annotations() {
    assert_annotation_round_trip(
        "Object subclass: Annotated\n  state: count :: Integer = 0\n  field: name :: String | Nil\n",
    );
}

#[test]
fn round_trip_annotated_local() {
    assert_annotation_round_trip("x :: Integer := 5\n");
}

// --- Native declarations (BT-4144) ---

/// Assert `source` (already canonical, trailing newline included) survives
/// a parse → unparse → parse round-trip with a byte-identical AST.
#[track_caller]
fn assert_native_round_trip(source: &str) {
    let formatted = format_source(source).expect("test source must parse without errors");
    assert_eq!(
        formatted, source,
        "formatter changed canonical source.\n\noriginal:\n{source}\n\nformatted:\n{formatted}"
    );
    let module = parse_source(source);
    let module2 = parse_source(&formatted);
    assert_eq!(
        module, module2,
        "AST changed by parse → unparse → parse round-trip.\n\nsource:\n{source}"
    );
}

#[test]
fn native_declaration_round_trips() {
    // `beamtalk fmt` used to erase `declare native:` blocks entirely.
    assert_native_round_trip(
        "/// Type declarations for Erlang module `lists`.\ndeclare native: lists\n  node -> Symbol\n  reverse: list :: List(T) -> List(T)\n  member: elem :: T in: list :: List(T) -> Boolean\n",
    );
}

#[test]
fn native_declaration_keeps_source_order() {
    // Interleaved back into source position, not grouped by kind: a
    // native declaration after a class stays after it.
    assert_native_round_trip(
        "Object subclass: Calc\n\n  add: x to: y => x + y\n\ndeclare native: lists\n  reverse: list :: List(T) -> List(T)\n",
    );
}

#[test]
fn native_declaration_header_trailing_comment() {
    assert_native_round_trip("declare native: lists  // FFI stubs\n  node -> Symbol\n");
}

#[test]
fn binary_pattern_new_spellings_round_trip() {
    // BT-4143: every new binary-pattern spelling unparses back to itself —
    // utf16/utf32, unit:N in the specifier list, and float, string, and
    // character literal values.
    for source in [
        "x match: [<<c/utf16, rest/binary>> -> c]",
        "x match: [<<d/utf32, rest/binary>> -> d]",
        "x match: [<<v:2/unit:8, rest/binary>> -> v]",
        "x match: [<<v:16/signed-little-unit:2, rest/binary>> -> v]",
        "x match: [<<1.5/float, rest/binary>> -> rest]",
        "x match: [<<-1.5/float, rest/binary>> -> rest]",
        "x match: [<<\"hi\", rest/binary>> -> rest]",
        "x match: [<<$A, rest/binary>> -> rest]",
    ] {
        assert_idempotent(source);
    }
}

// --- Round-trip: annotated destructuring elements (BT-5284) ---

#[test]
fn round_trip_typed_tuple_destructure() {
    assert_annotation_round_trip("{_, sid :: Integer, es :: Boolean} := frame\n");
}

#[test]
fn round_trip_typed_array_destructure() {
    assert_annotation_round_trip("#[a :: Integer, b, c :: String] := xs\n");
}

#[test]
fn round_trip_typed_map_destructure() {
    assert_annotation_round_trip("#{#id => i :: Integer, #name => n} := m\n");
}
