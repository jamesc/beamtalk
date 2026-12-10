// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

use crate::core_erlang::tests::{assert_has, assert_lacks, codegen};

#[test]
fn test_list_do_pure_answers_nil_not_foreach_ok() {
    // BT-4619: `lists:foreach/2` answers `ok`; `do:` is declared `-> Nil`,
    // so the inlined call is sequenced and the list arm answers `'nil'`.
    let src = "Object subclass: Walker\n  run: items => items do: [:item | item]\n";
    let code = codegen(src);
    let squashed: String = code.split_whitespace().collect::<Vec<_>>().join(" ");
    assert!(
        squashed.contains("-> do call 'lists':'foreach'("),
        "Pure do: should sequence lists:foreach. Got:\n{code}"
    );
    assert!(
        squashed.contains(") 'nil' <'false'> when 'true' ->"),
        "Pure do: list arm should answer 'nil', not foreach's 'ok'. Got:\n{code}"
    );
}

#[test]
fn test_list_collect_generates_map() {
    // collect: (no mutations) generates lists:map
    let src = "Actor subclass: Srv\n  state: x = 0\n\n  run: items =>\n    items collect: [:item | item]\n";
    let code = codegen(src);
    assert_has(
        "collect: should generate lists:map",
        &code,
        &["'lists':'map'"],
    );
}

#[test]
fn test_list_inject_into_non_literal_value_type_generates_wrapper() {
    // inject:into: with a non-literal block (variable) outside Actor
    // context (no `State` map to thread) emits inline lists:foldl with an
    // arg-swap wrapper: fun (Elem, Acc) -> apply Block (Acc, Elem).
    let src = "Value subclass: Srv\n  state: x = 0\n\n  run: items with: block =>\n    items inject: 0 into: block\n";
    let code = codegen(src);
    assert_has(
        "Non-literal inject:into: should emit inline lists:foldl",
        &code,
        &["'lists':'foldl'"],
    );
    // Non-literal needs an arg-swap wrapper
    assert_has(
        "Non-literal inject:into: should emit arg-swap wrapper",
        &code,
        &["fun (Elem, Acc) -> apply"],
    );
    // Should NOT call the runtime helper
    assert_lacks(
        "Non-literal inject:into: should NOT delegate to runtime helper",
        &code,
        &["'beamtalk_collection':'inject_into'"],
    );
}

#[test]
fn test_list_do_with_field_mutation_threads_state() {
    let _pin = crate::core_erlang::tests::pin_threaded_lowering();
    // do: with field mutation generates a state-threading foldl (not foreach)
    let src = "Actor subclass: Ctr\n  state: sum = 0\n\n  run: items =>\n    items do: [:item | self.sum := self.sum + item]\n";
    let code = codegen(src);
    // Mutation-threading uses foldl to thread state
    assert_has(
        "do: with mutation should use lists:foldl for state threading",
        &code,
        &["'lists':'foldl'"],
    );
    assert_has(
        "do: body should update 'sum' via maps:put",
        &code,
        &["maps':'put'('sum'"],
    );
}

#[test]
fn test_bt1290_local_var_captured_by_nested_timer_block() {
    let _pin = crate::core_erlang::tests::pin_threaded_lowering();
    // local var `y` assigned in do: block must be capturable by a nested block.
    // Before the fix, `let Y = ... in <Timer_case_expr> in StateAcc` was generated,
    // which is invalid Core Erlang (orphaned `in StateAcc` after a closed expression).
    // After the fix, `let Y = ... in let _ = <Timer_case_expr> in StateAcc` is generated.
    let src = concat!(
        "Actor subclass: BugDemo\n",
        "  tick =>\n",
        "    #(1, 2, 3) do: [:x |\n",
        "      y := x + 1\n",
        "      Timer after: 0 do: [self use: y]\n",
        "    ]\n",
        "  use: n => nil\n"
    );
    let code = codegen(src);
    // Y (CoreErlang name for y) must appear inside the nested fun's argument list
    // (ADR 0137: the closure's self-send is a message to `Self`).
    assert_has(
        "Y should be captured by nested block",
        &code,
        &["'send'(Self, 'use:', [Y@])"],
    );
    // The foldl lambda must use `let _ = <Timer_expr> in StateAcc`, not bare `<Timer_expr> in StateAcc`
    // Timer is now a direct call (no class_registry lookup), so check
    // for the `let _ =` wrapping of the Timer class method call.
    // (ADR 0137: the call that runs user code is bracketed, so it is bound by the
    // bracket and the value discarded after the reload.)
    assert!(
        code.contains("call 'bt@stdlib@timer':'class_after:do:'")
            && code.contains("let _Synced")
            && code.contains("let _ = _Synced"),
        "Last expr in do: body with plain lets must be bound, not left bare. Got:\n{code}"
    );
}

#[test]
fn test_bt1291_destructure_then_on_do_last_expr() {
    let _pin = crate::core_erlang::tests::pin_threaded_lowering();
    // #[...] list destructuring (has_plain_lets=true) followed by
    // `on:Exception do:` as the last expression produces the same
    // `<bindings> in <on_do_expr> in StateAcc` pattern as the case above.
    let src = concat!(
        "Actor subclass: BugDemo\n",
        "  tick =>\n",
        "    #() do: [:te |\n",
        "      #[a, b] := te\n",
        "      [a printString] on: Exception do: [:e | nil]\n",
        "    ]\n"
    );
    // Must compile without panic (before the fix this generated invalid Core Erlang)
    let code = codegen(src);
    // The last expr must be wrapped with `let _ =` to be valid Core Erlang
    assert_has(
        "Last expr after destructure must use let _ = binding",
        &code,
        &["let _ = "],
    );
}

#[test]
fn test_bt1290_field_mutation_then_general_last_expr() {
    let _pin = crate::core_erlang::tests::pin_threaded_lowering();
    // same fix also applies when has_mutations=true (field write before general last expr).
    // Before the fix: `let StateAcc1 = maps:put(...) in <external_call> in StateAcc1` — invalid.
    // After the fix: `let StateAcc1 = maps:put(...) in let _ = <external_call> in StateAcc1`.
    let src = concat!(
        "Actor subclass: Ctr\n",
        "  state: n = 0\n",
        "  run: items =>\n",
        "    items do: [:item | self.n := self.n + item. Timer after: 0 do: [item printString]]\n"
    );
    let code = codegen(src);
    // The last expr (Timer send) must be wrapped with `let _ =`
    // Timer is now a direct call (no class_registry lookup), so check
    // for the `let _ =` wrapping of the Timer class method call.
    assert!(
        code.contains("call 'bt@stdlib@timer':'class_after:do:'")
            && code.contains("let _Synced")
            && code.contains("let _ = _Synced"),
        "Last expr after field mutation must be bound, not left bare. Got:\n{code}"
    );
}

#[test]
fn test_list_do_multi_stmt_first_is_pure_generates_let_underscore() {
    // Multi-statement do: body where the first statement is a pure expression
    // must emit `let _ = <expr> in ...` (not bare `<expr> in ...`) — Core Erlang requires
    // non-last expressions to be bound.  The "+" call must appear as the RHS of a let.
    let src = "Actor subclass: Ctr\n  state: n = 0\n\n  run: items =>\n    items do: [:item | item + 1. self.n := self.n + 1]\n";
    let code = codegen(src);
    // The first expression (item + 1) is non-last; it must be bound as `let _ = ... in`
    // not emitted bare as `<expr> in` which is invalid Core Erlang.
    let has_bare_expr_in = code.contains("call 'erlang':'%2B'") && {
        // Find the position of the '+' call and check what precedes it
        if let Some(pos) = code.find("call 'erlang':'%2B'") {
            // Look for "let _ = " immediately before the + call (within 20 chars)
            let before = &code[pos.saturating_sub(20)..pos];
            !before.contains("let _ = ") && !before.contains("let _")
        } else {
            false
        }
    };
    assert!(
        !has_bare_expr_in,
        "First non-last pure expr in do: body must emit 'let _ = ...' binding, not bare expr. Got:\n{code}"
    );
}

#[test]
fn test_list_collect_multi_stmt_first_is_pure_generates_let_underscore() {
    // Same fix for collect: — first non-last pure expr must be bound.
    let src = "Actor subclass: Ctr\n  state: n = 0\n\n  run: items =>\n    items collect: [:item | item + 1. self.n := self.n + 1. item * 2]\n";
    let code = codegen(src);
    // item + 1 is first and non-last — must be wrapped with let _ = ... in
    let has_bare_expr_in = code.contains("call 'erlang':'%2B'") && {
        if let Some(pos) = code.find("call 'erlang':'%2B'") {
            let before = &code[pos.saturating_sub(20)..pos];
            !before.contains("let _ = ") && !before.contains("let _")
        } else {
            false
        }
    };
    assert!(
        !has_bare_expr_in,
        "First non-last pure expr in collect: body must emit 'let _ = ...' binding. Got:\n{code}"
    );
}

// ── Tuple-accumulator tests ──────────────────────────────────

#[test]
fn test_do_with_local_mutation_uses_tuple_acc() {
    let _pin = crate::core_erlang::tests::pin_threaded_lowering();
    // do: with only local mutation should use tuple accumulator:
    // - element(N, ...) inside the lambda (not maps:get per iteration)
    // - exactly 1 maps:get outside the loop (outer method body extraction)
    // - exactly 1 maps:put outside the loop (repack for outer method body)
    let src = "Actor subclass: Ctr\n  state: x = 0\n\n  run: items =>\n    total := 0\n    items do: [:item | total := total + item]\n    total\n";
    let code = codegen(src);
    // In tuple mode: 1 maps:get (outer extraction), 1 maps:put (repack).
    // In StateAcc mode: ≥2 maps:get, ≥2 maps:put (inside lambda + extract_suffix/pack).
    let get_count = code.matches("maps':'get'('__local__total'").count();
    let put_count = code.matches("maps':'put'('__local__total'").count();
    assert_eq!(
        get_count, 1,
        "do: tuple mode should have exactly 1 maps:get (outer extraction). Got:\n{code}"
    );
    assert_eq!(
        put_count, 1,
        "do: tuple mode should have exactly 1 maps:put (repack after loop). Got:\n{code}"
    );
    // BT-4116: one threaded local in a `do:` is a bare accumulator — no tuple,
    // so no `element` call either.
    assert_lacks(
        "do: with one threaded local should use a bare accumulator",
        &code,
        &["'erlang':'element'(1,"],
    );
}

#[test]
fn test_do_with_field_mutation_uses_stateacc() {
    let _pin = crate::core_erlang::tests::pin_threaded_lowering();
    // do: with field mutation must still use maps:put (no tuple acc — state effects present).
    let src = "Actor subclass: Ctr\n  state: sum = 0\n\n  run: items =>\n    items do: [:item | self.sum := self.sum + item]\n";
    let code = codegen(src);
    assert_has(
        "do: with field mutation must still use maps:put for field",
        &code,
        &["maps':'put'('sum'"],
    );
}

#[test]
fn test_inject_literal_initial_elides_acc_maybe_await() {
    // Binary op codegen no longer emits maybe_await on any operand, so
    // maybe_await is never emitted on the fold accumulator.
    let src = "Actor subclass: Ctr\n  state: x = 0\n\n  run: items =>\n    count := 0\n    items inject: 0 into: [:acc :item | count := count + 1. acc + item]\n";
    let code = codegen(src);
    assert_lacks(
        "BT-1321: maybe_await should not appear on the fold accumulator",
        &code,
        &["'maybe_await'(Acc)"],
    );
}

#[test]
fn test_inject_sync_var_initial_elides_acc_maybe_await() {
    // Binary op codegen no longer emits maybe_await on any operand, so
    // maybe_await is never emitted on the fold accumulator.
    let src = "Actor subclass: Ctr\n  state: x = 0\n\n  run: items start: start =>\n    count := 0\n    items inject: start into: [:acc :item | count := count + 1. acc + item]\n";
    let code = codegen(src);
    assert_lacks(
        "BT-1321: maybe_await should not appear on the fold accumulator",
        &code,
        &["'maybe_await'(Acc)"],
    );
}

#[test]
fn test_inject_non_literal_initial_no_maybe_await() {
    // Binary op codegen no longer emits maybe_await on any operand (ADR-0043).
    // Even when the initial accumulator is a non-literal field read, the generated
    // binary op for `acc + item` must not wrap either operand with maybe_await.
    let src = "Actor subclass: Ctr\n  state: x = 0\n  state: initial = 0\n\n  run: items =>\n    count := 0\n    items inject: self.initial into: [:acc :item | count := count + 1. acc + item]\n";
    let code = codegen(src);
    assert_lacks(
        "BT-1321: binary op should not wrap acc with maybe_await",
        &code,
        &["'maybe_await'(Acc)"],
    );
    assert_lacks(
        "BT-1321: binary op should not wrap item with maybe_await",
        &code,
        &["'maybe_await'(Item)"],
    );
}

#[test]
fn test_inject_non_literal_initial_no_maybe_await_map_acc() {
    // Binary op codegen no longer emits maybe_await (ADR-0043), even on the
    // map-accumulator path when the initial is a non-literal field read.
    let src = "Actor subclass: Ctr\n  state: count = 0\n  state: initial = 0\n\n  run: items =>\n    items inject: self.initial into: [:acc :item | self.count := self.count + 1. acc + item]\n";
    let code = codegen(src);
    assert_lacks(
        "BT-1321: binary op should not wrap acc with maybe_await (map-acc path)",
        &code,
        &["'maybe_await'(Acc)"],
    );
    assert_lacks(
        "BT-1321: binary op should not wrap item with maybe_await (map-acc path)",
        &code,
        &["'maybe_await'(Item)"],
    );
}

#[test]
fn test_inject_nested_scope_no_maybe_await() {
    // Binary op codegen no longer emits maybe_await on any operand (ADR-0043).
    // Verifies that neither the outer nor the inner fold's accumulator is wrapped.
    let src = concat!(
        "Actor subclass: Ctr\n",
        "  state: initial = 0\n\n",
        "  run: outerList with: innerList =>\n",
        "    sharedCount := 0\n",
        "    outerList inject: 0 into: [:acc :x |\n",
        "      sharedCount := sharedCount + 1.\n",
        "      innerList inject: self.initial into: [:acc :y |\n",
        "        sharedCount := sharedCount + y.\n",
        "        acc + y]]\n",
    );
    let code = codegen(src);
    assert_lacks(
        "BT-1321: no fold accumulator should be wrapped with maybe_await",
        &code,
        &["'maybe_await'(Acc)"],
    );
}

#[test]
fn test_collect_with_mutation_has_list_like_result() {
    let _pin = crate::core_erlang::tests::pin_threaded_lowering();
    // collect: with mutations reconstructs the result to match the
    // receiver via beamtalk_collection:from_list_like/2 (String → binary, Array → Array,
    // list → list), mirroring the pure collect: path.
    let src = "Actor subclass: Ctr\n  state: n = 0\n\n  run: items =>\n    items collect: [:x | self.n := self.n + 1. x]\n";
    let code = codegen(src);
    assert_has(
        "BT-2342: collect: with mutations should reconstruct the result via from_list_like",
        &code,
        &["'beamtalk_collection':'from_list_like'("],
    );
}

#[test]
fn test_select_with_mutation_has_list_like_result() {
    let _pin = crate::core_erlang::tests::pin_threaded_lowering();
    // select: with mutations reconstructs the result to match the
    // receiver via beamtalk_collection:from_list_like/2.
    let src = "Actor subclass: Ctr\n  state: n = 0\n\n  run: items =>\n    items select: [:x | self.n := self.n + 1. x > 0]\n";
    let code = codegen(src);
    assert_has(
        "BT-2342: select: with mutations should reconstruct the result via from_list_like",
        &code,
        &["'beamtalk_collection':'from_list_like'("],
    );
}

/// BT-3779: a `^` (or any exception) out of the comparator must not skip
/// erasing the per-call process-dictionary key — `lists:sort` runs inside a
/// `try` whose catch arm erases the key and re-raises unchanged.
#[test]
fn test_sort_with_mutation_erases_key_on_every_exit() {
    // BT-5980: pins the threaded fold's machinery; a field write in an actor's
    // list-op block is in place in cell mode.
    let _pin = crate::core_erlang::tests::pin_threaded_lowering();
    let src = "Actor subclass: Ctr\n  state: n = 0\n\n  run: items =>\n    items sort: [:a :b | a > 2 ifTrue: [^0]. self.n := self.n + 1. a < b]\n";
    let code = codegen(src);
    let sort_at = code
        .find("'lists':'sort'(")
        .expect("sort: with mutation should use lists:sort");
    let before = &code[..sort_at];
    assert!(
        before.trim_end().ends_with("try call"),
        "lists:sort must be the body of a try. Got:\n{code}"
    );
    let after = &code[sort_at..];
    let catch_at = after
        .find(" catch <")
        .expect("lists:sort try must have a catch arm");
    let catch_arm = &after[catch_at..];
    let erase_at = catch_arm
        .find("call 'erlang':'erase'(")
        .expect("catch arm must erase the per-call key");
    let raise_at = catch_arm
        .find("primop 'raw_raise'(")
        .expect("catch arm must re-raise via raw_raise");
    assert!(
        erase_at < raise_at,
        "key must be erased before re-raising. Got:\n{code}"
    );
    assert!(
        catch_arm[raise_at..].contains("call 'erlang':'erase'("),
        "normal path must also erase the key. Got:\n{code}"
    );
}

// ── Search ops: anySatisfy:, allSatisfy:, detect:, detect:ifNone: ──────

#[test]
fn test_detect_if_none_pure_dispatches_to_runtime() {
    // Pure detect:ifNone: (no mutations) dispatches to runtime via
    // beamtalk_message_dispatch:send with the predicate and ifNone
    // block as arguments.
    let src = "Actor subclass: Srv\n  state: x = 0\n\n  run: items =>\n    items detect: [:item | item > 0] ifNone: [42]\n";
    let code = codegen(src);
    assert_has(
        "Pure detect:ifNone: should dispatch with selector 'detect:ifNone:'",
        &code,
        &["'detect:ifNone:'"],
    );
    assert_has(
        "Pure detect:ifNone: should use beamtalk_message_dispatch:send",
        &code,
        &["'beamtalk_message_dispatch':'send'"],
    );
    assert_lacks(
        "Pure detect:ifNone: should NOT use lists:foldl",
        &code,
        &["'lists':'foldl'"],
    );
}

/// BT-4679: the former `test_{any_satisfy,all_satisfy,detect,detect_if_none}_with_field_mutation_threads_state`
/// quartet. A search op whose block mutates a field must thread the actor state, so it
/// uses `lists:foldl` (never the short-circuiting `lists:any`/`lists:all`) with an
/// accumulator that decides when the block is skipped (BT-3805).
#[test]
fn test_search_op_with_field_mutation_threads_state_table() {
    let _pin = crate::core_erlang::tests::pin_threaded_lowering();
    // (label, sent expression, must contain, must not contain)
    let cases: [(&str, &str, &[&str], &[&str]); 4] = [
        (
            // Bool accumulator starting false; the fold lambda skips the block once a
            // match decided the answer.
            "anySatisfy:",
            "items anySatisfy: [:item | self.count := self.count + 1. item > 0]",
            &[
                "'lists':'foldl'",
                "maps':'put'('count'",
                "case BoolAcc of <'true'> when 'true' ->",
            ],
            &["'lists':'any'"],
        ),
        (
            // Bool accumulator starting true (all-satisfy assumption, set to false on
            // first failure).
            "allSatisfy:",
            "items allSatisfy: [:item | self.count := self.count + 1. item > 0]",
            &[
                "'lists':'foldl'",
                "maps':'put'('count'",
                "case BoolAcc of <'false'> when 'true' ->",
            ],
            &["'lists':'all'"],
        ),
        (
            // {FoundItem, FoundFlag, State...} accumulator; the lambda skips the block
            // once FoundFlag is true.
            "detect:",
            "items detect: [:item | self.count := self.count + 1. item > 0]",
            &[
                "'lists':'foldl'",
                "FoundFlag",
                "maps':'put'('count'",
                "case FoundFlag of <'true'> when 'true' ->",
            ],
            &[],
        ),
        (
            // foldl + FoundFlag distinguishes "found nil" from "nothing matched", then
            // the ifNone block is evaluated when unmatched.
            "detect:ifNone:",
            "items detect: [:item | self.count := self.count + 1. item > 0] ifNone: [42]",
            &["'lists':'foldl'", "FoundFlag", "maps':'put'('count'"],
            &[],
        ),
    ];
    for (label, expr, has, lacks) in cases {
        let src =
            format!("Actor subclass: Ctr\n  state: count = 0\n\n  run: items =>\n    {expr}\n");
        let code = codegen(&src);
        assert_has(label, &code, has);
        assert_lacks(label, &code, lacks);
    }
}

/// BT-4679: the former `test_{any_satisfy,detect,all_satisfy,detect_if_none}_with_local_mutation_uses_tuple_acc`
/// quartet. A search op whose block mutates only a local uses the tuple-accumulator path
/// (`{BoolAcc, Var1, ...}` or `{FoundItem, FoundFlag, Var1, ...}`): locals are unpacked
/// via `element(N, AccSt)` inside the lambda, not via `maps:get`. The fold packs the final
/// `count` into the `StateAcc` map at exit so the outer method body can thread it back via
/// `maps:get` — the tuple accumulator is an internal-to-the-fold optimisation, not a reason
/// to drop the outer-local threading.
#[test]
fn test_search_op_with_local_mutation_uses_tuple_acc_table() {
    // (label, sent expression, position of `count` in the accumulator tuple, extra needles)
    // `count` is the first threaded local: position 2 after BoolAcc (position 1), or
    // position 3 after FoundItem=1, FoundFlag=2.
    let cases: [(&str, &str, usize, &[&str]); 4] = [
        (
            "anySatisfy:",
            "items anySatisfy: [:item | count := count + 1. item > 0]",
            2,
            &[],
        ),
        (
            "detect:",
            "items detect: [:item | count := count + 1. item > 0]",
            3,
            &["FoundFlag"],
        ),
        (
            "allSatisfy:",
            "items allSatisfy: [:item | count := count + 1. item > 0]",
            2,
            &[],
        ),
        (
            "detect:ifNone:",
            "items detect: [:item | count := count + 1. item > 0] ifNone: [42]",
            3,
            &["FoundFlag"],
        ),
    ];
    for (label, expr, position, extra) in cases {
        let src = format!(
            "Actor subclass: Ctr\n  state: x = 0\n\n  run: items =>\n    count := 0\n    {expr}\n    count\n"
        );
        let code = codegen(&src);
        assert_has(
            label,
            &code,
            &[
                &format!("let Count@ = call 'erlang':'element'({position}, "),
                "maps':'put'('__local__count'",
                "maps':'get'('__local__count'",
            ],
        );
        assert_has(label, &code, extra);
    }
}

// ── list ops nested inside a direct-params loop ────────────────
// Each test nests a list op with a local-var mutation inside a to:do: loop that
// has its own local-var mutation. The outer loop threads its locals as direct
// parameters, and the nested list op is a local-threading producer in that
// loop frame (ADR 0131): its construct tuple is unpacked by the frame.

/// BT-4679: the former `test_{any_satisfy,all_satisfy,detect,detect_if_none}_nested_in_direct_params_loop`
/// quartet. A search op with a local mutation nested inside a direct-params loop is a
/// local-threading producer in the loop frame (ADR 0131): the outer loop is a `letrec`, the
/// inner op takes the mutation-threading `lists:foldl` path (never the pure fast path), and
/// the direct-params outer loop rebuilds `StateAcc` exactly once at exit (`ExitSA`).
#[test]
fn test_search_op_nested_in_direct_params_loop_table() {
    // (label, sent expression, extra must-contain, must-not-contain)
    let cases: [(&str, &str, &[&str], &[&str]); 4] = [
        (
            "anySatisfy:",
            "items anySatisfy: [:item | seen := seen + 1. item > 0]",
            &[],
            &["'lists':'any'"],
        ),
        (
            "allSatisfy:",
            "items allSatisfy: [:item | seen := seen + 1. item > 0]",
            &[],
            &["'lists':'all'"],
        ),
        (
            "detect:",
            "items detect: [:item | seen := seen + 1. item > 0]",
            &["FoundFlag"],
            &["'beamtalk_list':'detect'"],
        ),
        (
            "detect:ifNone:",
            "items detect: [:item | seen := seen + 1. item > 0] ifNone: [42]",
            &["FoundFlag"],
            &[],
        ),
    ];
    for (label, expr, has, lacks) in cases {
        let src = format!(
            "Actor subclass: Ctr\n  state: x = 0\n\n  run: items =>\n    count := 0\n    seen := 0\n    1 to: 3 do: [:i |\n      count := count + 1\n      {expr}\n    ]\n    count\n"
        );
        let code = codegen(&src);
        assert_has(label, &code, &["letrec", "'lists':'foldl'", "ExitSA"]);
        assert_has(label, &code, has);
        assert_lacks(label, &code, lacks);
    }
}

// ── transform ops: pure and mutating tables ────────────────────

/// BT-4806: the former `test_{collect,inject,filter,count,flat_map,take_while,drop_while,partition,group_by,list_reject}_with_local_mutation_uses_tuple_acc`
/// group (the `do:` sibling asserts exact `maps:get`/`maps:put` counts, so it stays its own
/// test). A list op whose block mutates only a local variable takes the tuple-accumulator
/// path: the local is unpacked via `element(N, AccSt)` inside the lambda rather than
/// `maps:get`. `N` is one past the op's own accumulator slots (`AccList`, `StillTaking`,
/// `MatchList`, ...). Rows that answer the local afterwards also assert it is repacked into
/// `StateAcc` at fold exit (`maps:put('__local__…')`).
#[test]
#[allow(clippy::too_many_lines, clippy::type_complexity)] // a data table: one entry per former test
fn test_transform_op_with_local_mutation_uses_tuple_acc_table() {
    let _pin = crate::core_erlang::tests::pin_threaded_lowering();
    // (label, mutated local, sent expression, whether the method answers the local afterwards,
    //  must contain, must not contain)
    let cases: [(&str, &str, &str, bool, &[&str], &[&str]); 10] = [
        (
            "collect:",
            "count",
            "items collect: [:item | count := count + 1. item * 2]",
            false,
            // AccList at element(1); first threaded local at element(2).
            &["'erlang':'element'(2,"],
            &["maps':'get'('__local__count'"],
        ),
        (
            "inject:into:",
            "count",
            "items inject: 0 into: [:acc :item | count := count + 1. acc + item]",
            false,
            &["'erlang':'element'(2,"],
            &["maps':'get'('__local__count'"],
        ),
        (
            "select:",
            "count",
            "items select: [:item | count := count + 1. item > 0]",
            false,
            &["'erlang':'element'(2,"],
            &["maps':'get'('__local__count'"],
        ),
        (
            // `n` is both read inside the predicate and used after the loop, so the
            // threading plan must carry it — guarding against a future optimisation that
            // drops unreferenced locals. CountAcc is at position 1.
            "count:",
            "n",
            "items count: [:item | n := n + 1. item > 0]",
            true,
            &[
                "'lists':'foldl'",
                "let N@ = call 'erlang':'element'(2, ",
                "maps':'put'('__local__n'",
                "maps':'get'('__local__n'",
            ],
            &[],
        ),
        (
            // Result accumulator at element(1); local at element(2).
            "flatMap:",
            "n",
            "items flatMap: [:item | n := n + 1. #(item, item)]",
            true,
            &[
                "'lists':'foldl'",
                "let N@ = call 'erlang':'element'(2, ",
                "maps':'put'('__local__n'",
            ],
            &["'lists':'flatmap'"],
        ),
        (
            // {AccList, StillTaking, LocalVars...}: locals start at position 3.
            "takeWhile:",
            "n",
            "items takeWhile: [:item | n := n + 1. item < 10]",
            true,
            &[
                "'lists':'foldl'",
                "StillTaking",
                "let N@ = call 'erlang':'element'(3, ",
                "maps':'put'('__local__n'",
            ],
            &[],
        ),
        (
            // {AccList, StillDropping, LocalVars...}: locals start at position 3.
            "dropWhile:",
            "n",
            "items dropWhile: [:item | n := n + 1. item < 3]",
            true,
            &[
                "'lists':'foldl'",
                "StillDropping",
                "let N@ = call 'erlang':'element'(3, ",
                "maps':'put'('__local__n'",
            ],
            &[],
        ),
        (
            // {MatchList, NoMatchList, LocalVars...}: locals start at position 3.
            "partition:",
            "n",
            "items partition: [:item | n := n + 1. item > 3]",
            true,
            &[
                "'lists':'foldl'",
                "MatchList",
                "let N@ = call 'erlang':'element'(3, ",
                "maps':'put'('__local__n'",
            ],
            &[],
        ),
        (
            // {GroupMap, LocalVars...}: locals start at position 2.
            "groupBy:",
            "n",
            "items groupBy: [:item | n := n + 1. item > 3]",
            true,
            &[
                "'lists':'foldl'",
                "GroupMap",
                "let N@ = call 'erlang':'element'(2, ",
                "maps':'put'('__local__n'",
            ],
            &[],
        ),
        (
            // {ResultList, Var1, ...}; negate=true wraps the predicate with erlang:not, and
            // the result is rebuilt via from_list_like (String → binary, Array → Array).
            "reject:",
            "count",
            "items reject: [:item | count := count + 1. item > 0]",
            true,
            &[
                "'lists':'foldl'",
                "let Count@ = call 'erlang':'element'(2, ",
                "maps':'put'('__local__count'",
                "call 'erlang':'not'",
                "'beamtalk_collection':'from_list_like'(",
            ],
            &[],
        ),
    ];
    for (label, local, expr, answers_local, has, lacks) in cases {
        let tail = if answers_local {
            format!("    {local}\n")
        } else {
            String::new()
        };
        let src = format!(
            "Actor subclass: Ctr\n  state: x = 0\n\n  run: items =>\n    {local} := 0\n    {expr}\n{tail}"
        );
        let code = codegen(&src);
        assert_has(label, &code, has);
        assert_lacks(label, &code, lacks);
    }
}

/// BT-4806: the former `test_{list_do,list_inject_into,take_while,drop_while,any_satisfy,all_satisfy,detect,count,flat_map,partition,group_by,list_select,list_reject,sort}_pure_generates_*`
/// group (the two `multi_stmt_first_is_pure` tests inspect statement sequencing, not
/// the op's lowering, so they stay separate). A list op whose block mutates nothing takes the
/// pure fast path: a direct `lists:*` / `beamtalk_list:*` call (an inline `lists:foldl` for
/// `inject:into:`), not the mutation-threading fold. Rows additionally pin the `is_list`
/// guard, the `beamtalk_message_dispatch:send` fallback and its selector where the former
/// test did.
#[test]
#[allow(clippy::too_many_lines, clippy::type_complexity)] // a data table: one entry per former test
fn test_transform_op_pure_generates_direct_call_table() {
    // (label, sent expression, must contain, must not contain)
    let cases: [(&str, &str, &[&str], &[&str]); 14] = [
        // `lists:foreach/2` answers `ok`; see `test_list_do_pure_answers_nil_not_foreach_ok`.
        (
            "do:",
            "items do: [:item | item]",
            &["'lists':'foreach'"],
            &[],
        ),
        (
            // Inline lists:foldl with the block body compiled directly in foldl arg order
            // (Elem, Acc) — no wrapper function, no runtime helper call.
            "inject:into:",
            "items inject: 0 into: [:acc :item | acc + item]",
            &["'lists':'foldl'"],
            &[
                "'beamtalk_collection':'inject_into'",
                "fun (Elem, Acc) -> apply",
            ],
        ),
        (
            "takeWhile:",
            "items takeWhile: [:x | x < 10]",
            &["'lists':'takewhile'"],
            &[],
        ),
        (
            "dropWhile:",
            "items dropWhile: [:x | x < 10]",
            &["'lists':'dropwhile'"],
            &[],
        ),
        (
            // The fallback goes through beamtalk_message_dispatch:send (not
            // beamtalk_primitive:send): the receiver may be a live actor, whose reply
            // envelope only beamtalk_actor:sync_send/3 knows how to unwrap.
            "anySatisfy:",
            "items anySatisfy: [:item | item > 0]",
            &[
                "'lists':'any'",
                "'erlang':'is_list'(",
                "'beamtalk_message_dispatch':'send'(",
            ],
            &["'lists':'foldl'"],
        ),
        (
            "allSatisfy:",
            "items allSatisfy: [:item | item > 0]",
            &["'lists':'all'"],
            &["'lists':'foldl'"],
        ),
        (
            "detect:",
            "items detect: [:item | item > 0]",
            &["'beamtalk_list':'detect'"],
            &["'lists':'foldl'"],
        ),
        (
            // lists:filter + erlang:length on the filtered result.
            "count:",
            "items count: [:item | item > 0]",
            &["'lists':'filter'", "'erlang':'length'"],
            &["'lists':'foldl'"],
        ),
        (
            "flatMap:",
            "items flatMap: [:item | #(item, item)]",
            &["'lists':'flatmap'", "'beamtalk_message_dispatch':'send'("],
            &["'lists':'foldl'"],
        ),
        (
            "partition:",
            "items partition: [:item | item > 0]",
            &["'beamtalk_list':'partition'"],
            &["'lists':'foldl'"],
        ),
        (
            "groupBy:",
            "items groupBy: [:item | item > 0]",
            &["'beamtalk_list':'group_by'"],
            &["'lists':'foldl'"],
        ),
        (
            // The runtime fallback uses the `select:` selector (mapped from the "filter"
            // operation by generate_simple_list_op).
            "select:",
            "items select: [:item | item > 0]",
            &["'lists':'filter'", "'select:'"],
            &["'lists':'foldl'"],
        ),
        (
            // The predicate is wrapped in `erlang:not` and the runtime fallback selector
            // is `reject:` (not `select:` or `filter`).
            "reject:",
            "items reject: [:item | item > 0]",
            &["'lists':'filter'", "call 'erlang':'not'", "'reject:'"],
            &["'lists':'foldl'"],
        ),
        (
            // lists:sort is the mutation path (process-dictionary state threading) only.
            "sort:",
            "items sort: [:a :b | a < b]",
            &[
                "'beamtalk_list':'sort_with'",
                "'erlang':'is_list'(",
                "'beamtalk_message_dispatch':'send'(",
                "'sort:'",
            ],
            &["'lists':'sort'"],
        ),
    ];
    for (label, expr, has, lacks) in cases {
        let src = format!("Actor subclass: Srv\n  state: x = 0\n\n  run: items =>\n    {expr}\n");
        let code = codegen(&src);
        assert_has(label, &code, has);
        assert_lacks(label, &code, lacks);
    }
}

/// BT-4806: the former `test_{take_while,drop_while,partition,group_by,sort}_with_mutation_compiles`
/// group. A field-mutating block routes these ops through the state-threading path:
/// `lists:foldl` carrying the op's own accumulator marker, or `lists:sort` with a fresh
/// per-invocation process-dictionary key for `sort:`.
#[test]
fn test_transform_op_with_field_mutation_compiles_table() {
    let _pin = crate::core_erlang::tests::pin_threaded_lowering();
    // (label, sent expression, must contain)
    let cases: [(&str, &str, &[&str]); 5] = [
        (
            "takeWhile:",
            "items takeWhile: [:x | self.n := self.n + 1. x < 10]",
            &["'lists':'foldl'", "StillTaking"],
        ),
        (
            "dropWhile:",
            "items dropWhile: [:x | self.n := self.n + 1. x < 10]",
            &["'lists':'foldl'", "StillDropping"],
        ),
        (
            "partition:",
            "items partition: [:x | self.n := self.n + 1. x > 0]",
            &["'lists':'foldl'", "MatchList"],
        ),
        (
            "groupBy:",
            "items groupBy: [:x | self.n := self.n + 1. x > 0]",
            &["'lists':'foldl'", "GroupMap"],
        ),
        (
            // BT-2948: a fresh per-invocation process dictionary key.
            "sort:",
            "items sort: [:a :b | self.n := self.n + 1. a < b]",
            &["'lists':'sort'", "'erlang':'make_ref'"],
        ),
    ];
    for (label, expr, has) in cases {
        let src = format!("Actor subclass: Ctr\n  state: n = 0\n\n  run: items =>\n    {expr}\n");
        let code = codegen(&src);
        assert_has(label, &code, has);
    }
}

// ── count: ───────────────────────────────────────────────────

#[test]
fn test_count_with_field_mutation_uses_foldl() {
    let _pin = crate::core_erlang::tests::pin_threaded_lowering();
    // count: with a field mutation cannot short-circuit via filter/length; it must
    // process every element for state threading, using lists:foldl with a count accumulator.
    let src = "Actor subclass: Ctr\n  state: n = 0\n\n  run: items =>\n    items count: [:item | self.n := self.n + 1. item > 0]\n";
    let code = codegen(src);
    assert_has(
        "count: with field mutation should use lists:foldl",
        &code,
        &["'lists':'foldl'"],
    );
    assert_lacks(
        "count: with field mutation should NOT use lists:filter",
        &code,
        &["'lists':'filter'"],
    );
    assert_has(
        "count: body should update 'n' field via maps:put",
        &code,
        &["maps':'put'('n'"],
    );
}

// ── flatMap: ──────────────────────────────────────────────────────────

#[test]
fn test_flat_map_with_field_mutation_uses_foldl() {
    // BT-5980: pins the threaded fold's machinery; a field write in an actor's
    // list-op block is in place in cell mode.
    let _pin = crate::core_erlang::tests::pin_threaded_lowering();
    // flatMap: with a field mutation must process every element for state threading;
    // it uses lists:foldl with a result-list accumulator instead of lists:flatmap.
    let src = "Actor subclass: Ctr\n  state: n = 0\n\n  run: items =>\n    items flatMap: [:item | self.n := self.n + 1. #(item, item)]\n";
    let code = codegen(src);
    assert_has(
        "flatMap: with field mutation should use lists:foldl",
        &code,
        &["'lists':'foldl'"],
    );
    assert_lacks(
        "flatMap: with field mutation should NOT use lists:flatmap",
        &code,
        &["'lists':'flatmap'"],
    );
    assert_has(
        "flatMap: body should update 'n' field via maps:put",
        &code,
        &["maps':'put'('n'"],
    );
}

// ── non-literal callable in simple list ops ───────────────────
//
// ADR 0133 (BT-3908) removed the ADR 0128 opaque-callable fold: a block that
// writes a captured local cannot be passed (BT-3902 makes it a compile
// error), so a non-literal callable compiles to the plain list op in every
// context, actor instance methods included.

#[test]
fn test_actor_do_non_literal_callable_emits_plain_guard_and_send() {
    // Golden: `each: items do: b => items do: b` in an actor is the plain
    // `is_list` guard, `lists:foreach` over the arity-normalized callable,
    // and the `do:` send for a non-list receiver; no State fold.
    let src = "Actor subclass: Srv\n  state: x = 0\n\n  each: items do: b =>\n    items do: b\n";
    let code = codegen(src);
    for needle in [
        "case call 'erlang':'is_list'(",
        ") of <'true'> when 'true' -> do call 'lists':'foreach'(",
        "<'false'> when 'true' -> call 'beamtalk_message_dispatch':'send'(",
        ", 'do:', [",
    ] {
        assert!(
            code.contains(needle),
            "Actor do: with a non-literal callable should emit `{needle}`. Got:\n{code}"
        );
    }
    assert_lacks(
        "Actor do: with a non-literal callable must not fold State",
        &code,
        &["'lists':'foldl'"],
    );
}

#[test]
fn test_every_list_op_callable_goes_through_the_shared_wrapper() {
    // BT-3908: every callable argument of every list op goes through the
    // shared wrapper (`non_literal_callable_doc`) at the arity the op calls
    // it with. One method sends every op, so each call site must contribute
    // its own wrapper: the number of `_Callable` bindings, and of Tier 2
    // checks per arity (`arity + 1`), must equal the number of sites.
    let sites: &[(&str, usize)] = &[
        ("items do: block", 1),
        ("items collect: block", 1),
        ("items select: block", 1),
        ("items reject: block", 1),
        ("items inject: 0 into: block", 2),
        ("items detect: block", 1),
        // Two sites: the predicate (1) and the `ifNone:` handler (0).
        ("items detect: block ifNone: block", 1),
        ("items count: block", 1),
        ("items anySatisfy: block", 1),
        ("items allSatisfy: block", 1),
        ("items flatMap: block", 1),
        ("items takeWhile: block", 1),
        ("items dropWhile: block", 1),
        ("items partition: block", 1),
        ("items groupBy: block", 1),
        ("items sort: block", 2),
    ];
    let body: Vec<String> = sites.iter().map(|(s, _)| format!("    {s}")).collect();
    let mut expected_by_arity = [0usize; 3];
    for (_, arity) in sites {
        expected_by_arity[*arity] += 1;
    }
    expected_by_arity[0] += 1; // the `ifNone:` handler
    let expected_sites: usize = expected_by_arity.iter().sum();
    for class in ["Actor", "Value"] {
        let code = codegen(&format!(
            "{class} subclass: Srv\n  state: x = 0\n\n  run: items with: block =>\n{}\n",
            body.join("\n")
        ));
        assert_eq!(
            code.matches("let _Callable").count(),
            expected_sites,
            "{class}: every callable site should bind its own wrapper. Got:\n{code}"
        );
        for (arity, expected) in expected_by_arity.iter().enumerate() {
            let tier2 = format!(", {}) of <'true'> when 'true' -> fun (", arity + 1);
            assert_eq!(
                code.matches(tier2.as_str()).count(),
                *expected,
                "{class}: {expected} site(s) should wrap a Tier 2 callable of arity {}. \
                 Got:\n{code}",
                arity + 1
            );
        }
        // Each wrapper destructures a Tier 2 reply (anything else is the
        // wrong-arity error): one reply-shape check per site.
        assert_eq!(
            code.matches("of <{_WRes").count(),
            expected_sites,
            "{class}: every wrapper should check the reply shape. Got:\n{code}"
        );
        // ADR 0137 Phase 3 (BT-4010): the actor state guard (comparing the
        // reply's map with the live `State` seed) is deleted. The wrapper
        // seeds every Tier 2 arm with a fresh empty map and drops the
        // returned map, in every context.
        assert_eq!(
            code.matches("case call 'erlang':'=:='(_WSt").count(),
            0,
            "{class}: no wrapper should guard actor state. Got:\n{code}"
        );
    }
}

#[test]
fn test_actor_non_literal_callable_uses_the_plain_list_op() {
    // Every collection message that took the ADR 0128 fold now reaches the
    // same plain lowering as in a value-type method: the BIF or runtime
    // call for the selector, and no per-element `State` fold.
    for (body, plain) in [
        ("items do: block", "'lists':'foreach'"),
        ("items collect: block", "'lists':'map'"),
        ("items select: block", "'lists':'filter'"),
        ("items inject: 0 into: block", "fun (Elem, Acc) -> apply"),
        ("items detect: block", "'beamtalk_list':'detect'"),
        ("items detect: block ifNone: [0]", "'detect:ifNone:'"),
        ("items count: block", "'erlang':'length'"),
        ("items anySatisfy: block", "'lists':'any'"),
        ("items allSatisfy: block", "'lists':'all'"),
    ] {
        for class in ["Actor", "Value"] {
            let code = codegen(&format!(
                "{class} subclass: Srv\n  state: x = 0\n\n  run: items with: block =>\n    {body}\n"
            ));
            assert!(
                code.contains(plain),
                "{class} `{body}` should use the plain lowering ({plain}). Got:\n{code}"
            );
            assert!(
                body.starts_with("items inject:") || !code.contains("'lists':'foldl'"),
                "{class} `{body}` must not fold. Got:\n{code}"
            );
            // BT-3908: every one goes through the shared arity-normalizing
            // wrapper (`non_literal_callable_doc`), so a Tier 2 callable is
            // never called at the wrong arity (raw `badarity`).
            let tier2_arity = if body.starts_with("items inject:") {
                3
            } else {
                2
            };
            assert!(
                code.contains("_Callable")
                    && code.contains(&format!(
                        ", {tier2_arity}) of <'true'> when 'true' -> fun ("
                    )),
                "{class} `{body}` should wrap a Tier 2 callable. Got:\n{code}"
            );
            if class == "Actor" {
                assert!(
                    code.contains("'stateful_block_dispatch'"),
                    "{class} `{body}` should raise the wrong-arity error. Got:\n{code}"
                );
            }
        }
    }
}

#[test]
fn test_class_method_do_non_literal_callable_does_not_fold() {
    // A class method forwarding a non-literal callable to `do:` uses the
    // plain-value wrapper, like every other context.
    let src = "Object subclass: Srv\n  class run: items with: block =>\n    items do: block\n";
    let code = codegen(src);
    assert_has(
        "Non-literal callable do: in a class method should use lists:foreach (no fold)",
        &code,
        &["'lists':'foreach'"],
    );
    assert_lacks(
        "Non-literal callable do: in a class method must NOT fold",
        &code,
        &["'lists':'foldl'"],
    );
    assert_has(
        "Non-literal callable do: should still emit is_function/2 arity check (BT-909)",
        &code,
        &["'erlang':'is_function'"],
    );
}

// ── ValueType context — list-op codegen ──────────────────────

#[test]
fn test_value_type_do_with_local_mutation_open_chain() {
    // A value-type do: with a local mutation at the method root is a
    // local-threading producer whose foldl result the method body continues
    // directly.
    let src = "Value subclass: V\n  state: dummy = 0\n\n  run =>\n    total := 0\n    #(1, 2, 3) do: [:item | total := total + item]\n    total\n";
    let code = codegen(src);
    assert_has(
        "ValueType do: with mutation should use lists:foldl",
        &code,
        &["'lists':'foldl'"],
    );
    // Open chain: no ThreadedResult wrapper variable (unlike collect: / select:).
    // The caller (method body) directly continues the chain with the next expression.
    assert_lacks(
        "ValueType do: open chain should NOT emit a ThreadedResult wrapper",
        &code,
        &["ThreadedResult"],
    );
    // BT-4116: one threaded local folds a bare accumulator — no map, no tuple.
    assert!(
        !code.contains("maps':'get'('__local__total'")
            && !code.contains("maps':'put'('__local__total'")
            && !code.contains("'erlang':'element'(1,"),
        "ValueType do: should fold a bare accumulator. Got:\n{code}"
    );
}

#[test]
fn test_value_type_collect_with_local_mutation_threaded_result_wrapper() {
    // ValueType + collect: + local mutation → generate_list_collect_with_mutations
    // (basic_ops.rs) in tuple-acc mode (BT-4116: ValueType may use it too).
    // The result is wrapped in a ThreadedResult; the outer method body unpacks
    // it via element(1, ThreadedResult).
    let src = "Value subclass: V\n  state: dummy = 0\n\n  run =>\n    count := 0\n    #(1, 2, 3) collect: [:item | count := count + 1. item * 2]\n";
    let code = codegen(src);
    assert_has(
        "ValueType collect: with mutation should use lists:foldl",
        &code,
        &["'lists':'foldl'"],
    );
    // The outer method body wraps the result via a ThreadedResult variable.
    assert_has(
        "ValueType collect: should produce a ThreadedResult wrapper",
        &code,
        &["ThreadedResult"],
    );
    // String-aware result wrapping via from_list_like.
    assert_has(
        "ValueType collect: should use from_list_like for string-aware result",
        &code,
        &["'beamtalk_collection':'from_list_like'"],
    );
}

#[test]
fn test_value_type_select_with_local_mutation_threaded_result_wrapper() {
    // ValueType + select: + local mutation → generate_list_filter_with_mutations
    // (filter_ops.rs) in tuple-acc mode (BT-4116: ValueType may use it too).
    // Like collect:, the result is wrapped in a ThreadedResult that the outer
    // method body unpacks via element(1, ThreadedResult).
    let src = "Value subclass: V\n  state: dummy = 0\n\n  run =>\n    count := 0\n    #(1, -2, 3) select: [:item | count := count + 1. item > 0]\n";
    let code = codegen(src);
    assert_has(
        "ValueType select: with mutation should use lists:foldl",
        &code,
        &["'lists':'foldl'"],
    );
    // The outer method body wraps the result via a ThreadedResult variable.
    assert_has(
        "ValueType select: should produce a ThreadedResult wrapper",
        &code,
        &["ThreadedResult"],
    );
    // String-aware result wrapping via from_list_like.
    assert_has(
        "ValueType select: should use from_list_like for string-aware result",
        &code,
        &["'beamtalk_collection':'from_list_like'"],
    );
}

#[test]
fn test_value_type_do_non_literal_callable_seeds_empty_state() {
    // ValueType + do: with non-literal callable → generate_simple_list_op (mod.rs lines 141–150).
    // In ValueType context there is no actor State var in scope, so the Tier-2 wrapper is
    // seeded with ~{}~ (empty map) rather than the current StateAcc.
    let src = "Value subclass: V\n  state: dummy = 0\n\n  run: items with: block =>\n    items do: block\n";
    let code = codegen(src);
    assert_has(
        "ValueType do: with non-literal callable should use lists:foreach",
        &code,
        &["'lists':'foreach'"],
    );
    assert_has(
        "ValueType non-literal do: should emit is_function/2 arity check (BT-909)",
        &code,
        &["'erlang':'is_function'"],
    );
    // ValueType seeds the Tier-2 wrapper with ~{}~ (no actor State in scope).
    assert_has(
        "ValueType non-literal do: should seed wrapper with ~{}~ (empty map)",
        &code,
        &["~{}~"],
    );
}

#[test]
fn test_value_type_collect_non_literal_callable_generates_map_wrapper() {
    // ValueType + collect: with a non-literal callable uses the plain-value wrapper
    // (`non_literal_callable_doc` with operation "map"), not the
    // ADR 0128 state fold — ValueType has no `State` map to thread.
    // Exercises the "map" arm of `generate_simple_list_op_footer`'s selector match
    // and the corresponding BIF dispatch, covering lines that the `do:` (foreach)
    // test does not reach.
    let src = "Value subclass: V\n  state: dummy = 0\n\n  run: items with: block =>\n    items collect: block\n";
    let code = codegen(src);
    assert_has(
        "ValueType collect: with non-literal callable should use lists:map",
        &code,
        &["'lists':'map'"],
    );
    assert_lacks(
        "ValueType collect: with non-literal callable must NOT use lists:foldl",
        &code,
        &["'lists':'foldl'"],
    );
    assert_has(
        "ValueType collect: non-literal callable should emit is_function/2 arity check",
        &code,
        &["'erlang':'is_function'"],
    );
    assert_has(
        "ValueType collect: should guard with erlang:is_list for list dispatch",
        &code,
        &["'erlang':'is_list'"],
    );
    assert_has(
        "ValueType collect: should fall back to beamtalk_message_dispatch:send for non-lists",
        &code,
        &["'beamtalk_message_dispatch':'send'("],
    );
    assert_has(
        "ValueType collect: fallback should use 'collect:' selector",
        &code,
        &["'collect:'"],
    );
}

#[test]
fn test_value_type_select_non_literal_callable_generates_filter_wrapper() {
    // ValueType + select: with a non-literal callable uses the plain-value wrapper
    // (`non_literal_callable_doc` with operation "filter"), not the
    // ADR 0128 state fold.
    // Exercises the "filter" arm of `generate_simple_list_op_footer`'s selector match,
    // covering the third distinct operation path through these two functions.
    let src = "Value subclass: V\n  state: dummy = 0\n\n  run: items with: block =>\n    items select: block\n";
    let code = codegen(src);
    assert_has(
        "ValueType select: with non-literal callable should use lists:filter",
        &code,
        &["'lists':'filter'"],
    );
    assert_lacks(
        "ValueType select: with non-literal callable must NOT use lists:foldl",
        &code,
        &["'lists':'foldl'"],
    );
    assert_has(
        "ValueType select: non-literal callable should emit is_function/2 arity check",
        &code,
        &["'erlang':'is_function'"],
    );
    assert_has(
        "ValueType select: should guard with erlang:is_list for list dispatch",
        &code,
        &["'erlang':'is_list'"],
    );
    assert_has(
        "ValueType select: should fall back to beamtalk_message_dispatch:send for non-lists",
        &code,
        &["'beamtalk_message_dispatch':'send'("],
    );
    assert_has(
        "ValueType select: fallback should use 'select:' selector",
        &code,
        &["'select:'"],
    );
}

#[test]
fn test_class_method_collect_non_literal_callable_does_not_fold() {
    // A class method forwarding a non-literal callable to `collect:` must NOT use the
    // ADR 0128 fold rewrite — class methods have no `State`/`StateAcc` parameter.
    // Mirrors `test_class_method_do_non_literal_callable_does_not_fold` for the
    // "map" operation path.
    let src = "Object subclass: Srv\n  class run: items with: block =>\n    items collect: block\n";
    let code = codegen(src);
    assert_has(
        "Non-literal callable collect: in a class method should use lists:map (no fold)",
        &code,
        &["'lists':'map'"],
    );
    assert!(
        !code.contains("'lists':'foldl'"),
        "Non-literal callable collect: in a class method must NOT fold — class methods have no \
         State/StateAcc to seed the accumulator from. Got:\n{code}"
    );
    assert_has(
        "Non-literal callable collect: should still emit is_function/2 arity check",
        &code,
        &["'erlang':'is_function'"],
    );
}

#[test]
fn test_non_literal_callable_in_expression_position_is_a_plain_value() {
    // `(items inject: 0 into: block) + 1` — with no fold there is no
    // `{Result, NewState}` tuple to hoist: the operand is the plain value.
    let src = "Actor subclass: Srv\n  state: x = 0\n\n  run: items with: block =>\n    (items inject: 0 into: block) + 1\n";
    let code = codegen(src);
    assert_has(
        "Non-literal inject:into: should use the arg-swap wrapper",
        &code,
        &["fun (Elem, Acc) -> apply"],
    );
    assert_lacks(
        "No control-flow tuple should be hoisted",
        &code,
        &["call 'erlang':'element'(1, _CF"],
    );
}

// ── reject: ───────────────────────────────────────────────────────────

#[test]
fn test_list_reject_with_field_mutation_uses_foldl() {
    let _pin = crate::core_erlang::tests::pin_threaded_lowering();
    // reject: with a field mutation cannot use the pure negating-filter path; it must
    // thread state via lists:foldl. The negate=true flag produces `call 'erlang':'not'`
    // around the predicate result in the filter condition (BodyKind::FoldlFilter{negate:true}).
    let src = "Actor subclass: Ctr\n  state: n = 0\n\n  run: items =>\n    items reject: [:item | self.n := self.n + 1. item > 0]\n";
    let code = codegen(src);
    assert_has(
        "reject: with field mutation should use lists:foldl",
        &code,
        &["'lists':'foldl'"],
    );
    // negate=true: the fold body uses erlang:not to invert the predicate in the case expression.
    assert_has(
        "reject: with field mutation should emit erlang:not for the negate=true condition",
        &code,
        &["call 'erlang':'not'"],
    );
    assert_has(
        "reject: body should update 'n' field via maps:put",
        &code,
        &["maps':'put'('n'"],
    );
}

// ── eachWithIndex: / do:separatedBy: desugar ────────────────────────
//
// When a block mutates actor state (field or local), `eachWithIndex:` and
// `do:separatedBy:` desugar into an `inject:into:` fold so the mutations are
// correctly threaded.  Non-mutating blocks fall through to the `collection.bt`
// dispatch.  The selector still appears in the generated method metadata, so
// negative assertions must target the *dispatch body*, not the whole module.
//
// Fall-through assertions below match on the literal generated variable name
// `_items1`: method parameters are registered via `fresh_var` before any body
// statement is codegen'd (see the "Register parameters BEFORE generating
// body" step in gen_server/dispatch.rs), so the collection parameter is
// always the *first* `fresh_var` call for the method and always gets the
// deterministic name `_items1` (param name + counter), regardless of how many
// statements the method body has. This is stable for these snippets but is an
// artifact of codegen's naming scheme, not a documented contract — if that
// scheme changes these assertions need to change with it.

#[test]
fn test_each_with_index_field_mutation_desugars_in_actor() {
    let _pin = crate::core_erlang::tests::pin_threaded_lowering();
    // A 2-arg block that assigns a field must desugar to lists:foldl and be
    // re-projected to the nil-with-state tuple (the actor state-thread contract).
    let src = "Actor subclass: Ctr\n  state: total = 0\n\n  run: items =>\n    items eachWithIndex: [:item :i | self.total := self.total + (item * i)]\n";
    let code = codegen(src);
    assert_has(
        "eachWithIndex: field mutation: should desugar to lists:foldl",
        &code,
        &["'lists':'foldl'"],
    );
    assert_has(
        "eachWithIndex: field mutation: should thread the 'total' field",
        &code,
        &["'maps':'put'('total'"],
    );
    assert_has(
        "eachWithIndex: field mutation: actor should re-project result to {'nil', NewState}",
        &code,
        &["{'nil', call 'erlang':'element'(2,"],
    );
}

#[test]
fn test_each_with_index_local_mutation_desugars_in_actor() {
    // A 2-arg block that assigns a local var must also desugar; the local is
    // threaded through the fold accumulator.  Locals are initialised with
    // bare assignment (no `| var |` declaration — that is not Beamtalk syntax).
    let src = "Actor subclass: Ctr\n  state: x = 0\n\n  run: items =>\n    acc := 0\n    items eachWithIndex: [:item :i | acc := acc + i]\n";
    let code = codegen(src);
    assert_has(
        "eachWithIndex: local mutation: should desugar to lists:foldl",
        &code,
        &["'lists':'foldl'"],
    );
    assert_has(
        "eachWithIndex: local mutation: should thread the 'acc' local",
        &code,
        &["'maps':'put'('__local__acc'"],
    );
    assert_has(
        "eachWithIndex: local mutation: actor should re-project to {'nil', NewState}",
        &code,
        &["{'nil', call 'erlang':'element'(2,"],
    );
}

#[test]
fn test_each_with_index_pure_block_falls_through() {
    // A block that does not mutate any state must NOT desugar; it dispatches to
    // the collection.bt method (covers the `!needs_threading` early-return).
    let src = "Actor subclass: Ctr\n  state: x = 0\n\n  run: items =>\n    items eachWithIndex: [:item :i | item + i]\n";
    let code = codegen(src);
    assert_has(
        "eachWithIndex: pure block: should fall through to a dispatch call site (not just method metadata)",
        &code,
        &["'send'(_items@4, 'eachWithIndex:', ["],
    );
    assert_lacks(
        "eachWithIndex: pure block: should NOT desugar to lists:foldl",
        &code,
        &["'lists':'foldl'"],
    );
}

#[test]
fn test_each_with_index_wrong_arity_block_falls_through() {
    // A 1-arg block (wrong arity for eachWithIndex:) must not desugar; the
    // collection.bt method will raise the correct runtime error (covers the
    // arity guard in try_generate_each_with_index). Body is a pure expression
    // (not a `self.field :=` mutation): a mutating block that falls through
    // to normal dispatch is a compile-time error.
    let src = "Actor subclass: Ctr\n  state: total = 0\n\n  run: items =>\n    items eachWithIndex: [:x | x + 1]\n";
    let code = codegen(src);
    assert_has(
        "eachWithIndex: wrong arity: should fall through to a dispatch call site (not just method metadata)",
        &code,
        &["'send'(_items@4, 'eachWithIndex:', ["],
    );
    assert_lacks(
        "eachWithIndex: wrong arity: should NOT desugar to lists:foldl",
        &code,
        &["'lists':'foldl'"],
    );
}

#[test]
fn test_each_with_index_wrong_arity_field_mutating_block_is_compile_error() {
    // the compound case the 7 sibling "falls through" tests above and
    // below deliberately avoid (they use pure bodies so they can assert on the
    // dispatch/lists:foldl shape of successful codegen). When a block that
    // falls through eachWithIndex:'s arity guard *also* mutates self.<field>,
    // it reaches generate_block's generic fallback and must now be rejected at
    // compile time — not silently produce Core Erlang erlc rejects. ADR 0137:
    // the block is an actor closure that writes the field through the cell.
    let src = "Actor subclass: Ctr\n  state: total = 0\n\n  run: items =>\n    items eachWithIndex: [:x | self.total := self.total + x]\n";
    let tokens = beamtalk_core::source_analysis::lex_with_eof(src);
    let (module, _) = beamtalk_core::source_analysis::parse(tokens);
    let result = crate::core_erlang::generate_module(
        &module,
        crate::core_erlang::CodegenOptions::new("test"),
    );
    let code = result.expect("a field-writing block compiles (ADR 0137)");
    assert_has(
        "the block writes the field through the cell",
        &code,
        &["call 'beamtalk_actor_state':'put'("],
    );
}

#[test]
fn test_each_with_index_value_type_reprojects_as_a_producer() {
    // In a Value-type method the desugar fires and, since BT-3841, the
    // enumeration is a local-threading producer: its fold is a construct tuple,
    // so it re-projects `{nil, NewState}` for the producer to unpack (the
    // `enumeration_yields_construct_tuple` branch of finalize_enumeration_fold).
    let src = "Value subclass: Accumulator\n  state: dummy = 0\n\n  run: items =>\n    acc := 0\n    items eachWithIndex: [:item :i | acc := acc + i]\n";
    let code = codegen(src);
    assert_has(
        "eachWithIndex: Value type: should still desugar to lists:foldl",
        &code,
        &["'lists':'foldl'"],
    );
    assert_has(
        "eachWithIndex: Value type: should thread 'acc' through the fold accumulator",
        &code,
        &["'maps':'put'('__local__acc'"],
    );
    assert_has(
        "eachWithIndex: Value type: should re-project for the producer (BT-3841)",
        &code,
        &["{'nil', call 'erlang':'element'(2,"],
    );
}

#[test]
fn test_do_separated_by_element_block_mutation_desugars_in_actor() {
    let _pin = crate::core_erlang::tests::pin_threaded_lowering();
    // When the element block mutates a field the call desugars to a
    // lists:foldl with the "is-first" flag as accumulator, and the actor
    // nil-with-state re-projection is emitted.
    let src = "Actor subclass: Ctr\n  state: total = 0\n\n  run: items =>\n    items do: [:x | self.total := self.total + x] separatedBy: [nil]\n";
    let code = codegen(src);
    assert_has(
        "do:separatedBy: element mutation: should desugar to lists:foldl",
        &code,
        &["'lists':'foldl'"],
    );
    assert_has(
        "do:separatedBy: element mutation: should thread the 'total' field",
        &code,
        &["'maps':'put'('total'"],
    );
    assert_has(
        "do:separatedBy: element mutation: actor should re-project to {'nil', NewState}",
        &code,
        &["{'nil', call 'erlang':'element'(2,"],
    );
}

#[test]
fn test_do_separated_by_separator_block_mutation_desugars_in_actor() {
    let _pin = crate::core_erlang::tests::pin_threaded_lowering();
    // Even when only the *separator* block mutates state the call must desugar.
    let src = "Actor subclass: Ctr\n  state: count = 0\n\n  run: items =>\n    items do: [:x | x printString] separatedBy: [self.count := self.count + 1]\n";
    let code = codegen(src);
    assert_has(
        "do:separatedBy: separator mutation: should desugar to lists:foldl",
        &code,
        &["'lists':'foldl'"],
    );
    assert_has(
        "do:separatedBy: separator mutation: should thread the 'count' field",
        &code,
        &["'maps':'put'('count'"],
    );
    assert_has(
        "do:separatedBy: separator mutation: actor should re-project to {'nil', NewState}",
        &code,
        &["{'nil', call 'erlang':'element'(2,"],
    );
}

#[test]
fn test_do_separated_by_pure_blocks_fall_through() {
    // When both blocks are pure the call must NOT desugar; it dispatches to
    // the collection.bt method (covers the both-pure early-return in
    // try_generate_do_separated_by).
    let src = "Actor subclass: Ctr\n  state: x = 0\n\n  run: items =>\n    items do: [:item | item + 1] separatedBy: [nil]\n";
    let code = codegen(src);
    assert_has(
        "do:separatedBy: pure blocks: should fall through to a dispatch call site (not just method metadata)",
        &code,
        &["'send'(_items@4, 'do:separatedBy:', ["],
    );
    assert_lacks(
        "do:separatedBy: pure blocks: should NOT desugar to lists:foldl",
        &code,
        &["'lists':'foldl'"],
    );
}

#[test]
fn test_each_with_index_degenerate_param_names_falls_through() {
    // `[:x :x | …]` — elem and index sharing a name — must not desugar; the
    // guard in try_generate_each_with_index leaves it to the normal dispatch
    // path's own diagnostics rather than building a fold with a shadowed
    // accumulator parameter. Body is a pure expression, not a `self.field :=`
    // mutation: a mutating block that falls through to normal dispatch is a
    // compile-time error (tested separately).
    let src = "Actor subclass: Ctr\n  state: total = 0\n\n  run: items =>\n    items eachWithIndex: [:x :x | x + 1]\n";
    let code = codegen(src);
    assert_has(
        "eachWithIndex: degenerate params: should fall through to a dispatch call site (not just method metadata)",
        &code,
        &["'send'(_items@4, 'eachWithIndex:', ["],
    );
    assert_lacks(
        "eachWithIndex: degenerate params: should NOT desugar to lists:foldl",
        &code,
        &["'lists':'foldl'"],
    );
}

#[test]
fn test_each_with_index_non_literal_callable_falls_through() {
    // A block *variable* (not a literal `[ … ]`) cannot be desugared — the
    // synthetic AST builders need the actual parameter names and body, so the
    // call dispatches to collection.bt as an ordinary callable send.
    //
    // Body is a pure expression, not a `self.field :=` mutation: storing a
    // self-mutating block in a local and invoking it later is now a
    // compile-time error (tested separately), so it can no longer be
    // exercised via `codegen()`'s `expect`-success helper here.
    let src = "Actor subclass: Ctr\n  state: total = 0\n\n  run: items =>\n    blk := [:item :i | item + i]\n    items eachWithIndex: blk\n";
    let code = codegen(src);
    assert_has(
        "eachWithIndex: non-literal callable: should dispatch via message send",
        &code,
        &["'send'(_items@4, 'eachWithIndex:', [Blk@]"],
    );
    assert_lacks(
        "eachWithIndex: non-literal callable: should NOT desugar to lists:foldl",
        &code,
        &["'lists':'foldl'"],
    );
}

#[test]
fn test_do_separated_by_non_literal_callable_falls_through() {
    // Same non-literal guard as above, but for the `do:separatedBy:` element
    // block argument. Body is a pure expression:
    // a stored self-mutating block invoked this way is a compile-time error.
    let src = "Actor subclass: Ctr\n  state: total = 0\n\n  run: items =>\n    blk := [:x | x + 1]\n    items do: blk separatedBy: [nil]\n";
    let code = codegen(src);
    // Bracket deliberately left open (no trailing `]`) here, unlike the
    // eachWithIndex: assertion above: do:separatedBy: passes two arguments
    // (`[Blk, fun () -> 'nil']`), so `[Blk]` alone would never match.
    assert_has(
        "do:separatedBy: non-literal callable: should dispatch via message send",
        &code,
        &["'send'(_items@4, 'do:separatedBy:', [Blk"],
    );
    assert_lacks(
        "do:separatedBy: non-literal callable: should NOT desugar to lists:foldl",
        &code,
        &["'lists':'foldl'"],
    );
}

#[test]
fn test_do_separated_by_non_literal_separator_falls_through() {
    // Symmetric with test_do_separated_by_non_literal_callable_falls_through,
    // but the *separator* block (not the element block) is the non-literal
    // variable. Both callable positions must be literal blocks for the
    // desugar to fire. Body is a pure expression:
    // a stored self-mutating block invoked this way is a compile-time error.
    let src = "Actor subclass: Ctr\n  state: total = 0\n\n  run: items =>\n    sep := [nil]\n    items do: [:x | x printString] separatedBy: sep\n";
    let code = codegen(src);
    assert_has(
        "do:separatedBy: non-literal separator: should dispatch via message send",
        &code,
        &["'send'(_items@4, 'do:separatedBy:', ["],
    );
    assert_lacks(
        "do:separatedBy: non-literal separator: should NOT desugar to lists:foldl",
        &code,
        &["'lists':'foldl'"],
    );
}

#[test]
fn test_do_separated_by_value_type_reprojects_as_a_producer() {
    // Mirrors test_each_with_index_value_type_reprojects_as_a_producer for
    // do:separatedBy: (BT-3841).
    let src = "Value subclass: Accumulator\n  state: dummy = 0\n\n  run: items =>\n    acc := 0\n    items do: [:x | x printString] separatedBy: [acc := acc + 1]\n";
    let code = codegen(src);
    assert_has(
        "do:separatedBy: Value type: should still desugar to lists:foldl",
        &code,
        &["'lists':'foldl'"],
    );
    assert_has(
        "do:separatedBy: Value type: should thread 'acc' through the fold accumulator",
        &code,
        &["'maps':'put'('__local__acc'"],
    );
    assert_has(
        "do:separatedBy: Value type: should re-project for the producer (BT-3841)",
        &code,
        &["{'nil', call 'erlang':'element'(2,"],
    );
}

#[test]
fn test_each_with_index_zero_arity_block_falls_through() {
    // A 0-arg block is wrong arity too (the guard is `!= 2`, not `== 1`), so it
    // must fall through the same as the 1-arg case covered by
    // test_each_with_index_wrong_arity_block_falls_through. Body is a pure
    // expression: a mutating block that falls through to normal dispatch
    // is a compile-time error.
    let src = "Actor subclass: Ctr\n  state: total = 0\n\n  run: items =>\n    items eachWithIndex: [1]\n";
    let code = codegen(src);
    assert_has(
        "eachWithIndex: zero-arity block: should fall through to a dispatch call site",
        &code,
        &["'send'(_items@4, 'eachWithIndex:', ["],
    );
    assert_lacks(
        "eachWithIndex: zero-arity block: should NOT desugar to lists:foldl",
        &code,
        &["'lists':'foldl'"],
    );
}

#[test]
fn test_do_separated_by_separator_with_param_falls_through() {
    // do:separatedBy:'s separator block must be 0-arg (`[…]`); a separator with
    // a parameter (`[:y | …]`) is wrong arity and must fall through, covering
    // the `!separator_block.parameters.is_empty()` guard. Body is a pure
    // expression: a mutating block that falls through to normal dispatch
    // is a compile-time error.
    let src = "Actor subclass: Ctr\n  state: total = 0\n\n  run: items =>\n    items do: [:x | x printString] separatedBy: [:y | y + 1]\n";
    let code = codegen(src);
    assert_has(
        "do:separatedBy: separator with param: should fall through to a dispatch call site",
        &code,
        &["'send'(_items@4, 'do:separatedBy:', ["],
    );
    assert_lacks(
        "do:separatedBy: separator with param: should NOT desugar to lists:foldl",
        &code,
        &["'lists':'foldl'"],
    );
}

/// BT-4679: the former `test_{select,reject,any_satisfy,all_satisfy,detect,detect_if_none,
/// do,collect}_wrong_arity_*_is_compile_error` tests. Each list op validates its block
/// arity with `validate_block_arity_exact`; a wrong-arity literal block must surface as a
/// compile-time `BlockArityError` (covering that call's `?` error-propagation branch).
#[test]
fn test_wrong_arity_block_is_compile_error_table() {
    // (label, the sent expression, where the covered `?` branch lives)
    let cases = [
        // select:/reject:/anySatisfy:/allSatisfy:/detect:/do:/collect: require a 1-arg
        // block. A 0-arg block (`[nil]`) must trigger the check.
        (
            "select: with a 0-arg block",
            "items select: [nil]",
            "filter_ops.rs:27",
        ),
        (
            "reject: with a 0-arg block",
            "items reject: [nil]",
            "filter_ops.rs:50",
        ),
        (
            "anySatisfy: with a 0-arg block",
            "items anySatisfy: [nil]",
            "search_ops.rs:61",
        ),
        (
            "allSatisfy: with a 0-arg block",
            "items allSatisfy: [nil]",
            "search_ops.rs:108",
        ),
        (
            "detect: with a 0-arg block",
            "items detect: [nil]",
            "search_ops.rs:349",
        ),
        // detect:ifNone: requires a 1-arg predicate: the first validation call.
        (
            "detect:ifNone: with a 0-arg predicate block",
            "items detect: [nil] ifNone: [42]",
            "search_ops.rs:401",
        ),
        // detect:ifNone: requires a 0-arg ifNone block: the second validation call.
        (
            "detect:ifNone: with a 1-arg ifNone block",
            "items detect: [:item | item > 0] ifNone: [:x | x]",
            "search_ops.rs:408",
        ),
        (
            "do: with a 0-arg block",
            "items do: [nil]",
            "basic_ops.rs:31",
        ),
        (
            "collect: with a 0-arg block",
            "items collect: [nil]",
            "basic_ops.rs:219",
        ),
    ];
    for (label, expr, covers) in cases {
        let src = format!("Actor subclass: Ctr\n  state: x = 0\n\n  run: items =>\n    {expr}\n");
        let tokens = beamtalk_core::source_analysis::lex_with_eof(&src);
        let (module, _) = beamtalk_core::source_analysis::parse(tokens);
        let result = crate::core_erlang::generate_module(
            &module,
            crate::core_erlang::CodegenOptions::new("test"),
        );
        assert!(
            matches!(
                result,
                Err(crate::core_erlang::CodeGenError::BlockArityError { .. })
            ),
            "[{label}] must be a compile-time BlockArityError (covers {covers}). Got: {result:?}"
        );
    }
}

#[test]
fn test_select_nested_in_direct_params_loop() {
    // A list op with a local mutation nested inside a direct-params loop is a
    // local-threading producer in the loop frame (ADR 0131).
    let src = concat!(
        "Actor subclass: Ctr\n",
        "  state: x = 0\n\n",
        "  run: items =>\n",
        "    count := 0\n",
        "    seen := 0\n",
        "    1 to: 3 do: [:i |\n",
        "      count := count + 1\n",
        "      items select: [:item | seen := seen + 1. item > 0]\n",
        "    ]\n",
        "    count\n",
    );
    let code = codegen(src);
    assert_has("Outer to:do: should generate a letrec", &code, &["letrec"]);
    assert_has(
        "select: with local mutation should use lists:foldl",
        &code,
        &["'lists':'foldl'"],
    );
    assert_lacks(
        "Mutation-threaded select: must NOT use lists:filter",
        &code,
        &["'lists':'filter'"],
    );
    // Direct-params outer loop rebuilds `StateAcc` exactly once at exit (ExitSA).
    assert_has(
        "Direct-params outer loop should rebuild StateAcc at exit",
        &code,
        &["ExitSA"],
    );
}

#[test]
fn test_reject_nested_in_direct_params_loop() {
    // A list op with a local mutation nested inside a direct-params loop is a
    // local-threading producer in the loop frame (ADR 0131).
    let src = concat!(
        "Actor subclass: Ctr\n",
        "  state: x = 0\n\n",
        "  run: items =>\n",
        "    count := 0\n",
        "    seen := 0\n",
        "    1 to: 3 do: [:i |\n",
        "      count := count + 1\n",
        "      items reject: [:item | seen := seen + 1. item > 0]\n",
        "    ]\n",
        "    count\n",
    );
    let code = codegen(src);
    assert_has("Outer to:do: should generate a letrec", &code, &["letrec"]);
    assert_has(
        "reject: with local mutation should use lists:foldl",
        &code,
        &["'lists':'foldl'"],
    );
    // negate=true: the fold body wraps the predicate with erlang:not.
    assert_has(
        "reject: (negate=true) in direct-params loop must emit erlang:not",
        &code,
        &["call 'erlang':'not'"],
    );
    // Direct-params outer loop rebuilds `StateAcc` exactly once at exit (ExitSA).
    assert_has(
        "Direct-params outer loop should rebuild StateAcc at exit",
        &code,
        &["ExitSA"],
    );
}

#[test]
fn test_do_nested_in_direct_params_loop() {
    // A list op with a local mutation nested inside a direct-params loop is a
    // local-threading producer in the loop frame (ADR 0131).
    let src = concat!(
        "Actor subclass: Ctr\n",
        "  state: x = 0\n\n",
        "  run: items =>\n",
        "    count := 0\n",
        "    seen := 0\n",
        "    1 to: 3 do: [:i |\n",
        "      count := count + 1\n",
        "      items do: [:item | seen := seen + 1]\n",
        "    ]\n",
        "    count\n",
    );
    let code = codegen(src);
    assert_has("Outer to:do: should generate a letrec", &code, &["letrec"]);
    assert_has(
        "do: with local mutation should use lists:foldl",
        &code,
        &["'lists':'foldl'"],
    );
    assert_lacks(
        "Mutation-threaded do: must NOT use lists:foreach",
        &code,
        &["'lists':'foreach'"],
    );
    // Direct-params outer loop rebuilds `StateAcc` exactly once at exit (ExitSA).
    assert_has(
        "Direct-params outer loop should rebuild StateAcc at exit",
        &code,
        &["ExitSA"],
    );
}

#[test]
fn test_do_nested_in_direct_params_loop_fed_directly_to_nlr_return() {
    // Regression: `^` fed the direct result of a mutation-threaded do: nested in
    // a direct-params loop. The thrown value must be do:'s nil, never an unbound
    // `_`.
    let src = concat!(
        "Actor subclass: Ctr3053\n",
        "  state: x = 0\n\n",
        "  run: items =>\n",
        "    count := 0\n",
        "    seen := 0\n",
        "    1 to: 3 do: [:i |\n",
        "      count := count + 1\n",
        "      ^items do: [:item | seen := seen + 1]\n",
        "    ]\n",
        "    count\n",
    );
    let code = codegen(src);
    // Isolate the NLR throw tuple itself — `", _, "` alone is too broad (it
    // also matches unrelated wildcard patterns elsewhere in the generated
    // module boilerplate).
    let nlr_throw_idx = code
        .find("call 'erlang':'throw'({'$bt_nlr'")
        .expect("expected an NLR throw call in generated code");
    // The throw call's argument list (`{'$bt_nlr', Token, Value, State})`) is
    // short — a window comfortably covers it without picking up unrelated
    // `", _, "` occurrences elsewhere in the module's boilerplate.
    let nlr_throw_window = &code[nlr_throw_idx..(nlr_throw_idx + 120).min(code.len())];
    // The critical assertion: no reference to a bare, unbound `_` variable as
    // the NLR throw tuple's Value position (element 3) — the actual bug this
    // issue fixes. A real bound variable name never renders as a lone `_`.
    assert!(
        !nlr_throw_window.contains(", _,"),
        "NLR throw tuple must not reference a bare unbound `_` as the return \
         value — the NoValue case must substitute 'nil'. Got window:\n{nlr_throw_window}\n\nFull:\n{code}"
    );
    // ADR 0131 Phase 2c (BT-3796): `do:` is a local-threading producer, so
    // the nested `do:` is lowered to its own `{nil, StateAcc}` carrier and the
    // throw's value is that carrier's element 1 (`do:` answers nil), not a
    // substituted `'nil'` for an open scope.
    assert!(
        nlr_throw_window.contains("'element'(1, _ThreadedResult"),
        "NLR throw tuple should carry the nested `do:` producer's value (element 1 of its \
         carrier). Got window:\n{nlr_throw_window}\n\nFull:\n{code}"
    );
}

#[test]
fn test_collect_nested_in_direct_params_loop() {
    // A list op with a local mutation nested inside a direct-params loop is a
    // local-threading producer in the loop frame (ADR 0131).
    let src = concat!(
        "Actor subclass: Ctr\n",
        "  state: x = 0\n\n",
        "  run: items =>\n",
        "    count := 0\n",
        "    seen := 0\n",
        "    1 to: 3 do: [:i |\n",
        "      count := count + 1\n",
        "      items collect: [:item | seen := seen + 1. item * 2]\n",
        "    ]\n",
        "    count\n",
    );
    let code = codegen(src);
    assert_has("Outer to:do: should generate a letrec", &code, &["letrec"]);
    assert_has(
        "collect: with local mutation should use lists:foldl",
        &code,
        &["'lists':'foldl'"],
    );
    assert_lacks(
        "Mutation-threaded collect: must NOT use lists:map",
        &code,
        &["'lists':'map'"],
    );
    // collect: reverses the accumulated list after foldl.
    assert_has(
        "collect: should reverse the accumulated result list",
        &code,
        &["'lists':'reverse'"],
    );
    // Direct-params outer loop rebuilds `StateAcc` exactly once at exit (ExitSA).
    assert_has(
        "Direct-params outer loop should rebuild StateAcc at exit",
        &code,
        &["ExitSA"],
    );
}

// ── transform ops nested inside a direct-params to:do: loop ─────────
// Each test nests a list op with a local-var mutation inside a to:do: loop that
// has its own local-var mutation. The outer loop threads its locals as direct
// parameters, and the nested list op is a local-threading producer in that
// loop frame (ADR 0131): its construct tuple is unpacked by the frame.

#[test]
fn test_count_nested_in_direct_params_loop() {
    // A list op with a local mutation nested inside a direct-params loop is a
    // local-threading producer in the loop frame (ADR 0131).
    let src = concat!(
        "Actor subclass: Ctr\n",
        "  state: x = 0\n\n",
        "  run: items =>\n",
        "    count := 0\n",
        "    seen := 0\n",
        "    1 to: 3 do: [:i |\n",
        "      count := count + 1\n",
        "      items count: [:item | seen := seen + 1. item > 0]\n",
        "    ]\n",
        "    count\n",
    );
    let code = codegen(src);
    assert_has("Outer to:do: should generate a letrec", &code, &["letrec"]);
    assert_has(
        "count: with local mutation should use lists:foldl",
        &code,
        &["'lists':'foldl'"],
    );
    assert_lacks(
        "Mutation-threaded count: must NOT use lists:filter",
        &code,
        &["'lists':'filter'"],
    );
    assert_has(
        "Direct-params outer loop should rebuild StateAcc at exit",
        &code,
        &["ExitSA"],
    );
}

#[test]
fn test_flat_map_nested_in_direct_params_loop() {
    // A list op with a local mutation nested inside a direct-params loop is a
    // local-threading producer in the loop frame (ADR 0131).
    let src = concat!(
        "Actor subclass: Ctr\n",
        "  state: x = 0\n\n",
        "  run: items =>\n",
        "    count := 0\n",
        "    seen := 0\n",
        "    1 to: 3 do: [:i |\n",
        "      count := count + 1\n",
        "      items flatMap: [:item | seen := seen + 1. #(item, item)]\n",
        "    ]\n",
        "    count\n",
    );
    let code = codegen(src);
    assert_has("Outer to:do: should generate a letrec", &code, &["letrec"]);
    assert_has(
        "flatMap: with local mutation should use lists:foldl",
        &code,
        &["'lists':'foldl'"],
    );
    assert_lacks(
        "Mutation-threaded flatMap: must NOT use lists:flatmap",
        &code,
        &["'lists':'flatmap'"],
    );
    assert_has(
        "flatMap: in direct-params loop should reverse the accumulated result",
        &code,
        &["'lists':'reverse'"],
    );
    assert_has(
        "flatMap: in direct-params loop should flatten via lists:append",
        &code,
        &["'lists':'append'"],
    );
    assert_has(
        "Direct-params outer loop should rebuild StateAcc at exit",
        &code,
        &["ExitSA"],
    );
}

#[test]
fn test_inject_nested_in_direct_params_loop() {
    // A list op with a local mutation nested inside a direct-params loop is a
    // local-threading producer in the loop frame (ADR 0131).
    let src = concat!(
        "Actor subclass: Ctr\n",
        "  state: x = 0\n\n",
        "  run: items =>\n",
        "    count := 0\n",
        "    seen := 0\n",
        "    1 to: 3 do: [:i |\n",
        "      count := count + 1\n",
        "      items inject: 0 into: [:acc :item | seen := seen + 1. acc + item]\n",
        "    ]\n",
        "    count\n",
    );
    let code = codegen(src);
    assert_has("Outer to:do: should generate a letrec", &code, &["letrec"]);
    assert_has(
        "inject:into: with local mutation should use lists:foldl",
        &code,
        &["'lists':'foldl'"],
    );
    assert_has(
        "Direct-params outer loop should rebuild StateAcc at exit",
        &code,
        &["ExitSA"],
    );
}

#[test]
fn test_take_while_nested_in_direct_params_loop() {
    // A list op with a local mutation nested inside a direct-params loop is a
    // local-threading producer in the loop frame (ADR 0131).
    let src = concat!(
        "Actor subclass: Ctr\n",
        "  state: x = 0\n\n",
        "  run: items =>\n",
        "    count := 0\n",
        "    seen := 0\n",
        "    1 to: 3 do: [:i |\n",
        "      count := count + 1\n",
        "      items takeWhile: [:item | seen := seen + 1. item > 0]\n",
        "    ]\n",
        "    count\n",
    );
    let code = codegen(src);
    assert_has("Outer to:do: should generate a letrec", &code, &["letrec"]);
    assert_has(
        "takeWhile: with local mutation should use lists:foldl",
        &code,
        &["'lists':'foldl'"],
    );
    assert_lacks(
        "Mutation-threaded takeWhile: must NOT use lists:takewhile",
        &code,
        &["'lists':'takewhile'"],
    );
    assert_has(
        "takeWhile: in direct-params loop should reverse the accumulated result",
        &code,
        &["'lists':'reverse'"],
    );
    assert_has(
        "Direct-params outer loop should rebuild StateAcc at exit",
        &code,
        &["ExitSA"],
    );
}

#[test]
fn test_drop_while_nested_in_direct_params_loop() {
    // A list op with a local mutation nested inside a direct-params loop is a
    // local-threading producer in the loop frame (ADR 0131).
    let src = concat!(
        "Actor subclass: Ctr\n",
        "  state: x = 0\n\n",
        "  run: items =>\n",
        "    count := 0\n",
        "    seen := 0\n",
        "    1 to: 3 do: [:i |\n",
        "      count := count + 1\n",
        "      items dropWhile: [:item | seen := seen + 1. item > 0]\n",
        "    ]\n",
        "    count\n",
    );
    let code = codegen(src);
    assert_has("Outer to:do: should generate a letrec", &code, &["letrec"]);
    assert_has(
        "dropWhile: with local mutation should use lists:foldl",
        &code,
        &["'lists':'foldl'"],
    );
    assert_lacks(
        "Mutation-threaded dropWhile: must NOT use lists:dropwhile",
        &code,
        &["'lists':'dropwhile'"],
    );
    assert_has(
        "dropWhile: in direct-params loop should reverse the accumulated result",
        &code,
        &["'lists':'reverse'"],
    );
    assert_has(
        "Direct-params outer loop should rebuild StateAcc at exit",
        &code,
        &["ExitSA"],
    );
}

#[test]
fn test_partition_nested_in_direct_params_loop() {
    // A list op with a local mutation nested inside a direct-params loop is a
    // local-threading producer in the loop frame (ADR 0131).
    let src = concat!(
        "Actor subclass: Ctr\n",
        "  state: x = 0\n\n",
        "  run: items =>\n",
        "    count := 0\n",
        "    seen := 0\n",
        "    1 to: 3 do: [:i |\n",
        "      count := count + 1\n",
        "      items partition: [:item | seen := seen + 1. item > 0]\n",
        "    ]\n",
        "    count\n",
    );
    let code = codegen(src);
    assert_has("Outer to:do: should generate a letrec", &code, &["letrec"]);
    assert_has(
        "partition: with local mutation should use lists:foldl",
        &code,
        &["'lists':'foldl'"],
    );
    assert_has(
        "partition: in direct-params loop should reverse both sublists",
        &code,
        &["'lists':'reverse'"],
    );
    assert_has(
        "Direct-params outer loop should rebuild StateAcc at exit",
        &code,
        &["ExitSA"],
    );
}

#[test]
fn test_group_by_nested_in_direct_params_loop() {
    // A list op with a local mutation nested inside a direct-params loop is a
    // local-threading producer in the loop frame (ADR 0131).
    let src = concat!(
        "Actor subclass: Ctr\n",
        "  state: x = 0\n\n",
        "  run: items =>\n",
        "    count := 0\n",
        "    seen := 0\n",
        "    1 to: 3 do: [:i |\n",
        "      count := count + 1\n",
        "      items groupBy: [:item | seen := seen + 1. item > 0]\n",
        "    ]\n",
        "    count\n",
    );
    let code = codegen(src);
    assert_has("Outer to:do: should generate a letrec", &code, &["letrec"]);
    assert_has(
        "groupBy: with local mutation should use lists:foldl",
        &code,
        &["'lists':'foldl'"],
    );
    assert_has(
        "groupBy: in direct-params loop should call reverse_group_values",
        &code,
        &["'beamtalk_list':'reverse_group_values'"],
    );
    assert_has(
        "Direct-params outer loop should rebuild StateAcc at exit",
        &code,
        &["ExitSA"],
    );
}

// ── sort: local-variable mutation via generate_list_sort_with_mutations ──────
//
// Not a direct-params-loop test (no to:do: nesting) — exercises the
// `is_local_var_assignment` branch of generate_list_sort_with_mutations directly.

#[test]
fn test_sort_with_local_mutation_uses_process_dict() {
    // sort: with a LOCAL VARIABLE mutation (not a field mutation) inside the
    // comparator block. This exercises the `is_local_var_assignment` branch in
    // generate_list_sort_with_mutations (transform_ops.rs:1998), which calls
    // lower_local_var_assignment_bind instead of generate_field_assignment_open.
    // The local var is threaded via maps:put with key '__local__n' (not bare 'n').
    //
    // the process-dict key is a fresh `erlang:make_ref/0` generated at the
    // start of each invocation (not a fixed atom), so nested/recursive mutating
    // sort: calls in the same process can't stomp each other's state.
    let src = concat!(
        "Actor subclass: Ctr\n",
        "  state: x = 0\n\n",
        "  run: items =>\n",
        "    n := 0\n",
        "    items sort: [:a :b | n := n + 1. a < b]\n",
    );
    let code = codegen(src);
    assert_has(
        "sort: with local mutation should use lists:sort",
        &code,
        &["'lists':'sort'"],
    );
    assert_has(
        "sort: should use a fresh per-invocation process dictionary key (BT-2948)",
        &code,
        &["'erlang':'make_ref'"],
    );
    assert_has(
        "sort: local var mutation should thread '__local__n' via maps:put",
        &code,
        &["'__local__n'"],
    );
}

#[test]
fn test_nested_sort_with_mutations_uses_distinct_state_keys() {
    // BT-5980: pins the threaded fold's machinery; a field write in an actor's
    // list-op block is in place in cell mode.
    let _pin = crate::core_erlang::tests::pin_threaded_lowering();
    // a mutating sort: comparator that itself performs a nested mutating
    // sort: must not have its process-dict state stomped by the inner call. Each
    // `generate_list_sort_with_mutations` invocation now binds its own fresh
    // `erlang:make_ref/0`-derived key, so the two calls never share process-dict state.
    let src = concat!(
        "Actor subclass: Ctr\n",
        "  state: n = 0\n\n",
        "  run: items =>\n",
        "    items sort: [:a :b |\n",
        "      self.n := self.n + 1.\n",
        "      #(3, 1, 2) sort: [:c :d | self.n := self.n + 1. c < d].\n",
        "      a < b]\n",
    );
    let code = codegen(src);
    let make_ref_count = code.matches("'erlang':'make_ref'").count();
    assert_eq!(
        make_ref_count, 2,
        "nested sort: with mutations should generate one fresh state key per call site (outer + inner). Got:\n{code}"
    );
}

// ── lower_local_var_assignment_bind: Tier 2 and CF-mutations paths ─────
//
// These cover the Tier 2 value-call path and the control-flow-with-mutations
// path of `lower_local_var_assignment_bind`, through the sort: comparator body.

#[test]
fn test_sort_comparator_tier2_local_assign_unpacks_tuple() {
    // `lower_local_var_assignment_bind`'s tuple-unpacking path.
    //
    // Inside `sortWith:using:`, the comparator assigns `result := transform
    // value: a` where `transform` is a block parameter of the method. The
    // assignment unpacks the call's {Result, NewState} tuple (element(1, ...)
    // for the value, element(2, ...) for the new state) and threads `result`
    // under its `__local__` key.
    let src = concat!(
        "Actor subclass: TierTwoSortLocal\n",
        "  state: x = 0\n\n",
        "  sortWith: items using: transform =>\n",
        "    result := 0.\n",
        "    items sort: [:a :b |\n",
        "      result := transform value: a.\n",
        "      result < b\n",
        "    ]\n\n",
        "  run =>\n",
        "    count := 0.\n",
        "    self sortWith: #(3 1 2) using: [:each | count := count + each. each]\n",
    );
    let code = codegen(src);
    assert!(
        code.contains("call 'erlang':'element'(1,"),
        "Tier 2 sort: local-var assign must unpack value via element(1, ...) \
         (lower_local_var_assignment_bind). Got:\n{code}"
    );
    assert!(
        code.contains("call 'erlang':'element'(2,"),
        "Tier 2 sort: local-var assign must unpack new state via element(2, ...) \
         (lower_local_var_assignment_bind). Got:\n{code}"
    );
    assert!(
        code.contains("'__local__result'"),
        "Tier 2 sort: local-var assign must thread 'result' via '__local__result' key. \
         Got:\n{code}"
    );
}

#[test]
fn test_sort_comparator_cf_mutations_local_assign_unpacks_tuple() {
    // `lower_local_var_assignment_bind`'s control-flow-with-mutations path.
    //
    // `result := (a > 0) ifTrue: [count := count + 1. 1] ifFalse: [0]`:
    //   - is_local_var_assignment → true (target is `result`)
    //   - is_tier2_value_call → false (RHS is ifTrue:ifFalse:, not a value/value: send)
    //   - control_flow_has_mutations → true:
    //       selector `ifTrue:ifFalse:` is a conditional selector;
    //       block [count := count + 1. 1] mutates captured outer local `count`
    //       → block_arg_needs_threading returns true
    // → its CF-mutations branch emits element(1, ...) / element(2, ...) to unpack the {Result, NewState}
    //   tuple returned by the inline ifTrue:ifFalse: conditional.
    let src = concat!(
        "Actor subclass: CfSortMutate\n",
        "  state: x = 0\n\n",
        "  run: items =>\n",
        "    count := 0.\n",
        "    result := 0.\n",
        "    items sort: [:a :b |\n",
        "      result := (a > 0) ifTrue: [count := count + 1. 1] ifFalse: [0].\n",
        "      result < b\n",
        "    ]\n",
    );
    let code = codegen(src);
    assert!(
        code.contains("call 'erlang':'element'(1,"),
        "CF-mutations sort: local-var assign must unpack value via element(1, ...) \
         (lower_local_var_assignment_bind). Got:\n{code}"
    );
    assert!(
        code.contains("call 'erlang':'element'(2,"),
        "CF-mutations sort: local-var assign must unpack new state via element(2, ...) \
         (lower_local_var_assignment_bind). Got:\n{code}"
    );
    assert!(
        code.contains("'__local__result'"),
        "CF-mutations sort: local-var assign must thread 'result' via '__local__result'. \
         Got:\n{code}"
    );
    assert!(
        code.contains("'__local__count'"),
        "CF-mutations sort: mutation of outer local 'count' in ifTrue: branch must be \
         threaded via '__local__count'. Got:\n{code}"
    );
}

#[test]
fn test_actor_match_in_direct_params_loop_keeps_scratch_private() {
    // ADR 0131 section 3: `match:` is a State-family producer. In an actor
    // instance method a loop body holding a `match:` that writes a local (the
    // loop threads only locals: the direct-params shape) must compile. (BT-5281
    // removed the private-scratch internal error this once guarded against: a
    // `match:` in such a frame keeps its scratch map private.)
    let src = concat!(
        "Actor subclass: MatchLoop\n",
        "  state: x = 0\n\n",
        "  run: items =>\n",
        "    count := 0\n",
        "    1 to: 3 do: [:i |\n",
        "      count := count + 1\n",
        "      i match: [1 -> [count := count + 1]; _ -> [count := count + 2]]\n",
        "    ]\n",
        "    count\n",
    );
    let code = codegen(src);
    // The loop really is direct-params (it rebuilds StateAcc once at exit).
    assert_has(
        "Outer loop should be direct-params (rebuild StateAcc at exit)",
        &code,
        &["ExitSA"],
    );
    crate::core_erlang::tests::assert_compiles_through_erlc("test", &code);
}

// ── BT-3916: receiver guard of the inlined writing fold ──────

/// Every compiler-known collection selector other than `do:` lowers a writing
/// block over `beamtalk_collection:to_list_for_threading(Recv, 'selector')`, so
/// a class's own override of that selector is refused rather than bypassed.
#[test]
fn test_writing_fold_calls_receiver_guard_with_its_selector() {
    let cases: &[(&str, &str)] = &[
        ("collect:", "items collect: [:x | n := n + 1. x]"),
        ("select:", "items select: [:x | n := n + 1. x > 0]"),
        ("reject:", "items reject: [:x | n := n + 1. x > 0]"),
        ("anySatisfy:", "items anySatisfy: [:x | n := n + 1. x > 0]"),
        ("allSatisfy:", "items allSatisfy: [:x | n := n + 1. x > 0]"),
        ("detect:", "items detect: [:x | n := n + 1. x > 0]"),
        (
            "detect:ifNone:",
            "items detect: [:x | n := n + 1. x > 0] ifNone: [nil]",
        ),
        ("count:", "items count: [:x | n := n + 1. x > 0]"),
        ("flatMap:", "items flatMap: [:x | n := n + 1. #(x)]"),
        (
            "inject:into:",
            "items inject: 0 into: [:a :x | n := n + 1. a + x]",
        ),
        ("takeWhile:", "items takeWhile: [:x | n := n + 1. x > 0]"),
        ("dropWhile:", "items dropWhile: [:x | n := n + 1. x > 0]"),
        ("partition:", "items partition: [:x | n := n + 1. x > 0]"),
        ("groupBy:", "items groupBy: [:x | n := n + 1. x]"),
        ("sort:", "items sort: [:a :b | n := n + 1. a < b]"),
        // Lowered through a synthetic `inject:into:` fold, but the guard asks
        // about the selector the user sent.
        (
            "eachWithIndex:",
            "items eachWithIndex: [:x :i | n := n + 1]",
        ),
        (
            "do:separatedBy:",
            "items do: [:x | n := n + 1] separatedBy: [n := n + 1]",
        ),
    ];
    for (selector, expr) in cases {
        let src = format!(
            "Actor subclass: Ctr\n  state: x = 0\n\n  run: items =>\n    n := 0\n    {expr}\n    n\n"
        );
        let code = codegen(&src);
        // BT-5097: `collect:`/`select:`/`reject:` hand a non-list receiver to
        // `keyed_foldl/5`, which runs the same guard for anything that is not
        // a plain `Dictionary`.
        let (guard, selector_arg) = if matches!(*selector, "collect:" | "select:" | "reject:") {
            (
                "'beamtalk_collection':'keyed_foldl'(",
                format!(", '{selector}', ["),
            )
        } else {
            (
                "'beamtalk_collection':'to_list_for_threading'(",
                format!(", '{selector}')"),
            )
        };
        assert!(
            code.contains(guard) && code.contains(&selector_arg),
            "{selector}: a writing fold must call the receiver guard with its selector. Got:\n{code}"
        );
        if matches!(*selector, "eachWithIndex:" | "do:separatedBy:") {
            assert!(
                !code.contains(", 'inject:into:')"),
                "{selector}: the guard must not name the synthetic inject:into:. Got:\n{code}"
            );
        }
        assert!(
            !code.contains("'beamtalk_collection':'to_list'("),
            "{selector}: a writing fold must not use the unguarded to_list/1. Got:\n{code}"
        );
    }
}

/// `do:` is the fold's own source, and a pure `inject:into:` keeps the plain
/// inline fold: neither goes through the guard.
#[test]
fn test_do_fold_and_pure_inject_do_not_use_receiver_guard() {
    let do_src = "Actor subclass: Ctr\n  state: x = 0\n\n  run: items =>\n    n := 0\n    items do: [:x | n := n + 1]\n    n\n";
    let code = codegen(do_src);
    assert!(
        code.contains("'beamtalk_collection':'to_list'(")
            && !code.contains("to_list_for_threading"),
        "do: with a writing block folds over to_list/1 unguarded. Got:\n{code}"
    );
    let pure_src = "Actor subclass: Ctr\n  state: x = 0\n\n  run: items =>\n    items inject: 0 into: [:a :x | a + x]\n";
    let code = codegen(pure_src);
    assert_lacks(
        "A pure inject:into: must not call the receiver guard",
        &code,
        &["to_list_for_threading"],
    );
}

// BT-4629: a closed tuple/bare `do:` whose locals nobody reads afterwards
// (the method root's last expression) answers `{'nil'}` — no per-call
// `{'nil', Map}` repack.
#[test]
fn test_closed_do_discarded_locals_skip_map_repack() {
    let src = concat!(
        "Value subclass: V\n",
        "  state: dummy = 0\n\n",
        "  run =>\n",
        "    total := 0\n",
        "    #(1, 2) do: [:v | total := total + v]\n",
    );
    let code = codegen(src);
    assert_has(
        "discarded do: should answer a bare carrier",
        &code,
        &["{'nil'} in let _ThreadedValue"],
    );
    assert_lacks(
        "discarded do: must not repack locals into a map",
        &code,
        &["'__local__total'"],
    );
}

// BT-4647: a non-last `do:` whose local is read afterwards lowers as a Rebind
// producer (`let Total = FoldResult`), not a closed-form carrier. The
// `LoopMode::discarded_fold_block` the later, discarded `do:` arms must not
// leak into it: exactly one fold (the last) answers `{'nil'}`, and the first
// still rebinds the fold result.
#[test]
fn test_discarded_fold_flag_does_not_leak_into_rebind_producer() {
    let src = concat!(
        "Value subclass: V\n",
        "  state: dummy = 0\n\n",
        "  run =>\n",
        "    total := 0\n",
        "    #(1, 2) do: [:v | total := total + v].\n",
        "    #(3) do: [:v | total := total + v]\n",
    );
    let code = codegen(src);
    assert_has(
        "the non-last do: must rebind its fold result",
        &code,
        &["let Total@ = _FoldResult@"],
    );
    assert_eq!(
        code.matches("{'nil'} in let _ThreadedValue").count(),
        1,
        "only the last (discarded) do: answers a bare carrier. Got:\n{code}"
    );
}

// BT-4647: the same non-last `do:` with the local read afterwards keeps its
// value: no bare `{'nil'}` carrier anywhere.
#[test]
fn test_rebind_tail_do_never_answers_bare_carrier() {
    let src = concat!(
        "Value subclass: V\n",
        "  state: dummy = 0\n\n",
        "  run =>\n",
        "    total := 0\n",
        "    #(1, 2) do: [:v | total := total + v].\n",
        "    total\n",
    );
    let code = codegen(src);
    assert!(
        code.contains("let Total@ = _FoldResult@") && !code.contains("{'nil'}"),
        "a do: whose local is read afterwards must rebind it. Got:\n{code}"
    );
}

// BT-4647: a value-type fold that also writes a `self` field carries the
// field family in its carrier slots, so it is never discarded to `{'nil'}`.
// `Object subclass:` (field writes are illegal on `Value subclass:`).
#[test]
fn test_closed_do_writing_self_field_keeps_carrier_slots() {
    let src = concat!(
        "Object subclass: V\n",
        "  state: n = 0\n\n",
        "  run =>\n",
        "    total := 0\n",
        "    #(1, 2) do: [:v | total := total + v. self.n := self.n + 1]\n",
    );
    let code = codegen(src);
    assert_lacks(
        "a self-field-writing fold must keep its carrier slots",
        &code,
        &["{'nil'} in let _ThreadedValue"],
    );
    assert_has(
        "the carrier must still hold the fold's slots",
        &code,
        &["{'nil', "],
    );
}

// BT-4651: which producers can arm `LoopMode::discarded_fold_block`: only a
// `ProducerTail::Discard` construct tuple, in a non-actor frame, whose fold is
// a plain `do:`/`doWithKey:` with a literal block and threads no self family
// (`CoreErlangGenerator::discarded_fold_arm`, the one arming decision in
// `lower_construct_tuple`). A `Rebind` producer is read afterwards, so arming
// it would drop its locals. No source-level shape reaches the Rebind arm
// through `lower_construct_tuple` with a closed-form `do:`, so the decision is
// pinned directly.
#[test]
fn test_discarded_fold_arm_only_for_discard_tail() {
    use crate::core_erlang::CoreErlangGenerator;
    use crate::core_erlang::threaded_expr::ProducerTail;

    let parse_first = |src: &str| {
        let (module, _) = crate::core_erlang::tests::parse_normalised(src);
        module.expressions[0].expression.clone()
    };
    let fold = parse_first("#(1, 2) do: [:v | total := total + v]");
    let not_fold = parse_first("#(1, 2) collect: [:v | v]");

    let arm = CoreErlangGenerator::discarded_fold_arm;
    assert!(arm(ProducerTail::Discard, false, true, &fold).is_some());
    assert!(
        arm(ProducerTail::Rebind, false, true, &fold).is_none(),
        "a Rebind producer is read afterwards and must never arm the flag"
    );
    assert!(arm(ProducerTail::Discard, true, true, &fold).is_none());
    assert!(arm(ProducerTail::Discard, false, false, &fold).is_none());
    assert!(arm(ProducerTail::Discard, false, true, &not_fold).is_none());
}
