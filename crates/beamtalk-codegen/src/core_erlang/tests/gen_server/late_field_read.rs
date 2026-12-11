// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! ADR 0124 §3/B3: the guarded `maps:find` read for a `late` slot, in
//! `generate_field_access`'s instance `State`/`Self` map branch (its
//! class-variable branch went with ADR 0153) — `expressions.rs`. Companion to BT-3548's
//! `test_late_state_omitted_from_init_state_literal` in
//! `class_registration.rs`, which covers the *representation* (key absence);
//! this covers the *read*.

use super::*;

/// The actor-state cell's field map, as a cell-mode method body reads it inline
/// (ADR 0156): `element(2, get('$bt_actor_state'))`.
const CELL: &str = "call 'erlang':'element'(2, call 'erlang':'get'('$bt_actor_state'))";

/// Renders `text` exactly as [`beamtalk_cerl_doc::leaf::binary_lit`] would
/// inline it into generated Core Erlang (`#{#<byte>(8,1,...),...}#`) — error
/// hints are UTF-8 byte-segment binaries, not literal source text, so a
/// hint-text assertion must compare against this encoded form rather than
/// the human-readable string.
fn hint_binary(text: &str) -> String {
    beamtalk_cerl_doc::leaf::binary_lit(text).to_pretty_string()
}

/// Instance branch: `self.proc` on a `late` field must compile to the
/// presence-only two-arm `maps:find` guard, not a bare `maps:get`, and the
/// result must be real erlc-valid Core Erlang.
#[test]
fn late_instance_field_read_emits_guarded_maps_find_and_compiles() {
    let src = concat!(
        "typed Actor subclass: CodexClient\n",
        "  late state: proc :: Subprocess\n",
        "  state: id :: Integer = 0\n\n",
        "  sendLine: line => self.proc\n",
    );
    let code = codegen_named(src, "codex_client");

    assert!(
        code.contains(&format!("case call 'maps':'find'('proc', {CELL}) of")),
        "a `late` instance field read must guard with maps:find, not maps:get. Got:\n{code}"
    );
    // BT-4061: presence — not value — is assignment (ADR 0124 §2, as
    // amended). There is no `{ok, 'nil'}` arm: a present key holding `nil`
    // answers through the plain `{ok, V}` arm, exactly as `hasField:`
    // reports it assigned.
    assert!(
        !code.contains("<{'ok', 'nil'}> when 'true' ->"),
        "the guard must NOT have an {{ok, nil}} arm — a nil-valued present key answers nil. Got:\n{code}"
    );
    assert!(
        code.contains("<'error'> when 'true' ->"),
        "the guard must have an absent-key ('error') arm. Got:\n{code}"
    );
    assert!(
        code.contains("'uninitialized_state_error'"),
        "the absent-key arm must construct an uninitialized_state_error. Got:\n{code}"
    );
    let expected_hint = hint_binary(
        "CodexClient field 'proc' (:: Subprocess) is declared `late` and has not been assigned yet",
    );
    assert!(
        code.contains(&expected_hint),
        "the hint must name the class, field, and declared type per the ADR's documented text. Got:\n{code}"
    );
    // Bare maps:get on 'proc' must never appear — every read is guarded.
    assert!(
        !code.contains("call 'maps':'get'('proc'"),
        "a `late` field must never fall through to a bare maps:get. Got:\n{code}"
    );

    assert_compiles_through_erlc("codex_client", &code);
}

/// An eager field alongside a `late` one must stay an unguarded `maps:get`
/// — the guard is opt-in per slot, not a blanket change to field access.
#[test]
fn eager_instance_field_read_stays_bare_maps_get_alongside_late_sibling() {
    let src = concat!(
        "typed Actor subclass: CodexClient\n",
        "  late state: proc :: Subprocess\n",
        "  state: id :: Integer = 0\n\n",
        "  getId => self.id\n",
    );
    let code = codegen_named(src, "codex_client");

    assert!(
        code.contains(&format!("call 'maps':'get'('id', {CELL})")),
        "an eager field's read must stay a bare maps:get. Got:\n{code}"
    );
}

/// Cross-file inheritance: a `late` instance field declared on a
/// compiled-elsewhere ancestor (`ClassInfo` metadata only, no AST) must
/// still be guarded when read in the subclass's own method — the flattened
/// `ClassHierarchy::state_field_kind` walk (BT-3547) is what
/// `generate_field_access` depends on for this, exactly like B2 depends on
/// it for the init-literal/post-initialize-check exclusion.
#[test]
fn cross_file_inherited_late_field_read_is_guarded() {
    use beamtalk_core::semantic_analysis::class_hierarchy::{ClassInfo, DeclaredType};
    use std::collections::HashMap;

    let ancestor = ClassInfo {
        state: vec![ecow::EcoString::from("proc")],
        state_types: {
            let mut m = HashMap::new();
            m.insert(
                ecow::EcoString::from("proc"),
                DeclaredType::parse("Subprocess"),
            );
            m
        },
        state_has_default: {
            let mut m = HashMap::new();
            m.insert(ecow::EcoString::from("proc"), false);
            m
        },
        state_kinds: {
            let mut m = HashMap::new();
            m.insert(
                ecow::EcoString::from("proc"),
                beamtalk_core::ast::SlotKind::Late,
            );
            m
        },
        ..ClassInfo::test("BaseActor", Some("Actor"))
    };

    let src = "BaseActor subclass: CodexClient\n  useIt => self.proc\n";
    let tokens = beamtalk_core::source_analysis::lex_with_eof(src);
    let (module, _) = beamtalk_core::source_analysis::parse(tokens);
    let result = generate_module(
        &module,
        CodegenOptions::new("bt@codex_client").with_class_hierarchy(vec![ancestor]),
    );
    let code = result.unwrap_or_else(|e| panic!("codegen should succeed. Got: {e:?}"));

    assert!(
        code.contains(&format!("case call 'maps':'find'('proc', {CELL}) of")),
        "a `late` field inherited from a cross-file ancestor must still be guarded in the subclass. Got:\n{code}"
    );
}

/// ADR 0124 §4b: a `late` field read inside a `whileTrue:` loop body must
/// stay a guarded `maps:find` inside the loop body — never be hoisted ahead
/// of the loop, which would turn "raises when the body actually reads it"
/// into "raises even if the loop condition is false on the very first check
/// and the body never runs at all". In cell mode (ADR 0156) every read is an
/// inline cell read at the point of use, so nothing is hoisted.
#[test]
fn late_field_read_inside_while_loop_is_not_hoisted_and_compiles() {
    let src = concat!(
        "typed Actor subclass: CodexClient\n",
        "  late state: proc :: Subprocess\n",
        "  state: n :: Integer = 0\n\n",
        "  pump: limit :: Integer =>\n",
        "    i := 0\n",
        "    [i =:= 0] whileTrue: [\n",
        "      p := self.proc\n",
        "      self.n := self.n + 1\n",
        "      i := limit\n",
        "    ]\n",
        "    nil\n",
    );
    let code = codegen_named(src, "codex_client");

    // The `late` field is never read with a bare maps:get, ahead of the loop or in it.
    assert!(
        !code.contains("call 'maps':'get'('proc'"),
        "a `late` field must never be read with a bare maps:get. Got:\n{code}"
    );
    // The guarded read stays in the method, against the cell.
    assert!(
        code.contains(&format!("case call 'maps':'find'('proc', {CELL}) of")),
        "the `late` field read inside the loop body must still be the guarded maps:find form. Got:\n{code}"
    );

    assert_compiles_through_erlc("codex_client", &code);
}

/// A `late` field read inside a `whileTrue:` body whose condition is false
/// from the very first check — the body never runs, so the guarded read
/// inside it never executes and must not raise. Driven by a parameter
/// rather than a mutated local counter: a plain (non-hybrid, non-
/// direct-params) `whileTrue:` loop that threads a mutated local alongside
/// *any* field read — eager or `late` — hits a separate, pre-existing
/// codegen gap (`current_state_var()` names a `StateAcc` the loop's `letrec`
/// fun never actually receives as a parameter when the loop carries no
/// field mutation) unrelated to this ADR; tracked as a follow-up, not part
/// of B3. A boolean parameter used directly as the condition needs no
/// per-iteration local threading at all, so it sidesteps that gap and still
/// exercises exactly what B3 requires: the guard costs nothing when the
/// loop body it lives in never runs.
#[test]
fn late_field_read_inside_while_loop_that_never_runs_compiles() {
    let src = concat!(
        "typed Actor subclass: CodexClient\n",
        "  late state: proc :: Integer\n\n",
        "  pump: shouldRun :: Boolean -> Nil =>\n",
        "    [shouldRun] whileTrue: [\n",
        "      self.proc\n",
        "    ]\n",
        "    nil\n",
    );
    let code = codegen_named(src, "codex_client");
    assert!(
        code.contains("case call 'maps':'find'('proc', "),
        "the `late` field read inside the loop body must be the guarded maps:find form. Got:\n{code}"
    );
    assert_compiles_through_erlc("codex_client", &code);
}

/// ADR 0124 §4e/B3: a `late` field that is *mutated* inside a
/// `whileTrue:` body must never select Hybrid mode at all
/// (`select_hybrid_params`, `plan.rs`) — unlike a `late` read, which is
/// individually skipped by `pre_extract_hybrid_fields`'s `readonly_params`
/// filter, a mutated field has no such per-field skip in `mutated_params`
/// (it must stay a plain fun param for the `hybrid_mutated_fields`
/// rebind-on-write path), so pre-extracting it would still `badkey`-crash
/// on the loop's very first pre-extraction, before the loop's condition is
/// even tested once. The whole loop must instead fall back to the ordinary
/// `StateAcc` convention, where the `late` field's read and write both go
/// through the guarded per-iteration path.
#[test]
fn late_field_mutated_inside_while_loop_does_not_select_hybrid_and_compiles() {
    let src = concat!(
        "typed Actor subclass: CodexClient\n",
        "  late state: total :: Integer\n\n",
        "  pump: limit =>\n",
        "    i := 0\n",
        "    [i < limit] whileTrue: [\n",
        "      self.total := i\n",
        "      i := i + 1\n",
        "    ]\n",
        "    nil\n",
    );
    let code = codegen_named(src, "codex_client");

    // A `late` mutated field must never be pre-extracted with a bare
    // maps:get ahead of the loop (Hybrid mode's pre-extraction preamble).
    assert!(
        !code.contains("call 'maps':'get'('total', "),
        "a `late` mutated field must never be pre-extracted with a bare maps:get. Got:\n{code}"
    );
    // The write must go through the guarded per-iteration maps:put path,
    // not the Hybrid fun-param rebind.
    assert!(
        code.contains("call 'maps':'put'('total', "),
        "the `late` field's write must fall back to the ordinary guarded maps:put. Got:\n{code}"
    );

    assert_compiles_through_erlc("codex_client", &code);
}
