// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-4070: pure-conditional inline — `ifTrue:`/`ifFalse:`/
//! `ifTrue:ifFalse:`/`and:`/`or:` with literal, non-mutating blocks compile
//! to an inline `case` over the once-evaluated receiver, with a dynamic-send
//! fallback arm for non-Boolean receivers — in every context (value-type,
//! actor, class-method, REPL).

use super::*;

/// The module sliced to the pure-inline `case`: everything from its `in
/// case _CondN of` scrutinee on. Module boilerplate (`init/1`, `spawn`,
/// metadata) holds its own `case` expressions, so every marker search below
/// runs in this scope, where the first match is the conditional's own.
pub(super) fn case_scope(code: &str) -> &str {
    let marker = " in case _Cond";
    let start = code
        .find(marker)
        .unwrap_or_else(|| panic!("expected a pure-inline `in case _Cond@N of`. Got:\n{code}"));
    &code[start..]
}

/// The `_Cond@N` variable the pure-inline case scrutinizes.
pub(super) fn cond_var(scope: &str) -> &str {
    let marker = " in case ";
    let start = scope
        .find(marker)
        .unwrap_or_else(|| panic!("expected a pure-inline case scrutinee. Got:\n{scope}"))
        + marker.len();
    let rest = &scope[start..];
    let end = rest
        .find(|c: char| !(c.is_alphanumeric() || c == '_' || c == '@'))
        .unwrap_or(rest.len());
    &scope[start..start + end]
}

/// The arm body between two clause markers, whitespace-stripped (robust to
/// pretty-printer line wrapping).
pub(super) fn arm_between(scope: &str, start_marker: &str, end_marker: &str) -> String {
    let start = scope
        .find(start_marker)
        .unwrap_or_else(|| panic!("expected arm marker {start_marker:?}. Got:\n{scope}"))
        + start_marker.len();
    let rest = &scope[start..];
    let end = rest.find(end_marker).unwrap_or_else(|| {
        panic!("expected arm end {end_marker:?} after {start_marker:?}. Got:\n{scope}")
    });
    rest[..end].chars().filter(|c| !c.is_whitespace()).collect()
}

/// The emitted `case` before its `CondNoMatch` fallback arm: the two Boolean
/// arms, which must hold no dynamic send.
pub(super) fn boolean_arms(scope: &str) -> &str {
    let end = scope
        .find("CondNoMatch")
        .unwrap_or_else(|| panic!("expected a CondNoMatch fallback arm. Got:\n{scope}"));
    &scope[..end]
}

#[test]
fn if_true_pure_answers_receiver_on_false_branch() {
    // `flag ifTrue: [1]` with pure blocks: `true -> 1`, `false -> C`
    // (matching `False>>ifTrue: => self`), `_ -> send`.
    let src = "Value subclass: Probe\n  check: flag =>\n    flag ifTrue: [1]\n";
    let code = codegen_named(src, "bt@probe_if_true_pure");
    let scope = case_scope(&code);

    let cond = cond_var(scope).to_string();
    assert_eq!(
        arm_between(scope, "<'true'> when 'true' ->", "<'false'>"),
        "1",
        "true arm must inline the block body. Got:\n{code}"
    );
    assert_eq!(
        arm_between(scope, "<'false'> when 'true' ->", "<_CondNoMatch"),
        cond,
        "false arm must answer the receiver, not nil. Got:\n{code}"
    );
    assert!(
        !boolean_arms(scope).contains("beamtalk_message_dispatch':'send'"),
        "Boolean arms must hold no dynamic send. Got:\n{code}"
    );
    assert!(
        code.contains("beamtalk_message_dispatch':'send'"),
        "fallback arm must keep the dynamic send. Got:\n{code}"
    );
    assert!(
        code.contains("'ifTrue:'"),
        "fallback must send the same selector. Got:\n{code}"
    );
    assert_compiles_through_erlc("bt@probe_if_true_pure", &code);
}

#[test]
fn if_false_pure_answers_receiver_on_true_branch() {
    let src = "Value subclass: Probe\n  check: flag =>\n    flag ifFalse: [2]\n";
    let code = codegen_named(src, "bt@probe_if_false_pure");
    let scope = case_scope(&code);

    let cond = cond_var(scope).to_string();
    assert_eq!(
        arm_between(scope, "<'true'> when 'true' ->", "<'false'>"),
        cond,
        "true arm must answer the receiver, not nil. Got:\n{code}"
    );
    assert_eq!(
        arm_between(scope, "<'false'> when 'true' ->", "<_CondNoMatch"),
        "2",
        "false arm must inline the block body. Got:\n{code}"
    );
    assert!(
        !boolean_arms(scope).contains("beamtalk_message_dispatch':'send'"),
        "Boolean arms must hold no dynamic send. Got:\n{code}"
    );
    assert_compiles_through_erlc("bt@probe_if_false_pure", &code);
}

#[test]
fn if_true_if_false_pure_inlines_both_branches() {
    // The issue's repro shape: `(x =:= 1) ifTrue: [1] ifFalse: [2]`. `=:=` is a
    // bare BIF, provably Boolean (BT-5590): two arms, no dispatch clause.
    let src = "typed Value subclass: ProbeTyped\n  c: x :: Integer -> Integer =>\n    (x =:= 1) ifTrue: [1] ifFalse: [2]\n";
    let code = codegen_named(src, "bt@probe_if_true_if_false_pure");
    let scope = case_scope(&code);

    assert_eq!(
        arm_between(scope, "<'true'> when 'true' ->", "<_> when"),
        "1",
        "true arm must inline the block body. Got:\n{code}"
    );
    assert_eq!(
        arm_between(scope, "<_> when 'true' ->", "end"),
        "2",
        "false arm must inline the block body. Got:\n{code}"
    );
    assert!(
        !code.contains("CondNoMatch") && !code.contains("beamtalk_message_dispatch':'send'"),
        "a provably-Boolean condition has no dispatch clause (BT-5590). Got:\n{code}"
    );
    assert_compiles_through_erlc("bt@probe_if_true_if_false_pure", &code);
}

/// BT-4991: `ifFalse:ifTrue:` with two literal blocks lowers as
/// `ifTrue:ifFalse:` with the arms swapped: the same inline `case`, no
/// dynamic send on the Boolean arms, and — for a non-Boolean receiver — the
/// fallback sends `ifFalse:ifTrue:` with the closures in the order written.
#[test]
fn if_false_if_true_pure_inlines_like_if_true_if_false() {
    let src = "Value subclass: Probe\n  check: flag =>\n    flag ifFalse: [2] ifTrue: [1]\n";
    let code = codegen_named(src, "bt@probe_if_false_if_true_pure");
    let scope = case_scope(&code);

    assert_eq!(
        arm_between(scope, "<'true'> when 'true' ->", "<'false'>"),
        "1",
        "true arm must inline the `ifTrue:` block. Got:\n{code}"
    );
    assert_eq!(
        arm_between(scope, "<'false'> when 'true' ->", "<_CondNoMatch"),
        "2",
        "false arm must inline the `ifFalse:` block. Got:\n{code}"
    );
    assert!(
        !boolean_arms(scope).contains("beamtalk_message_dispatch':'send'"),
        "Boolean arms must hold no dynamic send. Got:\n{code}"
    );
    let compact: String = scope.chars().filter(|c| !c.is_whitespace()).collect();
    assert!(
        compact.contains("'ifFalse:ifTrue:',[fun()->2,fun()->1]"),
        "fallback must send `ifFalse:ifTrue:` with the arms as written. Got:\n{code}"
    );
    assert!(
        !compact.contains("'ifTrue:ifFalse:'"),
        "no `ifTrue:ifFalse:` send may appear. Got:\n{code}"
    );
    assert_compiles_through_erlc("bt@probe_if_false_if_true_pure", &code);
}

/// BT-4991: an `ifFalse: [^x]` guard is rewritten by `guard_returns` into a
/// synthesised `ifTrue:ifFalse:` whose arms sit in the reverse of their source
/// order. A non-Boolean receiver must still be sent `ifTrue:ifFalse:` (the
/// guard's own two-branch form), never `ifFalse:ifTrue:`: only a send written
/// `ifFalse:ifTrue:` is marked, so an unmarked send's fallback is never
/// swapped, whatever order its arms are in.
#[test]
fn guard_return_fallback_still_sends_if_true_if_false() {
    let src = "Value subclass: Probe\n  early: x =>\n    x ifFalse: [^#early]\n    #late\n";
    let code = codegen_named(src, "bt@probe_guard_return_fallback");
    let compact: String = code.chars().filter(|c| !c.is_whitespace()).collect();
    assert!(
        compact.contains("'ifTrue:ifFalse:',[fun()->'late',fun()->'early']"),
        "guard fallback must send `ifTrue:ifFalse:` with the arms as synthesised. Got:\n{code}"
    );
    assert!(
        !compact.contains("'ifFalse:ifTrue:'"),
        "a guard return must never send `ifFalse:ifTrue:`. Got:\n{code}"
    );
}

/// BT-4991: a written `ifTrue:ifFalse:` whose blocks come in the reverse of the
/// order a guard rewrite uses is also never swapped.
#[test]
fn written_if_true_if_false_fallback_is_never_swapped() {
    let src = "Value subclass: Probe\n  check: flag =>\n    flag ifTrue: [1] ifFalse: [2]\n";
    let code = codegen_named(src, "bt@probe_written_if_true_if_false");
    let compact: String = code.chars().filter(|c| !c.is_whitespace()).collect();
    assert!(
        compact.contains("'ifTrue:ifFalse:',[fun()->1,fun()->2]"),
        "Got:\n{code}"
    );
    assert!(!compact.contains("'ifFalse:ifTrue:'"), "Got:\n{code}");
}

/// BT-4991: a literal-block `ifFalse:ifTrue:` the inline lowering declines is
/// still sent as `ifFalse:ifTrue:` with the arguments in the order written —
/// a `self`/`super`/class receiver, arms that take parameters. The rewrite to
/// `ifTrue:ifFalse:` is for the inline path only: a class that defines its own
/// `ifFalse:ifTrue:` must keep being called.
#[test]
fn declined_if_false_if_true_sends_are_emitted_as_written() {
    for (name, src) in [
        (
            "self_receiver",
            "Object subclass: Tri\n  ifFalse: f ifTrue: t => #mine\n  probe => self ifFalse: [1] ifTrue: [2]\n",
        ),
        (
            "super_receiver",
            "Object subclass: Tri\n  probe => super ifFalse: [1] ifTrue: [2]\n",
        ),
        (
            "class_receiver",
            "Object subclass: Tri\n  probe => Tri ifFalse: [1] ifTrue: [2]\n",
        ),
        (
            "block_params",
            "Object subclass: Tri\n  probe: o => o ifFalse: [:x | 1] ifTrue: [:y | 2]\n",
        ),
    ] {
        let code = codegen_named(src, &format!("bt@probe_declined_{name}"));
        let compact: String = code.chars().filter(|c| !c.is_whitespace()).collect();
        assert!(
            compact.contains("ifFalse:ifTrue:"),
            "{name}: must send `ifFalse:ifTrue:`. Got:\n{code}"
        );
        assert!(
            !compact.contains("'ifTrue:ifFalse:'"),
            "{name}: must not send `ifTrue:ifFalse:`. Got:\n{code}"
        );
    }
}

/// BT-4991: a Character-typed receiver's `ifFalse:ifTrue:` the inline lowering
/// declines (here inside the fallback closure of an outer pure conditional) is
/// routed to `Character dispatch/3` under the selector as written, with the
/// arms in the order written: `character_typed` runs before the conditional
/// lowering and must not hand the canonical `ifTrue:ifFalse:` to its own
/// re-walk of the handlers or to its final dispatch.
#[test]
fn declined_character_if_false_if_true_dispatches_as_written() {
    let src = "Value subclass: Probe\n  check: x =>\n    x ifTrue: [$a ifFalse: [1] ifTrue: [2]] ifFalse: [0]\n";
    let code = codegen_named(src, "bt@probe_declined_character");
    let compact: String = code.chars().filter(|c| !c.is_whitespace()).collect();
    assert!(
        compact.contains("'bt@stdlib@character':'dispatch'('ifFalse:ifTrue:'"),
        "Character dispatch must carry `ifFalse:ifTrue:`. Got:\n{code}"
    );
    assert!(
        !compact.contains("'bt@stdlib@character':'dispatch'('ifTrue:ifFalse:'"),
        "Character dispatch must not carry `ifTrue:ifFalse:`. Got:\n{code}"
    );
}

/// BT-4991: the first message of a cascade is always a dynamic send (cascade
/// codegen never inlines a conditional), so `x ifFalse: [a] ifTrue: [b];
/// yourself` goes out as `ifFalse:ifTrue:` with the arms in the order written.
#[test]
fn cascade_if_false_if_true_is_sent_as_written() {
    let src = "Value subclass: Probe\n  check: x => x ifFalse: [1] ifTrue: [2]; yourself\n";
    let code = codegen_named(src, "bt@probe_cascade_if_false_if_true");
    let compact: String = code.chars().filter(|c| !c.is_whitespace()).collect();
    assert!(
        compact.contains("'ifFalse:ifTrue:',[fun()->1,fun()->2]"),
        "cascade must send `ifFalse:ifTrue:` with the arms as written. Got:\n{code}"
    );
    assert!(
        !compact.contains("'ifTrue:ifFalse:'"),
        "cascade must not send `ifTrue:ifFalse:`. Got:\n{code}"
    );
}

#[test]
fn and_pure_short_circuits_to_literal_false() {
    let src = "Value subclass: Probe\n  check: flag =>\n    flag and: [flag]\n";
    let code = codegen_named(src, "bt@probe_and_pure");
    let scope = case_scope(&code);

    assert_eq!(
        arm_between(scope, "<'false'> when 'true' ->", "<_CondNoMatch"),
        "'false'",
        "false arm must be the literal false (Boolean>>and:). Got:\n{code}"
    );
    assert!(
        !boolean_arms(scope).contains("beamtalk_message_dispatch':'send'"),
        "Boolean arms must hold no dynamic send. Got:\n{code}"
    );
    assert!(
        code.contains("'and:'"),
        "fallback must send the same selector. Got:\n{code}"
    );
    assert_compiles_through_erlc("bt@probe_and_pure", &code);
}

#[test]
fn or_pure_short_circuits_to_literal_true() {
    let src = "Value subclass: Probe\n  check: flag =>\n    flag or: [flag]\n";
    let code = codegen_named(src, "bt@probe_or_pure");
    let scope = case_scope(&code);

    assert_eq!(
        arm_between(scope, "<'true'> when 'true' ->", "<'false'>"),
        "'true'",
        "true arm must be the literal true (Boolean>>or:). Got:\n{code}"
    );
    assert!(
        !boolean_arms(scope).contains("beamtalk_message_dispatch':'send'"),
        "Boolean arms must hold no dynamic send. Got:\n{code}"
    );
    assert!(
        code.contains("'or:'"),
        "fallback must send the same selector. Got:\n{code}"
    );
    assert_compiles_through_erlc("bt@probe_or_pure", &code);
}

#[test]
fn pure_inline_in_actor_method() {
    // The gate sits outside the Actor/Repl/loop-body early return, so an
    // actor method with pure blocks inlines (plain value, no tuple).
    let src = "Actor subclass: Ctr\n  state: x = 0\n\n  check: flag =>\n    flag ifTrue: [42]\n";
    let code = codegen_named(src, "ctr_pure_actor");
    let scope = case_scope(&code);

    let cond = cond_var(scope).to_string();
    assert_eq!(
        arm_between(scope, "<'false'> when 'true' ->", "<_CondNoMatch"),
        cond,
        "false arm must answer the receiver, not nil. Got:\n{code}"
    );
    assert!(
        !boolean_arms(scope).contains("beamtalk_message_dispatch':'send'"),
        "Boolean arms must hold no dynamic send. Got:\n{code}"
    );
    assert_compiles_through_erlc("ctr_pure_actor", &code);
}

#[test]
fn pure_inline_in_class_method() {
    let src = concat!(
        "Object subclass: Klassed\n",
        "  class pick: flag =>\n",
        "    flag ifTrue: [1] ifFalse: [2]\n",
    );
    let code = codegen_named(src, "bt@klassed_pure");
    let scope = case_scope(&code);

    assert_eq!(
        arm_between(scope, "<'true'> when 'true' ->", "<'false'>"),
        "1",
        "true arm must inline the block body. Got:\n{code}"
    );
    assert!(
        !boolean_arms(scope).contains("beamtalk_message_dispatch':'send'"),
        "Boolean arms must hold no dynamic send. Got:\n{code}"
    );
    assert_compiles_through_erlc("bt@klassed_pure", &code);
}

#[test]
fn pure_inline_at_repl() {
    // The REPL compiles the input through the same handler chain, so a
    // pure conditional inlines there too (no bindings-tuple unpacking:
    // the gate excludes binding writes).
    use crate::core_erlang::{CodeGenContext, CoreErlangGenerator};
    let src = "flag ifTrue: [1] ifFalse: [2]\n";
    let tokens = beamtalk_core::source_analysis::lex_with_eof(src);
    let (module_ast, _diags) = beamtalk_core::source_analysis::parse(tokens);
    let mut generator = CoreErlangGenerator::new("repl_pure");
    generator.context = CodeGenContext::Repl;
    generator.set_is_repl_mode(true);
    generator.push_scope();
    generator.bind_var("__bindings__", "Bindings");
    generator.bind_var("flag", "Flag");
    let mut docs = Vec::new();
    for stmt in &module_ast.expressions {
        let (doc, _mutated) = generator
            .expression_doc_with_repl_mutation_tracking(&stmt.expression)
            .expect("repl codegen should succeed");
        docs.push(doc);
    }
    let code = docs
        .iter()
        .map(beamtalk_cerl_doc::Document::to_pretty_string)
        .collect::<Vec<_>>()
        .join("\n");

    assert!(
        code.contains("case "),
        "REPL pure conditional must inline a case. Got:\n{code}"
    );
    assert!(
        code.contains("CondNoMatch"),
        "REPL case must keep the send fallback. Got:\n{code}"
    );
}

#[test]
fn arity_1_block_keeps_runtime_dispatch() {
    // `flag ifTrue: [:x | x]` keeps today's runtime arity-error behavior:
    // no inline case, a plain dynamic send.
    let src = "Value subclass: Probe\n  check: flag =>\n    flag ifTrue: [:x | x]\n";
    let code = codegen_named(src, "bt@probe_arity_1");

    assert!(
        !code.contains("CondNoMatch"),
        "arity-1 block must not pure-inline. Got:\n{code}"
    );
    assert!(
        code.contains("beamtalk_message_dispatch':'send'"),
        "arity-1 block must keep the dynamic send. Got:\n{code}"
    );
    assert_compiles_through_erlc("bt@probe_arity_1", &code);
}

#[test]
fn parenthesized_block_inlines_like_a_literal_block() {
    // BT-4059: redundant parentheses around a send operand are transparent
    // (`ast::normalize`), so `flag ifTrue: ([1])` pure-inlines exactly like
    // `flag ifTrue: [1]`.
    let src = "Value subclass: Probe\n  check: flag =>\n    flag ifTrue: ([1])\n";
    let code = codegen_named(src, "bt@probe_paren_block");

    assert!(
        code.contains("CondNoMatch"),
        "parenthesized block must pure-inline like the bare literal. Got:\n{code}"
    );
    assert_compiles_through_erlc("bt@probe_paren_block", &code);
}

#[test]
fn block_variable_keeps_runtime_dispatch() {
    // `cond ifTrue: b` (a block held in a variable) stays dynamic.
    let src = "Value subclass: Probe\n  check: flag =>\n    b := [1].\n    flag ifTrue: b\n";
    let code = codegen_named(src, "bt@probe_block_var");

    assert!(
        !code.contains("CondNoMatch"),
        "block variable must not pure-inline. Got:\n{code}"
    );
    assert_compiles_through_erlc("bt@probe_block_var", &code);
}

#[test]
fn self_receiver_keeps_self_dispatch() {
    // `self ifTrue: [...]` keeps today's dispatch: in an actor method the
    // self-send producer claims it; in a class method the direct
    // class-side call does (a runtime send there could deadlock).
    let actor_src = "Actor subclass: Ctr\n  state: x = 0\n\n  check =>\n    self ifTrue: [1]\n";
    let actor_code = codegen_named(actor_src, "ctr_self_recv");
    assert!(
        !actor_code.contains("CondNoMatch"),
        "actor self-receiver must not pure-inline. Got:\n{actor_code}"
    );

    let class_src = concat!(
        "Object subclass: Klassed\n",
        "  class check =>\n",
        "    self ifTrue: [1]\n",
    );
    let class_code = codegen_named(class_src, "bt@klassed_self_recv");
    assert!(
        !class_code.contains("CondNoMatch"),
        "class-method self-receiver must not pure-inline. Got:\n{class_code}"
    );
    assert_compiles_through_erlc("bt@klassed_self_recv", &class_code);
}

#[test]
fn class_reference_receiver_keeps_class_dispatch() {
    let src = concat!(
        "Object subclass: Klassed\n",
        "  class check =>\n",
        "    Klassed ifTrue: [1]\n",
    );
    let code = codegen_named(src, "bt@klassed_ref_recv");
    assert!(
        !code.contains("CondNoMatch"),
        "class-reference receiver must not pure-inline. Got:\n{code}"
    );
    assert_compiles_through_erlc("bt@klassed_ref_recv", &code);
}

#[test]
fn receiver_evaluated_once() {
    // A side-effecting pure receiver (`counter next`, a non-self send in a
    // value-type method) is evaluated once and bound, not re-evaluated
    // per arm.
    let src = "Value subclass: Probe\n  check: counter =>\n    counter next ifTrue: [1]\n";
    let code = codegen_named(src, "bt@probe_recv_once");

    assert!(
        code.contains("CondNoMatch"),
        "expected a pure-inline case. Got:\n{code}"
    );
    let scope = case_scope(&code);
    let fallback = &scope[scope.find("CondNoMatch").unwrap()..];
    assert!(
        fallback.contains("beamtalk_message_dispatch':'send'"),
        "the case must be the pure-inline one (send fallback), not the mutation path. Got:\n{code}"
    );
    // Scoped to the send shape (`'next', [`): the method-xref metadata
    // also names the selector.
    assert_eq!(
        code.matches("'next', [").count(),
        1,
        "receiver send must be evaluated exactly once. Got:\n{code}"
    );
    assert_compiles_through_erlc("bt@probe_recv_once", &code);
}

#[test]
fn nonlocal_return_in_pure_branch_throws() {
    // `^` in a pure branch keeps non-local-return semantics: the method
    // installs its NLR catch (the `^` sits in a block literal, as far as
    // detection is concerned) and the inlined arm throws to it. BT-4415:
    // the `do:` closure's `^` keeps the frame; a method whose only `^`s are
    // guards compiles them as direct returns (`tests/guard_returns.rs`).
    let src = concat!(
        "Actor subclass: Ctr\n",
        "  state: x = 0\n\n",
        "  check: flag =>\n",
        "    flag ifTrue: [^42].\n",
        "    #[] do: [:e | ^e].\n",
        "    0\n",
    );
    let code = codegen_named(src, "ctr_pure_nlr");

    assert!(
        code.contains("CondNoMatch"),
        "expected a pure-inline case. Got:\n{code}"
    );
    let scope = case_scope(&code);
    let fallback = &scope[scope.find("CondNoMatch").unwrap()..];
    assert!(
        fallback.contains("beamtalk_message_dispatch':'send'"),
        "the case must be the pure-inline one (send fallback), not the mutation path. Got:\n{code}"
    );
    assert!(
        code.contains("'throw'({'$bt_nlr',"),
        "the branch's early return must throw the NLR tuple. Got:\n{code}"
    );
    assert_compiles_through_erlc("ctr_pure_nlr", &code);
}

#[test]
fn block_local_temp_does_not_leak_past_case() {
    // A temp assigned only inside a pure arm (`[w := 5. w]`, no outer `w`
    // — a write to an outer local takes the mutation path instead) is
    // bound in the arm's own scope: each arm compiles in a pushed scope,
    // as every closed-`fun` lowering does.
    let src = concat!(
        "Value subclass: Probe\n",
        "  check: flag =>\n",
        "    flag ifTrue: [w := 5. w].\n",
        "    99\n",
    );
    let code = codegen_named(src, "bt@probe_temp_scope");

    assert!(
        code.contains("CondNoMatch"),
        "expected a pure-inline case. Got:\n{code}"
    );
    let scope = case_scope(&code);
    let fallback = &scope[scope.find("CondNoMatch").unwrap()..];
    assert!(
        fallback.contains("beamtalk_message_dispatch':'send'"),
        "the case must be the pure-inline one (send fallback), not the mutation path. Got:\n{code}"
    );
    assert_compiles_through_erlc("bt@probe_temp_scope", &code);
}

#[test]
fn guarded_operator_in_actor_arm_stays_dynamic() {
    let _pin = crate::core_erlang::tests::pin_threaded_lowering();
    // In an actor instance method (where calls are bracketed), a branch
    // holding a guarded operator keeps dynamic dispatch: the arm lowers
    // in a closure frame whose `Loop(DirectParams)` kind the ADR 0137
    // bracket machinery would read as a stateless loop, tripping
    // `UnbracketedGuardedOperator` (see
    // `try_generate_pure_boolean_conditional`'s doc comment).
    // Fixture: `stdlib/test/fixtures/actor_nlr_computed.bt`.
    let src = "Actor subclass: ActorNlrComputed\n  state: x = 0\n\n  doubleIfPositive: n =>\n    n > 0 ifTrue: [^n * 2]\n    0\n";
    let code = codegen_named(src, "bt@nlrcomputed");

    assert!(
        !code.contains("CondNoMatch"),
        "guarded-operator arm must not pure-inline. Got:\n{code}"
    );
    assert!(
        code.contains("beamtalk_message_dispatch':'send'"),
        "guarded-operator arm must keep the dynamic send. Got:\n{code}"
    );
    assert_compiles_through_erlc("bt@nlrcomputed", &code);
}

#[test]
fn guarded_operator_in_actor_receiver_still_inlines() {
    // The receiver compiles in the enclosing (truthful) frame via
    // `compile_conditional_receiver`, so its operators bracket normally
    // and the gate still fires.
    let src =
        "Actor subclass: Ctr\n  state: x = 0\n\n  check: n =>\n    (n * 2) > 10 ifTrue: [1]\n";
    let code = codegen_named(src, "ctr_guarded_recv");

    let scope = case_scope(&code);
    let fallback = &scope[scope.find("CondNoMatch").unwrap()..];
    assert!(
        fallback.contains("beamtalk_message_dispatch':'send'"),
        "the case must be the pure-inline one (send fallback). Got:\n{code}"
    );
    assert_compiles_through_erlc("ctr_guarded_recv", &code);
}

#[test]
fn stateful_while_condition_tail_pure_inlines() {
    // BT-4202: a stateful while-condition tail pure-inlines like any other
    // conditional. The loop's `case _CondBool` carries a catch-all, which
    // avoids the OTP 28 `beam_clean` crash that made BT-4070 decline inlining
    // here (root-caused in BT-4202). Shape minimized from
    // `while_condition_carrier_corpus` run70/run139.
    let src = concat!(
        "Value subclass: Probe\n",
        "  field: f = 0\n",
        "  run =>\n",
        "    loc0 := [self.f := self.f + 1. (self done) and: [\"Q\"]] whileFalse: [1].\n",
        "    0\n",
    );
    let code = codegen_named(src, "bt@probe_splice_while_carry");

    assert!(
        code.contains("CondNoMatch"),
        "condition tail must pure-inline. Got:\n{code}"
    );
    assert_compiles_through_erlc("bt@probe_splice_while_carry", &code);
}

#[test]
fn stateful_while_condition_full_shape_compiles() {
    // The corpus run139 shape verbatim (body writes outer locals, NLR
    // tail after the loop): the other half of the minimized pair.
    let src = concat!(
        "Value subclass: Probe\n",
        "  field: f = 0\n",
        "  run139 =>\n",
        "    loc0 := [self.f := self.f + 1. (self done) and: [\"Q\"]]\n",
        "      whileFalse: [loc0 := false. loc1 := nil. 1428995853].\n",
        "    [^loc0] value\n",
    );
    let code = codegen_named(src, "bt@probe_splice_while_full");

    assert!(
        code.contains("CondNoMatch"),
        "condition tail must pure-inline. Got:\n{code}"
    );
    assert_compiles_through_erlc("bt@probe_splice_while_full", &code);
}

#[test]
fn stateful_while_condition_plain_tuple_pure_inlines() {
    // Same inlining on the `{Value, StateAcc}` (no `Self` slot) path: a
    // local-threading condition with a pure tail.
    let src = concat!(
        "Value subclass: Probe\n",
        "  field: f = 0\n",
        "  run: c =>\n",
        "    self.f := 1.\n",
        "    t := 0.\n",
        "    [t := t + 1. c ifTrue: [t > 0] ifFalse: [false]] whileTrue: [1].\n",
        "    t\n",
    );
    let code = codegen_named(src, "bt@probe_splice_while_plain");

    assert!(
        code.contains("CondNoMatch"),
        "condition tail must pure-inline. Got:\n{code}"
    );
    assert_compiles_through_erlc("bt@probe_splice_while_plain", &code);
}

#[test]
fn mutation_arm_tail_still_inlines() {
    // A mutation arm whose tail is a pure conditional (C13 closer) keeps
    // inlining.
    let src = concat!(
        "Actor subclass: Ctr\n",
        "  state: x = 0\n\n",
        "  run: flag other: other =>\n",
        "    self.x := self.x + 1.\n",
        "    flag ifTrue: [self.x := self.x + 1. other ifTrue: [1] ifFalse: [2]].\n",
        "    self.x\n",
    );
    let code = codegen_named(src, "ctr_splice_arm_tail");

    let scope = case_scope(&code);
    let fallback = &scope[scope.find("CondNoMatch").unwrap()..];
    assert!(
        fallback.contains("beamtalk_message_dispatch':'send'"),
        "the case must be the pure-inline one (send fallback). Got:\n{code}"
    );
    assert_compiles_through_erlc("ctr_splice_arm_tail", &code);
}

#[test]
fn vt_arm_tail_still_inlines() {
    // A value-type mutation arm in value position whose tail is a pure
    // conditional keeps inlining.
    let src = concat!(
        "Value subclass: Probe\n",
        "  field: m = 0\n",
        "  run: c1 c2: c2 =>\n",
        "    x := c1 ifTrue: [self.m := self.m + 1. c2 ifTrue: [5] ifFalse: [6]] ifFalse: [0].\n",
        "    x\n",
    );
    let code = codegen_named(src, "bt@probe_splice_vt_arm");

    let scope = case_scope(&code);
    let fallback = &scope[scope.find("CondNoMatch").unwrap()..];
    assert!(
        fallback.contains("beamtalk_message_dispatch':'send'"),
        "the case must be the pure-inline one (send fallback). Got:\n{code}"
    );
    assert_compiles_through_erlc("bt@probe_splice_vt_arm", &code);
}

#[test]
fn tuple_splice_fold_tail_with_field_write_compiles() {
    // A field-writing fold whose tail is a pure conditional: the fold
    // machinery binds accumulator values itself (`_AccOut`), so the
    // tail never lands bare in the family `Return` tuple.
    let src = concat!(
        "Value subclass: Probe\n",
        "  field: total = 0\n",
        "  run: coll =>\n",
        "    coll inject: 0 into: [:a :e |\n",
        "      self.total := self.total + 1.\n",
        "      e =:= 1 ifTrue: [a + 1] ifFalse: [a]]\n",
    );
    let code = codegen_named(src, "bt@probe_splice_fold");

    assert_compiles_through_erlc("bt@probe_splice_fold", &code);
}

#[test]
fn operand_positions_with_pure_case_compile() {
    // A pure `case` nested as a send's last argument and as another
    // send's receiver, in a field-writing method (the deep-combination
    // shape): pins that operand splices stay erlc-clean.
    let src = concat!(
        "Value subclass: Probe\n",
        "  field: f = 0\n",
        "  combine: a with: b => a + b\n",
        "  run: c1 c2: c2 coll: coll =>\n",
        "    self.f := self.f + 1.\n",
        "    x := self combine: 1 with: (c1 ifTrue: [10] ifFalse: [20]).\n",
        "    y := (c2 ifTrue: [coll] ifFalse: [#()]) size.\n",
        "    x + y\n",
    );
    let code = codegen_named(src, "bt@probe_splice_operands");

    assert_compiles_through_erlc("bt@probe_splice_operands", &code);
}

#[test]
fn guarded_operator_in_value_type_arm_still_inlines() {
    // Value-type methods bracket nothing, so a guarded operator in an arm
    // inlines there.
    let src = "Value subclass: Probe\n  check: flag n: n =>\n    flag ifTrue: [n * 2]\n";
    let code = codegen_named(src, "bt@probe_vt_op_arm");

    let scope = case_scope(&code);
    let fallback = &scope[scope.find("CondNoMatch").unwrap()..];
    assert!(
        fallback.contains("beamtalk_message_dispatch':'send'"),
        "the case must be the pure-inline one (send fallback). Got:\n{code}"
    );
    assert_compiles_through_erlc("bt@probe_vt_op_arm", &code);
}

#[test]
fn nested_pure_conditionals_grow_linearly() {
    // BT-4070 review: pure-inline is declined inside fallback closures,
    // so 6 nested levels emit 6 fallback arms — not 2^6 - 1. (Module
    // boilerplate holds no `CondNoMatch`, so count over the whole module.)
    let src = concat!(
        "Value subclass: Probe\n",
        "  check: a b: b c: c d: d e: e f: f =>\n",
        "    a ifTrue: [1] ifFalse: [b ifTrue: [2] ifFalse: [c ifTrue: [3] ifFalse: [",
        "d ifTrue: [4] ifFalse: [e ifTrue: [5] ifFalse: [f ifTrue: [6] ifFalse: [7]]]]]]\n",
    );
    let code = codegen_named(src, "bt@probe_nested_pure");
    let count = code.matches("CondNoMatch").count();
    assert_eq!(
        count, 6,
        "6 nested levels must emit 6 fallback arms (linear), got {count}. Got:\n{code}"
    );
    assert_compiles_through_erlc("bt@probe_nested_pure", &code);
}

#[test]
fn fallback_closure_warnings_are_not_duplicated() {
    // BT-4070 review: the fallback closure lowers the same AST the inline
    // arm already reported, so a warning raised while lowering the block
    // (non-literal callable at the Erlang boundary) must appear exactly
    // once, not once per lowering.
    let src = "Value subclass: Probe\n  check: flag items: items do: aBlock =>\n    flag ifTrue: [items do: aBlock]\n";
    let tokens = beamtalk_core::source_analysis::lex_with_eof(src);
    let (module_ast, _diags) = beamtalk_core::source_analysis::parse(tokens);
    let generated = crate::core_erlang::generate_module_with_warnings(
        &module_ast,
        crate::core_erlang::CodegenOptions::new("bt@probe_warn_once"),
    )
    .expect("codegen should succeed");
    assert!(
        generated.code.contains("CondNoMatch"),
        "expected the pure-inline case to fire. Got:\n{}",
        generated.code
    );
    let count = generated
        .warnings
        .iter()
        .filter(|w| w.message.contains("non-literal callable"))
        .count();
    assert_eq!(
        count,
        1,
        "expected exactly one non-literal-callable warning, got {count}: {:?}",
        generated
            .warnings
            .iter()
            .map(|w| w.message.as_str())
            .collect::<Vec<_>>()
    );
}

#[test]
fn dedup_append_keeps_lowering_specific_findings() {
    // BT-4070 review: `dedup_append_codegen_warnings` drops exact repeats
    // of already-recorded diagnostics but keeps lowering-specific ones —
    // e.g. an `InternalVerifier` finding raised only while lowering the
    // fallback closure must survive (a wholesale `truncate` would discard
    // it, losing the release-mode miscompile signal).
    use beamtalk_core::source_analysis::{Diagnostic, DiagnosticCategory, Span};
    let mut generator = crate::core_erlang::CoreErlangGenerator::new("bt@probe_dedup");
    let span = Span::new(0, 0);
    let reported = Diagnostic::warning("non-literal callable", span);
    generator.add_codegen_warning(reported.clone());
    let verifier_finding = Diagnostic::warning("internal: synthetic", span)
        .with_category(DiagnosticCategory::InternalVerifier);
    generator.dedup_append_codegen_warnings(vec![reported, verifier_finding.clone()]);
    let kept = generator.take_codegen_warnings();
    assert_eq!(
        kept.len(),
        2,
        "expected the repeat dropped and the new finding kept, got {kept:?}"
    );
    assert!(
        kept.contains(&verifier_finding),
        "lowering-specific finding must survive dedup, got {kept:?}"
    );
}

#[test]
fn boolean_only_case_with_failing_branch_needs_catch_all() {
    // BT-4202 / BT-5902: a boolean-only `case` with no catch-all whose
    // scrutinee has a branch that provably matches neither clause is a
    // non-total `case`, which OTP treats as invalid Core Erlang (erlang/otp#9030,
    // closed as not a bug), and the back end fails with `Internal consistency
    // check failed` (`{jump,{f,0}}`; the `undefined_label` family).
    // `case_clause_fallback` on the loop's `case _CondBool` makes the `case`
    // total. The fallback is required for valid Core, not a temporary OTP patch:
    // if the "without" assertion starts failing on a newer OTP, that is a
    // change in how invalid Core is diagnosed, not a reason to delete the
    // `"_CondBad"` / `"_PredBad"` fallbacks.
    use std::process::Command;

    fn erlc_ok(name: &str, core: &str) -> Option<(bool, String)> {
        let dir = tempfile::tempdir().unwrap();
        let file = dir.path().join(format!("{name}.core"));
        std::fs::write(&file, core).unwrap();
        match Command::new("erlc")
            .arg("+from_core")
            .arg("-o")
            .arg(dir.path())
            .arg(&file)
            .output()
        {
            Ok(o) => Some((
                o.status.success(),
                format!(
                    "{}{}",
                    String::from_utf8_lossy(&o.stdout),
                    String::from_utf8_lossy(&o.stderr)
                ),
            )),
            Err(e) if e.kind() == std::io::ErrorKind::NotFound => None,
            Err(e) => panic!("failed to invoke erlc: {e}"),
        }
    }

    let build = |fallback: &str| {
        format!(
            "module 'q1' ['run'/1]\n  attributes []\n'run'/1 = fun (Self) ->\n  case case call 'foo':'bar'() of\n         <'true'> when 'true' -> 'a'\n         <N> when 'true' -> call 'foo':'send'(1)\n       end of\n    <'false'> when 'true' -> 'k'\n    <'true'> when 'true' -> 'nil'\n{fallback}  end\nend\n"
        )
    };
    let Some((without, out)) = erlc_ok("q1", &build("")) else {
        println!("Skipping: erlc not in PATH");
        return;
    };
    // The back-end failure is reproduced on OTP 27, 28 and 29 (REPORT.md), but
    // the pin is asserted on OTP 28 (the CI release) only, so a change in how
    // OTP diagnoses invalid non-total Core is noticed in CI without failing a
    // developer on another release. The catch-all variant is checked everywhere.
    let otp =
        beamtalk_core::test_helpers::test_support::installed_otp_release().unwrap_or_default();
    if otp.is_empty() {
        println!("Skipping the OTP-28 crash assertion: `erl` not available to read otp_release");
    }
    if otp == "28" {
        assert!(
            !without,
            "erlc now compiles a catch-all-less boolean case with a failing branch: \
             OTP now accepts or diagnoses this non-total `case` differently (erlang/otp#9030); \
             update this pin, but keep the loop fallback clause: non-total Core is invalid"
        );
        assert!(
            out.contains("consistency") || out.contains("undefined_label"),
            "expected the beam_clean crash, got: {out}"
        );
    }
    assert_eq!(
        erlc_ok(
            "q1",
            &build("    <M> when 'true' -> call 'erlang':'error'({'case_clause', M})\n")
        )
        .map(|r| r.0),
        Some(true),
        "the catch-all clause must make the Core compile"
    );
}

#[test]
fn plain_while_with_failing_condition_branch_compiles() {
    // BT-4202 review: `generate_while_simple` (no mutations) also emits the
    // loop's boolean `case`, so it carries the same catch-all as the other
    // three lowerings. This pins that the clause is emitted and the Core
    // compiles. It is not a crash repro: checked with the clause removed,
    // erlc still compiles this shape (the condition is a let-bound fun applied
    // at runtime, not inlined into a provably failing branch).
    let src = concat!(
        "Value subclass: Probe\n",
        "  run: c =>\n",
        "    [c ifTrue: [true] ifFalse: [3]] whileTrue: [c foo].\n",
        "    0\n",
    );
    let code = codegen_named(src, "bt@probe_plain_while_fallback");
    assert!(
        code.contains("CondBad"),
        "plain while must carry the case_clause fallback. Got:\n{code}"
    );
    assert_compiles_through_erlc("bt@probe_plain_while_fallback", &code);
}

#[test]
fn list_op_predicate_with_failing_branch_compiles() {
    let _pin = crate::core_erlang::tests::pin_threaded_lowering();
    // BT-4202 review audit: the stateful fold predicate `case`s in `body.rs`
    // (`select:`, `detect:`, `anySatisfy:`, `allSatisfy:`, `count:`, ...) match
    // `true`/`false`. An actor block whose tail is a pure-inlined conditional
    // with a non-boolean arm crashed erlc (`undefined_label`) before they
    // carried `case_clause_fallback`; see
    // `boolean_only_case_with_failing_branch_needs_catch_all`.
    for (name, sel) in [
        ("select", "select:"),
        ("reject", "reject:"),
        ("detect", "detect:"),
        ("any", "anySatisfy:"),
        ("all", "allSatisfy:"),
        ("count", "count:"),
        ("takewhile", "takeWhile:"),
        ("dropwhile", "dropWhile:"),
        ("partition", "partition:"),
    ] {
        // Pure block, and an actor block that also writes state.
        for (kind, head, effect) in [
            ("pure", "Value subclass: Probe\n  run: coll c: c =>\n", ""),
            (
                "actor",
                "Actor subclass: Probe\n  state: n = 0\n\n  run: coll c: c =>\n",
                "self.n := self.n + 1. ",
            ),
        ] {
            let src =
                format!("{head}    coll {sel} [:x | {effect}c ifTrue: [true] ifFalse: [3]]\n");
            let module = format!("bt@probe_listop_{name}_{kind}");
            let code = codegen_named(&src, &module);
            if kind == "actor" {
                assert!(
                    code.contains("PredBad"),
                    "{sel} stateful fold must carry the case_clause fallback. Got:\n{code}"
                );
            }
            assert_compiles_through_erlc(&module, &code);
        }
    }
}

// BT-5590: a provably-Boolean condition emits only the two Boolean arms. A
// third non-Boolean dispatch clause is unreachable, and `sys_core_fold`
// warns about it on every compile.

#[test]
fn provably_boolean_condition_has_no_dispatch_clause() {
    // A bare BIF comparison (number literal on the left, number literal on
    // the right), a structural comparison and a Boolean literal.
    for (name, cond) in [
        ("lit_lt", "1 < 2"),
        ("eq", "flag == 1"),
        ("lit_true", "true"),
        ("is_nil", "flag isNil"),
    ] {
        let src = format!(
            "Value subclass: Probe\n  check: flag =>\n    {cond} ifTrue: [10] ifFalse: [20]\n"
        );
        let module = format!("bt@probe_bt5590_{name}");
        let code = codegen_named(&src, &module);
        let scope = case_scope(&code);
        assert!(
            !scope.contains("CondNoMatch") && !code.contains("beamtalk_message_dispatch':'send'"),
            "`{cond}` is provably Boolean: no dispatch clause. Got:\n{code}"
        );
        assert_compiles_through_erlc(&module, &code);
    }
}

#[test]
fn provably_boolean_solo_and_mutation_paths_have_no_dispatch_clause() {
    // Solo pure path, and the actor mutation paths (solo + two-branch).
    let src = "Actor subclass: Probe\n  state: n :: Integer = 0\n  \
               solo => 1 < 2 ifTrue: [self.n := 1]\n  \
               both => 1 < 2 ifTrue: [self.n := 1] ifFalse: [self.n := 2]\n  \
               pure: x => 1 < 2 ifTrue: [x]\n";
    let code = codegen_named(src, "bt@probe_bt5590_paths");
    assert!(
        !code.contains("CondNoMatch"),
        "no dispatch clause on any path. Got:\n{code}"
    );
    assert_compiles_through_erlc("bt@probe_bt5590_paths", &code);
}

#[test]
fn provably_boolean_value_type_local_write_has_no_dispatch_clause() {
    let src = "Value subclass: Probe\n  check =>\n    n := 0.\n    1 < 2 ifTrue: [n := 1] ifFalse: [n := 2].\n    n\n";
    let code = codegen_named(src, "bt@probe_bt5590_vt");
    assert!(
        !code.contains("CondNoMatch"),
        "no dispatch clause. Got:\n{code}"
    );
    assert_compiles_through_erlc("bt@probe_bt5590_vt", &code);
}

#[test]
fn unproven_condition_keeps_its_runtime_check() {
    // An untyped receiver and a comparison whose right operand is not proven
    // numeric can answer a non-Boolean (user `<` / reflected hook): the
    // dispatch clause stays.
    for (name, cond) in [("flag", "flag"), ("cmp", "1 < flag")] {
        let src = format!(
            "Value subclass: Probe\n  check: flag =>\n    {cond} ifTrue: [10] ifFalse: [20]\n"
        );
        let module = format!("bt@probe_bt5590_keep_{name}");
        let code = codegen_named(&src, &module);
        assert!(
            code.contains("CondNoMatch"),
            "`{cond}` is not provably Boolean: keep the clause. Got:\n{code}"
        );
        assert_compiles_through_erlc(&module, &code);
    }
}

#[test]
fn super_nil_test_keeps_its_runtime_check() {
    // `super isNil` is a real send to the superclass method, which may answer
    // a non-Boolean: only an inlined nil test is provably Boolean.
    let src = "Object subclass: Probe\n  isNil => super isNil ifTrue: [10] ifFalse: [20]\n";
    let code = codegen_named(src, "bt@probe_bt5590_super_nil");
    assert!(
        code.contains("CondNoMatch"),
        "`super isNil` is not provably Boolean: keep the clause. Got:\n{code}"
    );
}
