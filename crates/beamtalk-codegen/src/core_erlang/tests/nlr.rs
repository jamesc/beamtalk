// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

use super::*;

#[test]
fn wrap_body_with_nlr_catch_class_method_no_vars_contains_nlr_scaffolding() {
    let mut generator = CoreErlangGenerator::new("nlr_test");
    let token = generator.fresh_temp_var("NlrToken");
    let body = leaf::var("Body".to_string());
    let doc = generator.wrap_body_with_nlr_catch(body, &token, &NlrBoundary::ClassMethod);
    let out = doc.to_pretty_string();
    assert!(
        out.contains("'erlang':'make_ref'()"),
        "missing make_ref: {out}"
    );
    assert!(out.contains("'$bt_nlr'"), "missing bt_nlr tag: {out}");
    assert!(
        out.contains("primop 'raw_raise'"),
        "missing raw_raise: {out}"
    );
    // ClassMethod catch arm yields bare value, not a tuple
    assert!(
        !out.contains("'reply'"),
        "should not contain actor-reply: {out}"
    );
}

#[test]
fn wrap_body_with_nlr_catch_actor_reply_catch_arm_contains_reply_atom() {
    let mut generator = CoreErlangGenerator::new("nlr_test");
    let token = generator.fresh_temp_var("NlrToken");
    let body = leaf::var("Body".to_string());
    let doc = generator.wrap_body_with_nlr_catch(body, &token, &NlrBoundary::ActorReply);
    let out = doc.to_pretty_string();
    assert!(out.contains("'reply'"), "missing reply atom: {out}");
    assert!(out.contains("'$bt_nlr'"), "missing bt_nlr tag: {out}");
}

#[test]
fn wrap_body_with_nlr_catch_value_type_mints_token_and_answers_bare_value() {
    let mut generator = CoreErlangGenerator::new("nlr_test");
    let token = generator.fresh_temp_var("NlrToken");
    let body = leaf::var("Body".to_string());
    let out = generator
        .wrap_body_with_nlr_catch(body, &token, &NlrBoundary::ValueType)
        .to_pretty_string();
    assert!(
        out.contains("'erlang':'make_ref'()"),
        "missing make_ref: {out}"
    );
    assert!(out.contains("try"), "missing try: {out}");
    assert!(out.contains("'$bt_nlr'"), "missing bt_nlr: {out}");
    assert!(
        out.contains("primop 'raw_raise'"),
        "missing raw_raise: {out}"
    );
    // BT-4503: the ValueType catch arm answers the bare value — neither the
    // actor-reply tuple nor a `{Value, State}` pair.
    assert!(
        !out.contains("'reply'"),
        "should not contain actor-reply: {out}"
    );
    assert!(
        !out.contains("{_NlrVal") && !out.contains("{NlrVal"),
        "should not answer a pair: {out}"
    );
}

/// ADR 0146 (BT-4535): every actor-method NLR boundary (a dispatch clause and
/// a sealed method's standalone function) commits the actor's cell, not the
/// state the throw carries.
const ACTOR_NLR_BOUNDARIES: &str = "Actor subclass: Bt4535Owner
  state: n = 0

  run: peer =>
    blk := [^1]
    self.n := 5
    peer call: blk
    0

  loopExit =>
    #(1, 2, 3) do: [:x | x == 2 ifTrue: [^x]]
    0

sealed Actor subclass: Bt4535Sealed
  state: n = 0

  run: peer =>
    blk := [^1]
    self.n := 5
    peer call: blk
    0
";

#[test]
fn every_actor_nlr_boundary_commits_the_cell() {
    let code = codegen(ACTOR_NLR_BOUNDARIES);
    let catch_arms = code.matches("'$bt_nlr', _CatchTok").count();
    assert!(
        catch_arms >= 3,
        "expected three actor NLR boundaries:\n{code}"
    );
    assert_eq!(
        code.matches("'beamtalk_actor_state':'commit'(Self, _NlrState")
            .count(),
        catch_arms,
        "every actor NLR boundary must commit the cell:\n{code}"
    );
    if erlc_available() {
        assert_compiles_through_erlc("test", &code);
    }
}

/// The debug-build panic message of compiling `src` with `fault` on (a
/// verifier finding), or `None` when the compile succeeds.
#[cfg(debug_assertions)]
fn report_under(fault: crate::core_erlang::fault::Fault, src: &str) -> Option<String> {
    crate::core_erlang::fault::with(fault, || {
        std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| codegen(src)))
    })
    .err()
    .map(|payload| {
        payload
            .downcast_ref::<String>()
            .cloned()
            .or_else(|| payload.downcast_ref::<&str>().map(|s| (*s).to_string()))
            .unwrap_or_default()
    })
}

/// The verifier rejects an actor NLR boundary that commits the carried state
/// (`VerifyError::ActorNlrCommitBypassesCell`): the boundary before ADR 0146.
#[cfg(debug_assertions)]
#[test]
fn an_actor_nlr_boundary_committing_the_carried_state_is_rejected() {
    use crate::core_erlang::fault::Fault;
    let report = report_under(Fault::NlrCommitCarried, ACTOR_NLR_BOUNDARIES);
    assert!(
        report
            .as_deref()
            .is_some_and(|r| r.contains("ActorNlrCommitBypassesCell")),
        "expected ActorNlrCommitBypassesCell, got {report:?}"
    );
}
