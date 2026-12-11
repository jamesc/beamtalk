// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! ADR 0137 Phase 2a (BT-4020): the cell bracket (`SyncedCall`) and its
//! check (`UnbracketedUserCodeSend`).

use super::codegen;

/// How many bracketed calls `out` holds (each stores through `store/1`).
fn brackets(out: &str) -> usize {
    // A BT-4279 fast-path bracket binds its value as `let <_Synced@N, ...>`.
    count(out, "let _Synced@") + count(out, "let <_Synced@")
}

/// The panic message of compiling `src` with the flag on (a verifier finding
/// is a debug-build panic), or `None` when it compiles.
fn enforce_report(src: &str) -> Option<String> {
    std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| codegen(src)))
        .err()
        .map(|payload| {
            payload
                .downcast_ref::<String>()
                .cloned()
                .or_else(|| payload.downcast_ref::<&str>().map(|s| (*s).to_string()))
                .unwrap_or_default()
        })
}

fn count(haystack: &str, needle: &str) -> usize {
    haystack.matches(needle).count()
}

#[test]
fn a_compiled_self_send_keeps_explicit_threading_and_no_bracket() {
    // The callee is a compiled method of this actor, so it brackets whatever it
    // runs itself (amended ADR 0137 §1): the caller's output is unchanged.
    let src = "Actor subclass: Probe\n  state: n = 0\n\n  a => self b\n\n  b => self.n := 1\n";
    let out = codegen(src);
    assert_eq!(brackets(&out), 0, "{out}");
}

#[test]
fn an_intrinsic_that_never_runs_user_code_is_not_bracketed() {
    let src = "Actor subclass: Probe\n  state: n = 0\n\n  a: x =>\n    x isNil.\n    x class\n";
    let out = codegen(src);
    assert_eq!(brackets(&out), 0, "{out}");
}

#[test]
fn an_inlined_conditional_is_not_a_call() {
    let src =
        "Actor subclass: Probe\n  state: n = 0\n\n  a: x =>\n    x ifTrue: [1] ifFalse: [2]\n";
    let out = codegen(src);
    assert_eq!(brackets(&out), 0, "{out}");
}

#[test]
fn arithmetic_on_a_declared_integer_field_stays_a_bare_bif() {
    let src =
        "Actor subclass: Probe\n  state: n :: Integer = 0\n\n  bump => self.n := self.n + 1\n";
    let out = codegen(src);
    assert_eq!(brackets(&out), 0, "{out}");
}

#[test]
fn a_class_method_and_a_value_type_are_never_bracketed() {
    let value = "Value subclass: Pt\n  field: x = 0\n\n  plus: other => self.x + other\n";
    assert_eq!(brackets(&codegen(value)), 0);
    let class_side =
        "Actor subclass: Probe\n  state: n = 0\n\n  class make: other => other process\n";
    assert_eq!(brackets(&codegen(class_side)), 0);
}

#[test]
fn a_loop_with_a_non_literal_body_is_a_call_not_a_construct_tuple() {
    let src = "Actor subclass: Probe\n  state: n = 0\n\n  run: a with: body =>\n    [a] whileTrue: body printString.\n    self.n\n";
    assert_eq!(enforce_report(src), None);
}

#[test]
fn a_fold_whose_body_only_reads_a_field_is_a_plain_closure_over_the_cell() {
    // Reading a field is no state effect: the fold stays a plain closure whose
    // body reads the cell, and the call that runs it is bracketed.
    let src = "Actor subclass: Probe\n  state: count :: Integer = 0\n  state: sum = 0\n\n  run: items =>\n    items do: [:m | self.count + 1].\n    self.sum\n";
    let on = codegen(src);
    super::assert_compiles_through_erlc("test", &on);
    assert!(!on.contains("StateAcc"), "{on}");
    assert!(
        on.contains("call 'beamtalk_actor_state':'get'(Self, 'count',"),
        "{on}"
    );
}

#[test]
fn a_state_default_with_a_collection_op_has_no_state_to_thread() {
    // Built while the state map itself is made: no `State` to store or thread.
    let src = "Actor subclass: Probe\n  state: items = (#(1, 2, 3) collect: [:x | x printString])\n\n  run => self.items\n";
    let out = codegen(src);
    assert_eq!(brackets(&out), 0, "{out}");
    super::assert_compiles_through_erlc("test", &out);
}

#[test]
fn a_bracket_around_a_call_whose_operand_is_bracketed_inside_a_closed_document_stores_the_prelude_version()
 {
    // `ifTrue:ifFalse:` with a non-literal argument is a real send; its operand
    // `[^0] printString` is bracketed inside the dispatch's closed document, so
    // the outer store must name the `State` the method has, not the inner version.
    let src = "Actor subclass: Probe\n  state: n = 0\n\n  run: a =>\n    x := a ifTrue: [1] ifFalse: [^0] printString.\n    self.n\n";
    let on = codegen(src);
    super::assert_compiles_through_erlc("test", &on);
    assert_eq!(enforce_report(src), None);
}

/// ADR 0137 §2: every `dispatch/4` exit that is not a compiled Beamtalk method (the
/// inherited-method walk) runs through
/// `beamtalk_actor_state:call_foreign/3`; the only other exit is the actor's own
/// compiled `dispatch/4` (the `doesNotUnderstand:args:` handler). So the default arm
/// holds no direct call into `beamtalk_dispatch`: each is the `make_fun` argument of a
/// `call_foreign`.
#[test]
fn every_dispatch_exit_is_compiled_or_goes_through_call_foreign() {
    let src = "Actor subclass: Probe\n  state: n = 0\n\n  run => self.n\n";
    let code = codegen(src);
    let default_arm = code
        .split("<OtherSelector> when 'true' ->")
        .nth(1)
        .expect("the default arm of dispatch/4")
        .split("'method_table'/0")
        .next()
        .expect("dispatch/4 ends before method_table/0");
    // BT-4280: the only direct exits are the memoised verdict and, under its
    // `{'compiled', ...}` arm alone, `invoke_resolved/6` of a compiled
    // `State`-threading actor method (the run-time twin of `CompiledSelfSend`).
    let direct = default_arm.matches("call 'beamtalk_dispatch':").count();
    assert_eq!(
        direct, 2,
        "a dispatch/4 exit bypasses call_foreign:\n{default_arm}"
    );
    let verdict = default_arm
        .find("call 'beamtalk_dispatch':'inherited_target'('Probe', OtherSelector)")
        .expect("the inherited_target verdict");
    let compiled_arm = default_arm
        .find("<{'compiled', InhOwner, InhModule}> when 'true' ->")
        .expect("the compiled arm");
    let invoke = default_arm
        .find("call 'beamtalk_dispatch':'invoke_resolved'(InhOwner, InhModule, OtherSelector, Args, Self, State)")
        .expect("the direct invoke");
    let slow_arm = default_arm
        .find("<_InhSlow> when 'true' ->")
        .expect("the slow arm");
    assert!(
        verdict < compiled_arm && compiled_arm < invoke && invoke < slow_arm,
        "invoke_resolved must sit under the compiled arm only:\n{default_arm}"
    );
    let foreign = default_arm
        .matches("call 'beamtalk_actor_state':'call_foreign'(State, call 'erlang':'make_fun'('beamtalk_dispatch', ")
        .count();
    assert_eq!(foreign, 1, "the inherited exit:\n{default_arm}");
}

/// A `^` out of a direct-params loop throws with the method's current field-read
/// `State` (`current_field_read_state_var()`): the NLR fix of BT-4020, which the
/// flag-off build had no test for.
#[test]
fn an_early_return_out_of_a_direct_params_loop_compiles_through_erlc() {
    let src = "Actor subclass: Probe\n  state: n = 5\n\n  run =>\n    i := 0\n    [i < 3] whileTrue: [i := i + 1. i == 2 ifTrue: [^ self.n]]\n    0\n";
    let out = codegen(src);
    super::assert_compiles_through_erlc("test", &out);
    assert_eq!(enforce_report(src), None);
}

#[test]
fn a_send_as_a_match_scrutinee_after_a_field_write_is_bracketed() {
    // BT-4136 (fixed by BT-4018's match `SyncedCall` bracket): catalina's
    // `Handler>>handleContinuation:` reported `result kind` as an
    // `UnbracketedUserCodeSend`. Debug assertions are on, so a verifier
    // finding panics here. The sealed-typed receiver of the original report
    // is pinned in `typed_sealed.rs`.
    let code = super::codegen(concat!(
        "Server subclass: Handler\n",
        "  state: userState :: Object = nil\n\n",
        "  handleContinuation: result =>\n",
        "    self.userState := result state\n",
        "    result kind match: [\n",
        "      #continue -> self continueReading: result;\n",
        "      _ -> self failWith: result reason\n",
        "    ]\n",
        "    nil\n\n",
        "  continueReading: result -> Nil => nil\n\n",
        "  failWith: reason -> Nil => nil\n",
    ));
    super::assert_compiles_through_erlc("test", &code);
}

/// BT-4280: `__beamtalk_meta/0` carries `'threads_actor_state' => 'true'`
/// exactly for the classes whose compiled methods thread actor `State`
/// (`ClassHierarchy::threads_actor_state`, the rule behind
/// `CompiledSelfSend`), which `beamtalk_dispatch:inherited_target/2` reads.
#[test]
fn meta_flags_threads_actor_state_only_for_actor_subclasses() {
    let flag = "'threads_actor_state' => 'true'";
    let actor = codegen("Actor subclass: Probe\n  state: n = 0\n\n  run => self.n\n");
    assert!(actor.contains(flag), "{actor}");
    let value = codegen("Value subclass: Pt\n  field: x :: Integer = 0\n");
    assert!(!value.contains(flag), "{value}");
    let object = codegen("Object subclass: Thing\n  run => 1\n");
    assert!(!object.contains(flag), "{object}");
}

/// The `let <R, State> = case <test> of <'true'> ... -> <Fast, State> ...`
/// head a BT-4279 fast-path bracket renders, or `None`.
fn fast_path_head(out: &str) -> Option<&str> {
    let start = out.find("let <_Synced")?;
    Some(&out[start..out[start..].find("<_> when 'true' -> let _ = ")? + start])
}

/// BT-4279: a unary send that names no field of the Value class (a
/// user-written method) keeps the whole bracket.
#[test]
fn a_typed_method_send_keeps_the_whole_bracket() {
    let out = codegen(concat!(
        "Actor subclass: Probe\n  state: n = 0\n\n  read: p :: Pt => self.n := p twice\n\n",
        "sealed Value subclass: Pt\n  field: x :: Integer = 0\n\n  twice -> Integer => self.x\n",
    ));
    assert!(fast_path_head(&out).is_none(), "{out}");
}

/// BT-4279: `__is_slot/1` answers `true` for exactly the auto getters: a
/// field whose getter the class overrides with a method is not a slot read.
#[test]
fn is_slot_lists_exactly_the_auto_getters() {
    let out = codegen(concat!(
        "Value subclass: Pt\n  field: x :: Integer = 0\n  field: y :: Integer = 0\n\n",
        "  y -> Integer => self.x + 1\n",
    ));
    let is_slot = out
        .split("'__is_slot'/1 = fun")
        .nth(1)
        .expect("__is_slot/1")
        .split("\n\n")
        .next()
        .expect("its body");
    assert!(is_slot.contains("<'x'> when 'true' -> 'true'"), "{is_slot}");
    assert!(!is_slot.contains("'y'"), "{is_slot}");
    assert!(out.contains("'__is_slot'/1,"), "exported: {out}");
}
