// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Sealed-actor self-send codegen (`dispatch_codegen/self_dispatch.rs`).
//!
//! A sealed actor cannot be subclassed, so its self-sends are statically
//! bound: a method the class defines itself calls its standalone
//! `__sealed_<selector>` function directly (level 1); an inherited method
//! calls `dispatch/4` directly (level 2). Neither goes through
//! `safe_dispatch` or the run-time `'__class_mod__'` lookup an open class
//! uses. Every shape must keep the error clause that re-raises with a
//! selector/class breadcrumb, and must still compile through `erlc`.

use super::{
    assert_compiles_through_erlc, assert_has, assert_lacks, codegen, pin_threaded_lowering,
};

/// Level 1 with keyword arguments: the arguments precede `Self`/`State` in the
/// direct `__sealed_` call, and the call is not routed through `safe_dispatch`.
#[test]
fn sealed_own_keyword_method_calls_standalone_fn_with_args_before_self() {
    // These shapes are the threaded lowering's (ADR 0156); BT-5982 replaces them
    // with cell-mode equivalents when it deletes that lowering.
    let _pin = pin_threaded_lowering();
    let code = codegen(concat!(
        "sealed Actor subclass: Srv\n",
        "  state: value = 0\n\n",
        "  add: a to: b => a + b\n\n",
        "  go => (self add: 1 to: 2) + 1\n",
    ));
    assert_has(
        "args come first, then the made Self and current State",
        &code,
        &["call 'test':'__sealed_add:to:'(1, 2, _SealedSelf"],
    );
    assert_has(
        "the error branch carries the selector breadcrumb",
        &code,
        &["~{'selector' => 'add:to:', 'class' => "],
    );
    assert_lacks(
        "a sealed self-send must not use safe_dispatch or the instance-class lookup",
        &code,
        &[
            "call 'maps':'get'('__class_mod__', ",
            "'safe_dispatch'('add:to:'",
        ],
    );
    assert_compiles_through_erlc("test", &code);
}

/// Level 2: a selector the sealed class does not define itself (inherited)
/// skips `safe_dispatch` and calls `dispatch/4` on the compiling module.
#[test]
fn sealed_inherited_selector_calls_dispatch_directly() {
    // These shapes are the threaded lowering's (ADR 0156); BT-5982 replaces them
    // with cell-mode equivalents when it deletes that lowering.
    let _pin = pin_threaded_lowering();
    let code = codegen(concat!(
        "sealed Actor subclass: Srv\n",
        "  state: value = 0\n\n",
        "  go => (self inherited: 1) + 1\n",
    ));
    assert_has(
        "inherited selector is a direct dispatch/4 call with Self then State",
        &code,
        &["call 'test':'dispatch'('inherited:', [1], _SealedSelf"],
    );
    assert_has(
        "the error branch carries the selector breadcrumb",
        &code,
        &["~{'selector' => 'inherited:', 'class' => "],
    );
    assert_lacks(
        "no sealed standalone function exists for an inherited selector",
        &code,
        &["'__sealed_inherited:'(", "'safe_dispatch'('inherited:'"],
    );
    assert_compiles_through_erlc("test", &code);
}

/// Contrast: an open (non-sealed) actor's self-send keeps the run-time
/// `'__class_mod__'` lookup and `safe_dispatch`, so a subclass override is
/// reached (BT-3666). Guards the sealed fast path from leaking into open classes.
#[test]
fn open_actor_self_send_keeps_safe_dispatch_and_class_lookup() {
    // These shapes are the threaded lowering's (ADR 0156); BT-5982 replaces them
    // with cell-mode equivalents when it deletes that lowering.
    let _pin = pin_threaded_lowering();
    let code = codegen(concat!(
        "Actor subclass: Srv\n",
        "  state: value = 0\n\n",
        "  helper => 1\n\n",
        "  go => (self helper) + 1\n",
    ));
    assert_has(
        "open actor self-send resolves the instance class at run time",
        &code,
        &[
            "call 'maps':'get'('__class_mod__', ",
            ":'safe_dispatch'('helper'",
        ],
    );
    assert_lacks(
        "open actor self-send must not bind to the sealed standalone function",
        &code,
        &["call 'test':'__sealed_helper'("],
    );
}

// ---------------------------------------------------------------------------
// Cell mode (ADR 0156, the default since BT-5949). BT-5994 restores the sealed
// fast path there: the cell stays the one home of the fields, so the callee is
// handed `take()`, and the answer is stored back by `sealed_self_reply/2`.
// ---------------------------------------------------------------------------

/// Cell-mode level 1: a keyword method the sealed class defines is called
/// directly, arguments before `Self` and the taken cell state, with the selector
/// breadcrumb on the error path, and never through `self_dispatch_cell`.
#[test]
fn cell_sealed_own_keyword_method_calls_standalone_fn_directly() {
    let code = codegen(concat!(
        "sealed Actor subclass: Srv\n",
        "  state: value = 0\n\n",
        "  add: a to: b => a + b\n\n",
        "  go => (self add: 1 to: 2) + 1\n",
    ));
    assert_has(
        "the module is cell-mode shaped",
        &code,
        &["'beamtalk_cell_mode' = ['true']"],
    );
    assert_has(
        "arguments bound first, then passed before Self and the state taken from the cell",
        &code,
        &[
            "call 'beamtalk_actor_state':'take'()",
            "= 1 in",
            "= 2 in",
            "call 'test':'__sealed_add:to:'(_CellSealedArg",
            ", Self, _CellSealedState",
            "call 'beamtalk_actor_send':'sealed_self_reply'('add:to:', ",
        ],
    );
    assert_has(
        "the error branch carries the selector/class breadcrumb",
        &code,
        &["~{'selector' => 'add:to:', 'class' => "],
    );
    assert_lacks(
        "a sealed self-send must not use self_dispatch_cell, safe_dispatch or the instance-class lookup",
        &code,
        &[
            "'self_dispatch_cell'(Self, 'add:to:'",
            "'safe_dispatch'('add:to:'",
            "call 'maps':'get'('__class_mod__', ",
        ],
    );
    assert_compiles_through_erlc("test", &code);
}

/// Cell-mode level 2: an inherited selector calls `dispatch/4` on the compiling
/// module directly.
#[test]
fn cell_sealed_inherited_selector_calls_dispatch_directly() {
    let code = codegen(concat!(
        "sealed Actor subclass: Srv\n",
        "  state: value = 0\n\n",
        "  go => (self inherited: 1) + 1\n",
    ));
    assert_has(
        "inherited selector is a direct dispatch/4 call with Self then the taken state",
        &code,
        &[
            "_CellSealedArg",
            "= 1 in",
            "call 'test':'dispatch'('inherited:', [_CellSealedArg",
            "], Self, _CellSealedState",
        ],
    );
    assert_has(
        "the error branch carries the selector/class breadcrumb",
        &code,
        &["~{'selector' => 'inherited:', 'class' => "],
    );
    assert_lacks(
        "no standalone function and no self_dispatch_cell for an inherited selector",
        &code,
        &[
            "'__sealed_inherited:'(",
            "'self_dispatch_cell'(Self, 'inherited:'",
            "'safe_dispatch'('inherited:'",
        ],
    );
    assert_compiles_through_erlc("test", &code);
}

/// A `^` unwinding the callee is re-raised unchanged; any other raise is
/// answered to the shared error clause (which re-raises with the breadcrumb).
#[test]
fn cell_sealed_self_send_rethrows_nlr_and_answers_other_raises() {
    let code = codegen(concat!(
        "sealed Actor subclass: Srv\n",
        "  state: value = 0\n\n",
        "  helper => 1\n\n",
        "  go => self helper\n",
    ));
    assert_has(
        "a $bt_nlr throw is re-raised as is; everything else becomes an error answer",
        &code,
        &[
            "<{'throw', {'$bt_nlr', _CellSealedNlrTok",
            "-> primop 'raw_raise'(_CellSealedType",
            "{'error', _CellSealedType",
        ],
    );
    assert_compiles_through_erlc("test", &code);
}

/// Cell-mode contrast: an open actor's self-send keeps `self_dispatch_cell`, whose
/// runtime helper resolves the instance class (BT-3666), and never binds to the
/// sealed standalone function.
#[test]
fn cell_open_actor_self_send_keeps_self_dispatch_cell() {
    let code = codegen(concat!(
        "Actor subclass: Srv\n",
        "  state: value = 0\n\n",
        "  helper => 1\n\n",
        "  go => (self helper) + 1\n",
    ));
    assert_has(
        "open actor self-send goes through the run-time helper",
        &code,
        &["call 'beamtalk_actor_send':'self_dispatch_cell'(Self, 'helper', [])"],
    );
    assert_lacks(
        "open actor self-send must not bind to the sealed standalone function, dispatch/4 or sealed_self_reply",
        &code,
        &[
            "call 'test':'__sealed_helper'(",
            "'sealed_self_reply'",
            "call 'test':'dispatch'('helper'",
        ],
    );
    assert_compiles_through_erlc("test", &code);
}

/// A closure inside a sealed method may run away from home, so its self-send
/// stays on the home-checking `self_dispatch_cell` path.
#[test]
fn cell_sealed_self_send_in_closure_keeps_self_dispatch_cell() {
    let code = codegen(concat!(
        "sealed Actor subclass: Srv\n",
        "  state: value = 0\n\n",
        "  helper => 1\n\n",
        "  go => #(1, 2) collect: [:x | self helper]\n",
    ));
    assert_has(
        "the closure's self-send checks it is at home",
        &code,
        &["call 'beamtalk_actor_send':'self_dispatch_cell'(Self, 'helper', [])"],
    );
    assert_compiles_through_erlc("test", &code);
}

/// An argument that itself writes the cell (`self record: self bump`) must run
/// before the cell is taken for the callee, and outside the `try` that
/// attributes a raise to the send: the arguments are bound first.
#[test]
fn cell_sealed_self_send_binds_arguments_before_taking_the_cell() {
    let code = codegen(concat!(
        "sealed Actor subclass: Srv\n",
        "  state: value = 0\n\n",
        "  bump => self.value := self.value + 1\n\n",
        "  record: n => self.value := self.value + n\n\n",
        "  go => self record: self bump\n",
    ));
    let go = code
        .split("'__sealed_go'/2")
        .nth(2)
        .and_then(|rest| rest.split("'class_supervisionSpec'").next())
        .expect("the sealed go function");
    let bind = go.find("_CellSealedArg").expect("the argument is bound");
    let take = go
        .find("call 'beamtalk_actor_state':'take'()")
        .expect("the cell is taken");
    let direct = go
        .find("call 'test':'__sealed_record:'(_CellSealedArg")
        .expect("the callee gets the bound argument");
    assert!(
        bind < take && take < direct,
        "argument bound ({bind}) before take ({take}) before the call ({direct}):\n{go}"
    );
    assert_compiles_through_erlc("test", &code);
}

/// Cell mode (the default lowering): an open actor's self-send is the one
/// `self_dispatch_cell/3` call; a sealed actor's (BT-5994) is bound statically,
/// to its `__sealed_` function (own method) or `dispatch/4` (inherited). Every
/// row carries the selector and class breadcrumb on its error branch and never
/// reads `'__class_mod__'` or calls `safe_dispatch` in the sending method.
#[test]
fn cell_mode_self_sends_use_the_call_for_their_class_kind() {
    for (label, src, selector, call) in [
        (
            "sealed own keyword method",
            concat!(
                "sealed Actor subclass: Srv\n",
                "  state: value = 0\n\n",
                "  add: a to: b => a + b\n\n",
                "  go => (self add: 1 to: 2) + 1\n",
            ),
            "add:to:",
            "call 'test':'__sealed_add:to:'(",
        ),
        (
            "sealed inherited selector",
            concat!(
                "sealed Actor subclass: Srv\n",
                "  state: value = 0\n\n",
                "  go => (self inherited: 1) + 1\n",
            ),
            "inherited:",
            "call 'test':'dispatch'('inherited:', [",
        ),
        (
            "open actor",
            concat!(
                "Actor subclass: Srv\n",
                "  state: value = 0\n\n",
                "  helper => 1\n\n",
                "  go => (self helper) + 1\n",
            ),
            "helper",
            "call 'beamtalk_actor_send':'self_dispatch_cell'(Self, 'helper', [])",
        ),
    ] {
        let code = codegen(src);
        assert_has(
            label,
            &code,
            &[call, &format!("~{{'selector' => '{selector}', 'class' => ")],
        );
        assert_lacks(
            label,
            &code,
            &[
                "call 'maps':'get'('__class_mod__', ",
                &format!("'safe_dispatch'('{selector}'"),
            ],
        );
        assert_compiles_through_erlc("test", &code);
    }
}
