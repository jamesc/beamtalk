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

/// Cell mode (the default lowering): every self-send, sealed or open, own or
/// inherited, is the one `self_dispatch_cell/3` call. It carries the selector
/// and class breadcrumb on its error branch and never reads `'__class_mod__'`
/// or calls `safe_dispatch` in the sending method.
#[test]
fn cell_mode_self_sends_use_self_dispatch_cell() {
    for (label, src, selector, args) in [
        (
            "sealed own keyword method",
            concat!(
                "sealed Actor subclass: Srv\n",
                "  state: value = 0\n\n",
                "  add: a to: b => a + b\n\n",
                "  go => (self add: 1 to: 2) + 1\n",
            ),
            "add:to:",
            "[1, 2]",
        ),
        (
            "sealed inherited selector",
            concat!(
                "sealed Actor subclass: Srv\n",
                "  state: value = 0\n\n",
                "  go => (self inherited: 1) + 1\n",
            ),
            "inherited:",
            "[1]",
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
            "[]",
        ),
    ] {
        let code = codegen(src);
        assert_has(
            label,
            &code,
            &[
                &format!(
                    "call 'beamtalk_actor_send':'self_dispatch_cell'(Self, '{selector}', {args})"
                ),
                &format!("~{{'selector' => '{selector}', 'class' => "),
            ],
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
