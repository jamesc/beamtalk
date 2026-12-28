// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-3596, BT-4052: `init/1` leaves to `beamtalk_actor_chain:enter/1` whether the
//! actor traps exits, and a `Server`'s `handle_info/2` asks
//! `beamtalk_actor_waits:intercept/3`, and through it `beamtalk_actor_chain:linked_exit/3`, about a non-parent `'EXIT'` before dispatch.
//! Neither depends on what the superclass chain defines when the class is compiled
//! (BT-7119, `test_actor_chain_is_not_fixed_in_the_generated_code`).

use super::*;

/// Only as the actor's own `init/1`, not as the state helper of a subclass.
#[test]
fn test_init_enters_the_chain_unless_it_is_a_helper() {
    let code = codegen_named("Actor subclass: Plain\n  state: value = 0\n", "plain");
    let init_body = extract_core_fn(&code, "'init'/1 = fun").expect("init/1");
    let skipped = init_body.find("<'true'> when 'true' -> 'skipped'");
    let entered = init_body.find("call 'beamtalk_actor_chain':'enter'('Plain')");
    assert!(skipped.is_some() && skipped < entered, "Got:\n{init_body}");
}

/// A plain Actor subclass's `handle_info/2` (the default ignore-all
/// delegate) is unchanged: it still just calls `beamtalk_actor:handle_info/2`.
/// The `'EXIT'` interception for this path lives entirely in that shared
/// runtime function (`beamtalk_actor:handle_linked_exit/2`), not in codegen,
/// so a plain actor's generated `handle_info/2` is untouched by BT-3596.
#[test]
fn test_plain_actor_handle_info_still_delegates_to_runtime() {
    let src = "Actor subclass: PlainCounter\n  state: value = 0\n";
    let code = codegen_named(src, "plain_counter");

    let info_body = extract_core_fn(&code, "'handle_info'/2 = fun")
        .expect("handle_info/2 must be present in generated code");
    assert!(
        info_body.contains("call 'beamtalk_actor':'handle_info'(Msg, State)"),
        "plain-Actor handle_info/2 must delegate to beamtalk_actor:handle_info/2. Got:\n{info_body}"
    );
}

/// A Server subclass's `handle_info/2` must intercept a linked `'EXIT'` via
/// `beamtalk_actor_waits:intercept/3` *before* dispatching `handleInfo:` —
/// falling through to the existing dispatch body only on `'pass'`.
#[test]
fn test_server_subclass_handle_info_intercepts_linked_exit_before_dispatch() {
    let src = concat!(
        "Server subclass: TickServer\n",
        "  state: count = 0\n\n",
        "  handleInfo: msg =>\n",
        "    msg == #tick ifTrue: [self.count := self.count + 1]\n",
    );
    let code = codegen_named(src, "tick_server");

    let info_body = extract_core_fn(&code, "'handle_info'/2 = fun")
        .expect("handle_info/2 must be present in generated code");

    assert!(
        info_body.contains("call 'beamtalk_actor_waits':'intercept'(Msg, State, 'TickServer')"),
        "Server-subclass handle_info/2 must ask intercept/3 first. Got:\n{info_body}"
    );
    // The 'pass' arm must still contain the original handleInfo: dispatch.
    let pass_idx = info_body
        .find("<'pass'>")
        .expect("must have a 'pass' arm falling through to the original dispatch");
    let dispatch_idx = info_body
        .find("'safe_dispatch'('handleInfo:', [Msg], State)")
        .expect("original handleInfo: dispatch must still be present");
    assert!(
        pass_idx < dispatch_idx,
        "the handleInfo: dispatch must be nested inside the 'pass' arm, after \
         the intercept check. Got:\n{info_body}"
    );
}

/// BT-4052: the `{hook, ...}` marker is dispatched to `onLinkedExit:reason:`.
#[test]
fn test_server_dispatches_the_linked_exit_hook() {
    let code = codegen_named("Server subclass: Quiet\n  state: n = 0\n", "quiet");
    let info_body = extract_core_fn(&code, "'handle_info'/2 = fun").expect("handle_info/2");
    assert_has(
        "hook marker must dispatch onLinkedExit:reason:",
        info_body,
        &[
            "<{'hook', HookPid, HookReason}> when 'true' ->",
            "'safe_dispatch'('onLinkedExit:reason:', [HookPid, HookReason], State)",
        ],
    );
}
