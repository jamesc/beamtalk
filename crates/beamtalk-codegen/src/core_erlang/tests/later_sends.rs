// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! ADR 0172 §2, §6: `(self after: ms) look: x` compiles to one call of
//! `beamtalk_timer:later/4`, and the arm for a cast that no method understands.
//! `stdlib/test/later_send_test.bt` and `unknown_cast_test.bt` check what they do.

use super::*;

/// The code of `go` in a class of `superclass` that has `look` and `look:at:`.
fn code_of(superclass: &str, body: &str) -> String {
    codegen_checked(
        &format!(
            "{superclass} subclass: Watch\n  \
               look => 1\n  \
               look: x at: y => x\n  \
               go => {body}\n"
        ),
        "watch",
    )
}

/// Without the module's `.beam` at hand, codegen calls through the proxy.
const LATER: &str = "'direct_call'('beamtalk_timer', 'later', [Self";

#[test]
fn the_two_sends_are_one_call() {
    for (body, sent) in [
        ("(self after: 5) look", "'look'"),
        ("self after: 5 |> look", "'look'"),
        ("(self after: 5) look: 1 at: 2", "'look:at:'"),
        ("(self after: 5) perform: #look", "'perform:'"),
        ("[(self after: 5) look] value", "'look'"),
        ("#(1) do: [:ms | (self after: ms) look]", "'look'"),
    ] {
        let code = code_of("Actor", body);
        assert_eq!(code.matches(LATER).count(), 1, "{body}:\n{code}");
        let call = &code[code.find(LATER).expect("the call")..];
        let call = &call[..call.find('\n').unwrap_or(call.len())];
        assert!(call.contains(sent), "{body}: {call}");
        // `after:` is only left in the metadata, whose senders are as written.
        let (methods, _) = code.split_once("'method_info'").expect("metadata");
        assert!(!methods.contains("'after:'"), "{body}:\n{methods}");
    }
}

/// The method's source and its xref stay as written.
#[test]
fn senders_name_the_message_and_not_the_runtime() {
    let code = code_of("Actor", "(self after: 5) look");
    assert!(code.contains("'self_after_recv'"), "{code}");
    assert!(
        !code.contains("'later:after:send:withArguments:'"),
        "{code}"
    );
}

/// Anywhere else `after:` is a method like any other.
#[test]
fn elsewhere_it_is_an_ordinary_send() {
    for (superclass, body) in [
        ("Object", "(self after: 5) look"),
        ("Actor", "x := Watch spawn. (x after: 5) look"),
    ] {
        let code = code_of(superclass, body);
        assert!(!code.contains(LATER), "{superclass} {body}:\n{code}");
        assert!(code.contains("'after:'"), "{superclass} {body}:\n{code}");
    }
}

/// An actor that sends itself nothing later has only the arm in `handle_info`,
/// and that is in the runtime.
#[test]
fn an_actor_without_a_timer_has_no_code_for_it() {
    let code = code_of("Actor", "1");
    assert!(!code.contains(LATER), "{code}");
    assert!(!code.contains("bt_later"), "{code}");
}
