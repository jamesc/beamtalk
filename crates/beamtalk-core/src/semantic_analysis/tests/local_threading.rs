// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-3745 (ADR 0131 Phase 0b): the §6 error for a Tier 2 block value with no
//! return channel, and the retired position-check error for a local-threading
//! construct in a position that does not thread its outer-local writes yet (BT-3743).

use super::*;
use crate::source_analysis::{Diagnostic, DiagnosticCategory};
use crate::test_helpers::evaluated_block_grid::{self, in_actor, in_class, in_value, indent};
use std::fmt::Write as _;

fn adr0131_diagnostics_with(src: &str, known_vars: &[&str]) -> Vec<Diagnostic> {
    let ctx = AnalysisContext::default().with_known_vars(known_vars);
    analyse_full(&parse_bt(src), ctx)
        .result
        .diagnostics
        .into_iter()
        .filter(|d| {
            matches!(
                d.category,
                Some(
                    DiagnosticCategory::Tier2BlockNoReturnChannel
                        | DiagnosticCategory::UnthreadedLocalWrite
                )
            )
        })
        .collect()
}

fn adr0131_diagnostics(src: &str) -> Vec<Diagnostic> {
    adr0131_diagnostics_with(src, &[])
}

fn of_category(diags: &[Diagnostic], category: DiagnosticCategory) -> Vec<&Diagnostic> {
    diags
        .iter()
        .filter(|d| d.category == Some(category))
        .collect()
}

/// BT-4263: an evaluated block with arguments that is no producer in a class
/// method, because its block holds a construct that is not one either (a
/// `detect:ifNone:` with a stored search block, so its handler's write is not
/// packed, and `conditional_arms_lower_as_producer` declines the block). The
/// position-check error names the `value:` send at the position it sits in; the
/// `detect:ifNone:` inside gets an error of its own. `b` is bound first by
/// [`NON_PRODUCER_VALUE_PRELUDE`].
const NON_PRODUCER_VALUE: &str = "[:v | #(1, 2) detect: b ifNone: [t := t + v]. 1] value: 2";

/// The statement that binds [`NON_PRODUCER_VALUE`]'s search block.
const NON_PRODUCER_VALUE_PRELUDE: &str = "b := [:q | q > 5]\n";

/// The position-check errors that name a `value:` send.
fn value_send_errors(diags: &[Diagnostic]) -> Vec<&Diagnostic> {
    of_category(diags, DiagnosticCategory::UnthreadedLocalWrite)
        .into_iter()
        .filter(|d| d.message.starts_with("`value:`"))
        .collect()
}

// `in_class`, `in_value`, `in_actor`: the shared probe contexts of
// `test_helpers::evaluated_block_grid` (BT-4274), so the generated grid's
// cells are the programs these tests check.

/// An instance method of a `TestCase` subclass: a value-type context where
/// "Cannot assign to slot" does not fire (BT-3922).
fn in_testcase(body: &str) -> String {
    format!(
        "Object subclass: CvA\n  class ap: b => b value\n\nTestCase subclass: Tc\n  ap: b => b value\n\n  probe =>\n    t := 0\n{}\n",
        indent(body)
    )
}

/// An instance method of a plain `Object` subclass: likewise no slot error.
fn in_object(body: &str) -> String {
    format!(
        "Object subclass: CvA\n  class ap: b => b value\n\nObject subclass: Ob\n  ap: b => b value\n\n  probe =>\n    t := 0\n{}\n",
        indent(body)
    )
}

// ---------------------------------------------------------------------------
// §6: a Tier 2 block value with no return channel
// ---------------------------------------------------------------------------

/// ADR 0133 § Error examples: the same diagnostic for every escaping shape,
/// naming the shape, reported at the assignment.
#[test]
fn escaping_block_messages_name_the_shape() {
    let sealed =
        "sealed Object subclass: Twice\n  class sealed twice: b =>\n    b value\n    b value\n\n";
    for (src, message) in [
        (
            in_class("f := [t := t + 1]\nf value\nt"),
            "`t` is assigned in a block stored in `f`",
        ),
        (
            in_class("^[t := t + 1]"),
            "`t` is assigned in a block returned from `probe`",
        ),
        (
            in_value("self forEach: [:o | t := t + o]\nt"),
            "`t` is assigned in a block passed to `forEach:`, which is not a construct the \
             compiler threads it through",
        ),
        (
            // ADR 0142 §1 / ADR 0153: `CvA`'s class methods run in the
            // caller, `class sealed` or not.
            in_value("CvA onEvent: [:e | t := t + 1]\nt"),
            "`t` is assigned in a block passed to `onEvent:`, which is not a construct the \
             compiler threads it through",
        ),
        (
            format!("{sealed}{}", in_class("Twice twice: [t := t + 1]\nt")),
            "`t` is assigned in a block passed to `twice:`, which is not a construct the \
             compiler threads it through",
        ),
        (
            in_class("#[[t := t + 1]]"),
            "`t` is assigned in a block placed in a collection literal",
        ),
        (
            in_class("r := #(1) collect: [:x | [t := t + x]]\nr"),
            "`t` is assigned in a block answered by the block of a collection operation",
        ),
        (
            in_class("r := #(1) select: [:x | [t := t + x]]\nr"),
            "`t` is assigned in a block answered by the block of a collection operation",
        ),
        (
            in_class("x := [t := t + 1] foo\nx"),
            "`t` is assigned in a block sent `foo`, which is not a construct the compiler \
             threads it through",
        ),
        (
            in_class("CvA ap: 1; ap: [t := t + 1]\nt"),
            "`t` is assigned in a block sent in a cascade (`ap:`), which the compiler does not \
             thread it through",
        ),
    ] {
        let diags = adr0131_diagnostics(&src);
        let s6 = of_category(&diags, DiagnosticCategory::Tier2BlockNoReturnChannel);
        assert_eq!(s6.len(), 1, "{src}: {diags:?}");
        assert_eq!(s6[0].message.as_str(), message, "{src}");
        // At the assignment.
        let at = &src[s6[0].span.start() as usize..s6[0].span.end() as usize];
        assert!(at.starts_with("t := t + "), "{src}: {at}");
    }
}

/// BT-4515 (ADR 0145 § 2): `then:` is an ordinary `Object` message, not a
/// construct the compiler threads a local through, so a literal block passed
/// to it that assigns a captured local is an escaping block — with or without
/// `|>` in front, and in every method context. The fix is a temp local.
#[test]
fn a_writing_block_passed_to_then_is_an_escaping_block() {
    let message = "`t` is assigned in a block passed to `then:`, which is not a construct the \
                   compiler threads it through";
    for body in [
        "3 then: [:v | t := t + v]\nt",
        "#(1, 2) |> then: [:xs | t := xs size]\nt",
    ] {
        for src in [in_class(body), in_value(body), in_actor(body)] {
            let diags = adr0131_diagnostics(&src);
            let s6 = of_category(&diags, DiagnosticCategory::Tier2BlockNoReturnChannel);
            assert_eq!(s6.len(), 1, "{src}: {diags:?}");
            assert_eq!(s6[0].message.as_str(), message, "{src}");
        }
    }
    // A block that only reads the captured local is fine.
    let src = in_class("x := 3 then: [:v | t + v]\nx");
    assert!(adr0131_diagnostics(&src).is_empty(), "{src}");
}

/// BT-4283: a block passed to a class reference whose name another package in
/// scope also declares escapes to a class method: the name is one last-wins
/// runtime class, so the stateless `CvA` this unit declares need not be the
/// class that answers. The unshadowed control is the `CvA onEvent:` row of
/// [`escaping_block_messages_name_the_shape`].
#[test]
fn block_passed_to_a_shadowed_class_escapes_to_a_class_method() {
    let src = in_value("CvA onEvent: [:e | t := t + 1]\nt");
    let package = crate::semantic_analysis::PackageContext::new().with_classes(declared_by(
        "dep",
        "Object subclass: CvA\n  class onEvent: b => b value\n",
    ));
    let ctx = AnalysisContext::default()
        .with_current_package("app")
        .with_package(&package);
    let diags = analyse_full(&parse_bt(&src), ctx).result.diagnostics;
    let s6 = of_category(&diags, DiagnosticCategory::Tier2BlockNoReturnChannel);
    assert_eq!(s6.len(), 1, "{diags:?}");
    assert_eq!(
        s6[0].message.as_str(),
        "`t` is assigned in a block passed to a class method (`onEvent:`); it would run in \
         another process"
    );
}

/// The note's construct list is generated from `state_threading_selectors`,
/// the one list codegen reads: every selector it names threads a block literal
/// written directly as its argument (no diagnostic), and the one shape it
/// leaves out (a user method) does not.
#[test]
fn escaping_block_note_lists_exactly_the_threading_constructs() {
    let constructs = crate::state_threading_selectors::assignment_threading_constructs();
    let note = of_category(
        &adr0131_diagnostics(&in_class("CvA ap: [t := t + 1]\nt")),
        DiagnosticCategory::Tier2BlockNoReturnChannel,
    )[0]
    .notes
    .iter()
    .map(|n| n.message.to_string())
    .find(|m| m.contains("ADR 0133"))
    .expect("construct note");
    for selector in constructs.control.iter().chain(&constructs.collection) {
        assert!(note.contains(selector), "{selector} missing from {note}");
        let bare = selector.trim_start_matches("Result ");
        assert!(
            crate::state_threading_selectors::is_state_threading_keyword_selector(bare)
                || crate::state_threading_selectors::is_state_threaded_block_receiver(bare)
                || crate::ast::normalize::written_unary_loop_selectors().contains(&bare)
                || crate::state_threading_selectors::is_dictionary_inline_lookup(bare)
                || crate::state_threading_selectors::is_try_do_selector(bare),
            "{selector} is not a threading construct"
        );
    }
}

/// A block literal that reaches a send as the value of an argument or receiver
/// expression (a conditional arm, an evaluated block, a protected body, a
/// parenthesized block) escapes like a bare one (PR #4382 review); an
/// argument that only *runs* a writing block in place does not.
#[test]
fn escaping_block_through_an_argument_or_receiver_value_is_reported() {
    for body in [
        "CvA ap: (4 > 3 ifTrue: [[t := t + 1]] ifFalse: [[0]])\nt",
        "CvA ap: [[t := t + 1]] value\nt",
        "CvA ap: ([[t := t + 1]] on: Error do: [:e | nil])\nt",
        "CvA ap: ([t := t + 1])\nt",
        "#(1) do: (4 > 3 ifTrue: [[:x | t := t + x]] ifFalse: [[:x | x]])\nt",
        "(4 > 3 ifTrue: [[t := t + 1]] ifFalse: [[0]]) value\nt",
    ] {
        for src in [in_class(body), in_value(body), in_actor(body)] {
            assert_eq!(
                section6_errors(&src),
                1,
                "{src}: {:?}",
                adr0131_diagnostics(&src)
            );
        }
    }
    for body in [
        "CvA ap: [t := t + 1. 5] value\nt",
        "CvA ap: (4 > 3 ifTrue: [t := t + 1. 1] ifFalse: [0])\nt",
        "CvA ap: (4 > 3 ifTrue: [[t + 1]] ifFalse: [[0]])\nt",
    ] {
        for src in [in_class(body), in_value(body), in_actor(body)] {
            assert_eq!(
                section6_errors(&src),
                0,
                "{src}: {:?}",
                adr0131_diagnostics(&src)
            );
        }
    }
}

/// One diagnostic per assignment: a value-position assignment inside an
/// escaping block is the escaping-block error only (PR #4382 review).
#[test]
fn value_position_write_in_an_escaping_block_is_reported_once() {
    for src in [
        in_class("b := [CvA ap: (t := 1)]\nt"),
        in_value("b := [CvA ap: (t := 1)]\nt"),
    ] {
        let all = analyse_full(&parse_bt(&src), AnalysisContext::default())
            .result
            .diagnostics;
        let errors: Vec<_> = all
            .iter()
            // (`in_value` has two classes in one module, an uncategorised error.)
            .filter(|d| d.severity == Severity::Error && d.category.is_some())
            .collect();
        assert_eq!(errors.len(), 1, "{src}: {errors:?}");
        assert_eq!(
            errors[0].category,
            Some(DiagnosticCategory::Tier2BlockNoReturnChannel)
        );
    }
}

/// ADR 0133: reading a captured variable, and `^`, inside an escaping block
/// are unaffected; so is a write to the block's own locals or parameters.
#[test]
fn escaping_blocks_may_read_captured_variables_and_return() {
    for body in [
        "f := [t + 1]\nf value",
        "^[t + 1]",
        "CvA ap: [t + 1]\nt",
        "CvA ap: [^t]\nt",
        "CvA ap: [:x | x > 0 ifTrue: [^x]. t]\nt",
        "f := [:x | s := x. s := s + t. s]\nf value: 1",
        "#[[t]]",
        "r := #(1) collect: [:x | [x + t]]\nr",
    ] {
        for src in [in_class(body), in_value(body), in_actor(body)] {
            let diags = adr0131_diagnostics(&src);
            assert!(
                of_category(&diags, DiagnosticCategory::Tier2BlockNoReturnChannel).is_empty(),
                "{src}: {diags:?}"
            );
        }
    }
}

#[test]
fn section6_applies_in_value_type_methods_and_to_write_only_blocks() {
    let diags = adr0131_diagnostics(&in_value("CvA ap: [t := 5]\nt"));
    assert_eq!(
        of_category(&diags, DiagnosticCategory::Tier2BlockNoReturnChannel).len(),
        1,
        "{diags:?}"
    );
}

/// ADR 0133 (BT-3867's I5 shape included): a block stored in a local escapes
/// however the local is used later, `value` sends included, in every context;
/// one diagnostic per block, at its first write.
#[test]
fn stored_block_is_an_error_however_it_is_used() {
    for body in [
        "b := [t := t + 1]\nb value\nt",
        "b := [:n | t := t + n]\nb value: 2\nt",
        "b := [:n :m | t := t + n + m]\nb value: 1 value: 2\nt",
        "b := [:n | t := t + n]\nb value: 1; value: 2\nt",
        "b := [t := t + 1. t]\nr := b value\n#[r, t]",
        "b := [t := t + 1. t]\n^b value",
        "b := [t := t + 1]\n#(1) do: [:e | b value]\nt",
        "b := [t := t + 1]\nb",
        "b := [t := t + 1]\nCvA ap: b\nt",
        "b := [:x | t := t + x]\n#(1, 2) do: b\nt",
        // Replaced or shadowed later: storing it was the escape.
        "b := [t := t + 1]\nb := [0]\nb value\nt",
        "b := [t := t + 1]\n#(1, 2) do: [:b | b printString]\nt",
        // Bound inside a block.
        "#(1) do: [:e | b := [t := t + 1]. b value]\nt",
        // The value of a conditional.
        "b := 4 > 3 ifTrue: [[t := t + 1]] ifFalse: [[0]]\nb value\nt",
    ] {
        for src in [in_class(body), in_value(body), in_actor(body)] {
            let diags = adr0131_diagnostics(&src);
            let s6 = of_category(&diags, DiagnosticCategory::Tier2BlockNoReturnChannel);
            assert_eq!(s6.len(), 1, "{src}: {diags:?}");
            assert!(
                s6[0]
                    .message
                    .starts_with("`t` is assigned in a block stored in `b`")
                    || s6[0].message.contains("returned from `probe`"),
                "{src}: {}",
                s6[0].message
            );
        }
    }
}

/// ADR 0133 retires the actor self-send exemption (BT-912/BT-3755): a block
/// passed to any method of the actor's own class escapes, whatever the callee
/// does with it, and so does every near miss the exemption used to reject.
#[test]
fn former_actor_exemptions_and_their_near_misses_are_errors() {
    // The former exemptions.
    for callee in [
        "  sealed ap: b => b value",
        "  sealed ap: b => b value: 5",
        "  sealed ap: b =>\n    b value\n    b value",
        "  sealed ap: b => #(1, 2) do: b",
        "  sealed ap: b => self target: b\n\n  sealed target: c => c value",
    ] {
        assert_eq!(section6_errors(&actor_calling("", callee)), 1, "{callee}");
    }
    assert_eq!(
        section6_errors(&actor_calling("sealed ", "  ap: b => b value")),
        1
    );
    // The near misses, each probed in an actor instance method on the debug
    // build (BT-3745): each answers 0 (write dropped) or raises.
    for body in [
        // Self-send: stored block argument.
        "b := [t := t + 1]\nself ap: b\nt",
        "b := [t := t + 1]\nself ap: (b)\nt",
        // Self-send: parenthesized block argument.
        "self ap: ([t := t + 1])\nt",
        // Self-send: write-only block (not a captured mutation).
        "self ap: [t := 5]\nt",
        // Self-send: `super`, a cascade, or not at the method's top level.
        "super ap: [t := t + 1]\nt",
        "self ap: [t := t + 1]; yourself\nt",
        "4 > 3 ifTrue: [self ap: [t := t + 1]]\nt",
        "#(1, 2) do: [:e | self ap: [t := t + e]]\nt",
        "x := (self ap: [t := t + 1. 2]) + 1\n#[x, t]",
        // Stored block: folded by a collection HOM.
        "b := [:x | t := t + x]\n#(1, 2) do: b\nt",
        "b := [:x | t := t + x]\n#(1, 2) collect: b\nt",
        // Stored block: parenthesized receiver.
        "b := [t := t + 1]\n(b) value\nt",
        "b := [:n | t := t + n]\n(b) value: 1; value: 2\nt",
        // Stored block: `value` not as a method-body statement.
        "b := [t := t + 1. 7]\nr := b value\n#[r, t]",
        "b := [:n | t := t + n]\n#[b value: 3, t]",
        "b := [:n | t := t + n]\nx := 10 + (b value: 1)\n#[x, t]",
        "b := [t := t + 1]\n#(1) do: [:e | b value]\nt",
        // Stored block: bound inside a block, or write-only.
        "#(1) do: [:e | b := [t := t + 1]. b value]\nt",
        "b := [t := 5]\nb value\nt",
    ] {
        let src = in_actor(body);
        let diags = adr0131_diagnostics(&src);
        assert_eq!(
            of_category(&diags, DiagnosticCategory::Tier2BlockNoReturnChannel).len(),
            1,
            "{body}: {diags:?}"
        );
    }
}

// ---------------------------------------------------------------------------
// BT-3755 (retired by ADR 0133): an actor self-send is an escape, whatever the
// callee does
// ---------------------------------------------------------------------------

/// An actor whose `probe` self-sends `ap:` a block writing `t`, with `callee`
/// (the text of zero or more methods, at class-body indentation) as the
/// rest of the class and `modifiers` before `Actor subclass:`.
fn actor_calling(modifiers: &str, callee: &str) -> String {
    format!(
        "Actor subclass: Base\n  inherited: b => b value\n\n{modifiers}Actor subclass: Ac\n  state: n = 0\n\n{callee}\n\n  probe =>\n    t := 0\n    self ap: [t := t + 1]\n    t\n"
    )
}

fn section6_errors(src: &str) -> usize {
    of_category(
        &adr0131_diagnostics(src),
        DiagnosticCategory::Tier2BlockNoReturnChannel,
    )
    .len()
}

/// The callee shapes BT-3755's exemption kept (a `sealed` same-class method,
/// or a method of a `sealed` class, whose every use of the parameter is a
/// direct `value` send as a body statement, assignment right-hand side or `^`
/// value): ADR 0133 makes each an escape.
#[test]
fn section6_actor_self_send_to_a_former_threading_callee_is_an_error() {
    for callee in [
        "  sealed ap: b => b value",
        "  sealed ap: b => b value: 5",
        "  sealed ap: b => ^b value",
        "  sealed ap: b =>\n    r := b value\n    r",
        "  sealed ap: b =>\n    b value\n    b value",
        "  sealed ap: b =>\n    b value: 1; value: 2",
        // A parameter that is never used is never invoked, so nothing is lost.
        "  sealed ap: b => 7",
        // A `do:` loop assigning the invocation to a local bound before it.
        "  sealed ap: b =>\n    last := nil\n    #(1, 2) do: [:e | last := b value: e]\n    last",
        // The callable of an opaque-callable collection HOM (ADR 0128), as a
        // statement, an operand, or inside a conditional or `to:do:` body.
        "  sealed ap: b => #(1, 2) do: b",
        "  sealed ap: b => (#(1, 2) collect: b) size",
        "  sealed ap: b => #(1, 2) inject: 0 into: b",
        "  sealed ap: b =>\n    4 > 3 ifTrue: [#(1) do: b]\n    nil",
        "  sealed ap: b =>\n    1 to: 2 do: [:i | #(1) do: b]\n    nil",
        "  sealed ap: b =>\n    [(#(1) count: b) > 5] whileTrue: [nil]\n    nil",
        // Passed on to another sealed callee that threads it.
        "  sealed ap: b => self target: b\n\n  sealed target: c => c value",
        "  sealed ap: b =>\n    r := self target: b\n    r\n\n  sealed target: c => ^c value",
    ] {
        assert_eq!(section6_errors(&actor_calling("", callee)), 1, "{callee}");
    }
    let two = "Actor subclass: Ac\n  sealed ap: a with: b => b value\n\n  probe =>\n    t := 0\n    self ap: 1 with: [t := t + 1]\n    t\n";
    assert_eq!(section6_errors(two), 1);
}

/// Each of these answered a wrong value or raised before BT-3755 (probed on
/// the debug build: the write was dropped, or `stateful_block_dispatch` / a
/// `perform:` arity error was raised), and is a compile error until the
/// callee-side `{Result, StateAcc}` protocol (BT-3742) lets a callee hand the
/// write back. Two are conservative rather than probed wrong: a callee that
/// passes the block on to another same-class callee (BT-3755) is rejected
/// only because the target does not thread it, and an overridable callee, which is
/// only wrong when a subclass overrides it. Since ADR 0133 (BT-3902) the §6
/// check rejects every such send whatever the callee does.
#[test]
fn section6_actor_self_send_to_a_non_threading_callee_is_an_error() {
    for (modifiers, callee) in [
        // Invoked inside a loop, conditional, operand or another block.
        ("", "  sealed ap: b => #(1) do: [:x | b value]"),
        ("", "  sealed ap: b => 4 > 3 ifTrue: [b value]"),
        ("", "  sealed ap: b => (b value) + 1"),
        ("", "  sealed ap: b =>\n    f := [b value]\n    f value"),
        ("", "  sealed ap: b =>\n    x := (b value) + 1\n    x"),
        // Stored, returned, passed on or used as an argument.
        ("", "  sealed ap: b =>\n    self.n := b\n    nil"),
        ("", "  sealed ap: b => b"),
        ("", "  sealed ap: b => self inherited: b"),
        ("", "  sealed ap: b => self ap: b"),
        (
            "",
            "  sealed ap: b => self target: b\n\n  target: c => c value",
        ),
        (
            "",
            "  sealed ap: b => self target: b\n\n  sealed target: c => #(1) do: [:e | c value]",
        ),
        (
            "",
            "  sealed ap: b => self target: b\n\n  sealed target: c => self ap: c",
        ),
        (
            "",
            "  sealed ap: b => self target: b with: b\n\n  sealed target: c with: d => c value",
        ),
        // A loop body that does not assign the invocation to a prior local,
        // or does more with the block (the bare `do:` is probed: the write is
        // dropped).
        ("", "  sealed ap: b => #(1, 2) do: [:e | b value: e]"),
        (
            "",
            "  sealed ap: b =>\n    #(1, 2) do: [:e | r := b value: e]\n    nil",
        ),
        (
            "",
            "  sealed ap: b =>\n    last := nil\n    #(1, 2) do: [:e | last := (b value: e) + 1]\n    last",
        ),
        (
            "",
            "  sealed ap: b =>\n    last := nil\n    #(1, 2) collect: [:e | last := b value: e]\n    last",
        ),
        (
            "",
            "  sealed ap: b =>\n    last := nil\n    1 to: 2 do: [:e | last := b value: e]\n    last",
        ),
        (
            "",
            "  sealed ap: b =>\n    last := nil\n    #(1, 2) do: [:e | last := b value: e. b value]\n    last",
        ),
        // The callable of a collection HOM from a closure, a loop or fold
        // body, or an argument position the opaque fold does not cover.
        ("", "  sealed ap: b =>\n    f := [#(1) do: b]\n    f value"),
        ("", "  sealed ap: b => #(1) do: [:e | #(2) do: b]"),
        ("", "  sealed ap: b => #(1) collect: [:e | #(2) do: b]"),
        ("", "  sealed ap: b => #(1) do: [:e | e] separatedBy: b"),
        ("", "  sealed ap: b => self.n sort: b"),
        ("", "  sealed ap: b => #(1) do: (b)"),
        ("", "  sealed ap: b => #(1) do: b; yourself"),
        ("", "  sealed ap: b => b value: b"),
        ("", "  sealed ap: b =>\n    b := b value\n    b"),
        // Overridable: an actor self-send late-binds, and a subclass override
        // is compiled with its parameter as a plain block (probed: raises).
        ("", "  ap: b => b value"),
        // Not defined by this class: unknown or class-side.
        ("", "  other: b => b value"),
        ("", "  class ap: b => b value"),
    ] {
        assert_eq!(
            section6_errors(&actor_calling(modifiers, callee)),
            1,
            "{modifiers}{callee}"
        );
    }
    // A callee defined by a superclass is not the class's own method, even
    // when the superclass is in the same module and sealed.
    let inherited = "Actor subclass: Parent\n  sealed ap: b => b value\n\nParent subclass: Ac\n  probe =>\n    t := 0\n    self ap: [t := t + 1]\n    t\n";
    assert_eq!(section6_errors(inherited), 1);
    // The second parameter is the one that must thread.
    let second = "Actor subclass: Ac\n  sealed ap: a with: b => #(1) do: [:x | b value]\n\n  probe =>\n    t := 0\n    self ap: 1 with: [t := t + 1]\n    t\n";
    assert_eq!(section6_errors(second), 1);
}

/// A standalone `Ac >> probe` method's self-send of a writing block is a §6
/// error like any other (BT-3755): no callee shape threads such a block.
#[test]
fn section6_standalone_method_actor_self_send_is_an_error() {
    let src = "Actor subclass: Ac\n  sealed ap: b => b value\n\nAc >> probe =>\n  t := 0\n  self ap: [t := t + 1]\n  t\n";
    assert_eq!(section6_errors(src), 1);
}

/// ADR 0133 Phase 1 (BT-3902): the inert `*.bt.rejected` fixtures under
/// `stdlib/test/fixtures/` hold the escaping-block shapes as whole programs
/// over class, value-type and actor methods: the ADR 0132 §6 inventory
/// (I1-I4, I6-I8, formerly the `PIN-BUG BT-3865` pending fixtures), BT-3867's
/// stored-block `value` shape (I5) and BT-3755's former actor self-send
/// exemptions. ADR 0133 makes each a permanent compile error, so the files
/// never compile (the stdlib runner discovers only `.bt`); this test is their
/// assertion. Every method not named `callee*` is rejected with exactly one
/// escaping-block diagnostic, at an assignment inside it (`… is assigned in a
/// block …`); no `callee*` method carries any ADR 0131 threading diagnostic.
#[test]
fn adr0133_rejected_fixtures_report_the_escaping_assignment() {
    let root = beamtalk_workspace::cargo_workspace_root!().join("stdlib/test/fixtures");
    let mut names: Vec<String> = std::fs::read_dir(&root)
        .expect("fixtures directory")
        .filter_map(|entry| {
            let name = entry.ok()?.file_name().into_string().ok()?;
            name.ends_with(".bt.rejected").then_some(name)
        })
        .collect();
    names.sort();
    assert!(names.len() >= 7, "{names:?}");
    for name in names {
        let src =
            std::fs::read_to_string(root.join(&name)).unwrap_or_else(|e| panic!("{name}: {e}"));
        let module = parse_bt(&src);
        let diags = adr0131_diagnostics(&src);
        let class = &module.classes[0];
        let mut probes = 0;
        for method in class.methods.iter().chain(class.class_methods.iter()) {
            let selector = method.selector.name();
            let within = |d: &&Diagnostic| {
                method.span.start() <= d.span.start() && d.span.end() <= method.span.end()
            };
            let found: Vec<&Diagnostic> = diags.iter().filter(within).collect();
            if selector.starts_with("callee") {
                assert!(found.is_empty(), "{name}: helper `{selector}`: {found:?}");
                continue;
            }
            probes += 1;
            assert_eq!(found.len(), 1, "{name}: `{selector}`: {found:?}");
            let d = found[0];
            assert_eq!(
                d.category,
                Some(DiagnosticCategory::Tier2BlockNoReturnChannel),
                "{name}: `{selector}`"
            );
            assert!(
                d.message.contains("is assigned in a block"),
                "{name}: `{selector}`: {}",
                d.message
            );
            let at = &src[d.span.start() as usize..d.span.end() as usize];
            assert!(at.contains(":="), "{name}: `{selector}` reported at `{at}`");
        }
        assert!(probes >= 2, "{name}: {probes} probes");
    }
}

/// BT-6034 (owner-approved contract change): the `bt6034sort_comparator_*.bt.rejected`
/// fixtures hold every `sort:` comparator that used to write an outer local
/// (the `mutation_matrix_*` sort cases in actor, class and value-type methods,
/// the `actor_threading_corpus` and `adr0131do_producer_*` ones, and the Array
/// `sortWriting:`). `adr0133_rejected_fixtures_report_the_escaping_assignment`
/// already asserts one escaping-block error per method at an assignment; this
/// pins which error it is: the comparator one, with its fix.
#[test]
fn bt6034_sort_comparator_fixtures_name_the_comparator() {
    let root = beamtalk_workspace::cargo_workspace_root!().join("stdlib/test/fixtures");
    let mut names: Vec<String> = std::fs::read_dir(&root)
        .expect("fixtures directory")
        .filter_map(|entry| {
            let name = entry.ok()?.file_name().into_string().ok()?;
            (name.starts_with("bt6034sort_comparator_") && name.ends_with(".bt.rejected"))
                .then_some(name)
        })
        .collect();
    names.sort();
    assert_eq!(names.len(), 6, "{names:?}");
    let mut total = 0;
    for name in names {
        let src =
            std::fs::read_to_string(root.join(&name)).unwrap_or_else(|e| panic!("{name}: {e}"));
        let diags = adr0131_diagnostics(&src);
        assert!(!diags.is_empty(), "{name}");
        for d in &diags {
            assert_eq!(
                d.category,
                Some(DiagnosticCategory::Tier2BlockNoReturnChannel)
            );
            assert!(
                d.message.contains("used as the comparator of `sort:`"),
                "{name}: {}",
                d.message
            );
            assert!(
                d.hint
                    .as_deref()
                    .is_some_and(|h| h.contains("outside the sort")),
                "{name}: {:?}",
                d.hint
            );
        }
        total += diags.len();
    }
    // value-type 28 + class-side 28 + actor 8 (each column's `sortInIfElse` is
    // split into a true-arm and a false-arm method) + actor corpus 2 +
    // do-producer 2 + Array 2.
    assert_eq!(
        total,
        28 + 28 + 8 + 2 + 2 + 2,
        "one error per writing comparator"
    );
}

#[test]
fn section6_actor_non_self_send_is_still_an_error() {
    let diags = adr0131_diagnostics(&in_actor("CvA ap: [t := t + 1]\nt"));
    assert_eq!(
        of_category(&diags, DiagnosticCategory::Tier2BlockNoReturnChannel).len(),
        1,
        "{diags:?}"
    );
}

#[test]
fn adr0133_actor_self_send_of_a_collection_message_is_an_escaping_block() {
    // BT-3908: `self do: [...]` in an actor is a dispatched self-send to the
    // actor's own `do:`, not the inlined collection construct, so its block
    // escapes. Its write rode only the callee's ADR 0128 fold, now removed.
    for body in [
        "self do: [:x | t := t + x]\nt",
        "self inject: 0 into: [:a :x | t := a + x]\nt",
        "super collect: [:x | t := x]\nt",
    ] {
        let diags = adr0131_diagnostics(&in_actor(body));
        let found = of_category(&diags, DiagnosticCategory::Tier2BlockNoReturnChannel);
        assert_eq!(found.len(), 1, "{body}: {diags:?}");
        assert!(
            (found[0]
                .message
                .contains("is assigned in a block passed to `self ")
                || found[0]
                    .message
                    .contains("is assigned in a block passed to `super "))
                && found[0].message.contains("actor's own"),
            "{body}: {diags:?}"
        );
    }
    // Any other receiver is the inlined construct; a value type's `self do:`
    // is lowered in place too.
    for src in [
        in_actor("#(1, 2) do: [:x | t := t + x]\nt"),
        in_value("self do: [:x | t := t + x]\nt"),
    ] {
        let diags = adr0131_diagnostics(&src);
        assert!(
            of_category(&diags, DiagnosticCategory::Tier2BlockNoReturnChannel).is_empty(),
            "{src}: {diags:?}"
        );
    }
}

#[test]
fn bt3935_class_side_self_send_of_a_collection_message_is_an_escaping_block() {
    // `self do: [...]` in a class method is a dispatched send to the class's
    // own class-side `do:`, not the inlined collection construct.
    for body in [
        "self do: [:x | t := t + x]\nt",
        "self inject: 0 into: [:a :x | t := a + x]\nt",
        "super collect: [:x | t := x]\nt",
    ] {
        let diags = adr0131_diagnostics(&in_class(body));
        let found = of_category(&diags, DiagnosticCategory::Tier2BlockNoReturnChannel);
        assert_eq!(found.len(), 1, "{body}: {diags:?}");
        assert!(
            found[0].message.contains("class's own"),
            "{body}: {diags:?}"
        );
    }
    // A non-writing block and a non-self receiver stay clean.
    for body in ["self do: [:x | x]\nt", "#(1, 2) do: [:x | t := t + x]\nt"] {
        let diags = adr0131_diagnostics(&in_class(body));
        assert!(
            of_category(&diags, DiagnosticCategory::Tier2BlockNoReturnChannel).is_empty(),
            "{body}: {diags:?}"
        );
    }
}

#[test]
fn section6_class_side_self_send_has_no_return_channel() {
    let diags = adr0131_diagnostics(&in_class("self ap: [t := t + 1]\nt"));
    assert_eq!(
        of_category(&diags, DiagnosticCategory::Tier2BlockNoReturnChannel).len(),
        1,
        "{diags:?}"
    );
}

/// BT-3917: the escaping-block errors of `src`, by message.
fn ffi_escape_messages(src: &str) -> Vec<String> {
    adr0131_diagnostics(src)
        .iter()
        .filter(|d| d.message.contains("passed to Erlang"))
        .map(|d| d.message.to_string())
        .collect()
}

#[test]
fn erlang_ffi_argument_writing_block_is_an_escaping_block() {
    // ADR 0133 / BT-3917: a block literal that assigns a captured local, in
    // any argument position of an FFI send, escapes (Erlang calls it as a
    // plain fun and the write is dropped).
    for src in [
        in_class("r := (Erlang lists) map: [:x | t := t + 1. x] with: #(1)\n#[r, t]"),
        in_value("r := Erlang lists map: [:x | t := t + 1. x] with: #(1)\n#[r, t]"),
        // keyword argument in the trailing position
        in_value("r := Erlang lists foreach: [:x | t := t + x] with: #(1)\nt"),
        // the repro: the block is the init argument of a nested FFI send
        in_value(
            "b := Erlang erlang element: 1 of: (Erlang erlang make_tuple: 1 init: [:x | t := t + x])\nt",
        ),
        // parenthesized block literal
        in_value("r := Erlang lists map: ([:x | t := t + 1. x]) with: #(1)\n#[r, t]"),
    ] {
        let msgs = ffi_escape_messages(&src);
        assert_eq!(msgs.len(), 1, "{src}: {msgs:?}");
        assert!(
            msgs[0].starts_with("`t` is assigned in a block passed to Erlang `"),
            "{msgs:?}"
        );
        let diags = adr0131_diagnostics(&src);
        let hint = diags[0].hint.as_deref().unwrap_or_default();
        assert!(
            hint.contains("inject: t into:") && hint.contains("use the Erlang call's result"),
            "{hint}"
        );
    }
}

#[test]
fn erlang_ffi_argument_writing_block_nested_in_literal_is_rejected() {
    // A writing block inside a collection literal passed to FFI is an
    // escaping block too (placed in a collection literal).
    let src = in_value("r := Erlang erlang list_to_tuple: #([:x | t := t + x])\nt");
    let diags = adr0131_diagnostics(&src);
    assert_eq!(diags.len(), 1, "{diags:?}");
    assert!(
        diags[0].message.contains("`t` is assigned in a block"),
        "{diags:?}"
    );
}

#[test]
fn erlang_ffi_argument_non_writing_block_is_accepted() {
    for src in [
        in_class("r := (Erlang lists) map: [:x | x + t] with: #(1)\nr"),
        in_value("r := Erlang lists map: [:x | x + t] with: #(1)\nr"),
        // a block-local variable is not a captured write
        in_value("r := Erlang lists map: [:x | y := x + 1. y] with: #(1)\nr"),
    ] {
        assert!(adr0131_diagnostics(&src).is_empty(), "{src}");
    }
}

#[test]
fn section6_section1_constructs_are_exempt() {
    for body in [
        "#(1, 2) do: [:x | t := t + x]\nt",
        "r := #(1, 2) inject: 0 into: [:a :x | t := t + 1. a + x]\n#[r, t]",
        "r := 4 > 5 ifTrue: [2] ifFalse: [t := t + 1. 1]\n#[r, t]",
        "r := [t := t + 1. 1] on: Error do: [:e | t := t + 2. 0]\n#[r, t]",
        "[t := t + 1] ensure: [t := t + 1]\nt",
        "Result tryDo: [t := t + 1. 1]\nt",
        "[t < 3] whileTrue: [t := t + 1]\nt",
        "[t := t + 1] value\nt",
    ] {
        let src = in_class(body);
        let diags = adr0131_diagnostics(&src);
        assert!(
            of_category(&diags, DiagnosticCategory::Tier2BlockNoReturnChannel).is_empty(),
            "{body}: {diags:?}"
        );
    }
}

#[test]
fn section6_block_local_writes_do_not_count() {
    let src = in_class("r := CvA ap: [:x | s := 0. s := s + x. s]\nr");
    assert!(adr0131_diagnostics(&src).is_empty());
}

#[test]
fn section6_nested_write_makes_the_outer_block_a_tier2_value() {
    // The `do:` is inlined into the outer block, so its write to `t` is the
    // outer block's write, which `ap:` cannot return.
    let src = in_class("CvA ap: [#(1, 2) do: [:x | t := t + x]]\nt");
    let diags = adr0131_diagnostics(&src);
    assert_eq!(
        of_category(&diags, DiagnosticCategory::Tier2BlockNoReturnChannel).len(),
        1,
        "{diags:?}"
    );
}

// ---------------------------------------------------------------------------
// The retired position check: operand errors
// ---------------------------------------------------------------------------

#[test]
fn operand_position_is_an_error_naming_construct_and_position() {
    // o1's operand shape with a construct that is not a producer: a `value:`
    // sent to a block literal whose block the producer cannot lower (an
    // `on:do:` is one since BT-3817, ADR 0131 Phase 3b, a unary `value` since
    // BT-3841 and a `value:` whose block it can lower since BT-4263).
    let src = in_class(&format!(
        "{NON_PRODUCER_VALUE_PRELUDE}r := ({NON_PRODUCER_VALUE}) + 1\n#[r, t]"
    ));
    let diags = adr0131_diagnostics(&src);
    let p0 = value_send_errors(&diags);
    assert_eq!(p0.len(), 1, "{diags:?}");
    let d = p0[0];
    assert_eq!(d.severity, Severity::Error);
    assert_eq!(
        d.message.as_str(),
        "`value:` writes outer local `t`, but as the receiver of a message in a class \
         method the write is not threaded back (BT-3913)"
    );
    assert!(
        d.hint
            .as_deref()
            .is_some_and(|h| h.contains("statement of its own")),
        "{d:?}"
    );
}

/// BT-5996 (BT-5972 follow-up): a threading construct as the receiver of a
/// dictionary fold or a counted loop, or as the limit or step of a counted
/// loop, is rejected here, in every method context. Codegen therefore never
/// sees these shapes from a real program: the carrier-as-value guard in the
/// loop lowerings is reached only by the codegen-level tests that bypass this
/// check (`repl_local_producer.rs`).
#[test]
fn a_threading_receiver_of_a_dictionary_fold_or_counted_loop_is_rejected() {
    let dict = "(#(1, 2) inject: #{} into: [:acc :x | u := u + 1. acc at: x put: x])";
    let int = "(#(1, 2) inject: 0 into: [:a :x | u := u + 1. a + x])";
    for stmt in [
        format!("{dict} keysAndValuesDo: [:k :v | t := t + v]"),
        format!("{dict} doWithKey: [:k :v | t := t + v]"),
        format!("{dict} do: [:v | t := t + v]"),
        format!("{int} timesRepeat: [t := t + 1]"),
        format!("{int} to: 5 do: [:i | t := t + i]"),
        format!("1 to: {int} do: [:i | t := t + i]"),
        format!("1 to: {int} by: 2 do: [:i | t := t + i]"),
    ] {
        let body = format!("u := 0\n{stmt}\n#[t, u]");
        for src in [in_class(&body), in_value(&body), in_actor(&body)] {
            let diags = adr0131_diagnostics(&src);
            let errors = of_category(&diags, DiagnosticCategory::UnthreadedLocalWrite);
            assert_eq!(errors.len(), 1, "{src}: {diags:?}");
            assert!(
                errors[0].message.contains("(BT-3913)"),
                "{src}: {:?}",
                errors[0]
            );
        }
    }
}

/// BT-5996: in an actor method the same receivers are rejected in a nested
/// frame (a loop body) with the message they get at the top; class and
/// value-type methods accept them there (`bt5996fold_receivers_test.bt`).
#[test]
fn a_threading_dictionary_fold_or_counted_loop_receiver_in_an_actor_loop_body_is_rejected() {
    let dict = "(#(1, 2) inject: #{} into: [:acc :x | u := u + 1. acc at: x put: x])";
    let int = "(#(1, 2) inject: 0 into: [:a :x | u := u + 1. a + x])";
    for stmt in [
        format!("#(1, 2) do: [:j | {dict} keysAndValuesDo: [:k :v | t := t + v]]"),
        format!("#(1, 2) do: [:j | {int} timesRepeat: [t := t + 1]]"),
    ] {
        let src = in_actor(&format!("u := 0\n{stmt}\n#[t, u]"));
        let diags = adr0131_diagnostics(&src);
        let errors = of_category(&diags, DiagnosticCategory::UnthreadedLocalWrite);
        assert_eq!(errors.len(), 1, "{src}: {diags:?}");
        assert!(
            errors[0]
                .message
                .contains("as the receiver of a message in an actor method")
                && errors[0].message.contains("(BT-3913)"),
            "{src}: {:?}",
            errors[0]
        );
    }
}

#[test]
fn statement_and_producer_assign_rhs_are_accepted() {
    // o11, s3, s5, s8.
    for body in [
        "4 =:= 5 ifFalse: [t := t + 1]\na := t\n[t := t + 1] ensure: [nil]\n#[a, t]",
        "r := #(1, 2) inject: 0 into: [:a :x | t := t + 1. a + x]\n#[r, t]",
        "r := 4 =:= 5 ifTrue: [2] ifFalse: [t := t + 1. 1]\n#[r, t]",
        "#(1, 2) do: [:x | t := t + x]\nt",
    ] {
        for src in [in_class(body), in_value(body), in_actor(body)] {
            let diags = adr0131_diagnostics(&src);
            assert!(diags.is_empty(), "{src}: {diags:?}");
        }
    }
}

#[test]
fn a_returned_do_inside_a_block_is_accepted_in_class_and_value_methods() {
    // BT-3796 made `do:` a producer whose closed form answers the
    // `{nil, StateAcc}` carrier in class and value-type methods.
    //
    // BT-3738 (ADR 0131 Phase 3): the arm of a conditional is a `BranchArm`
    // frame whose statements are producer sites, so `c ifTrue: [^xs do: ...]`
    // is lowered as a producer and answers `nil`.
    let in_arm = "c ifTrue: [^#(1, 2) do: [:x | t := t + x]]\nt";
    for src in [in_class(in_arm), in_value(in_arm), in_actor(in_arm)] {
        assert!(adr0131_diagnostics_with(&src, &["c"]).is_empty(), "{src}");
    }
    //
    // BT-3817 (ADR 0131 Phase 3b): the protected body, handler and cleanup of an
    // `on:do:`/`ensure:` that is a producer are `BranchArm` frames too, so a
    // `^xs do: [...]` in one is lowered the same way.
    for body in [
        "[^#(1, 2) do: [:x | t := t + x]] on: Error do: [:e | nil]\nt",
        "[nil] on: Error do: [:e | ^#(1, 2) do: [:x | t := t + x]]\nt",
        "[nil] ensure: [^#(1, 2) do: [:x | t := t + x]]\nt",
    ] {
        for src in [in_class(body), in_value(body), in_actor(body)] {
            let diags = adr0131_diagnostics_with(&src, &["c"]);
            assert!(diags.is_empty(), "{src}: {diags:?}");
        }
    }
    let keyed = "c ifTrue: [^#{#a => 1} keysAndValuesDo: [:k :v | t := t + v]]\nt";
    for src in [in_class(keyed), in_value(keyed)] {
        assert!(adr0131_diagnostics_with(&src, &["c"]).is_empty(), "{src}");
    }
    //
    // BT-3813: in any other closure (a `detect:ifNone:` handler; a `sort:` comparator is rejected, BT-6034)
    // codegen lowers the `^` value through the producer with the `Discard`
    // tail (`nlr_return_construct_value`), so the position check accepts a
    // `do:`-family loop there in class and value-type methods (the BUnit pins
    // are `doReturnedInClosure` and friends in `adr0131do_producer_test.bt`).
    // An actor method keeps the error except for conditionals.
    for body in [
        "#(1) detect: [:y | y > c] ifNone: [^#(1, 2) do: [:x | t := t + x]]\nt",
        "#(1) detect: [:y | y > c] ifNone: [^(#{#a => 1} do: [:x | t := t + x])]\nt",
        "#(1) detect: [:y | y > c] ifNone: [^#{#a => 1} keysAndValuesDo: [:k :v | t := t + v]]\nt",
    ] {
        for src in [in_class(body), in_value(body)] {
            let diags = adr0131_diagnostics_with(&src, &["c"]);
            assert!(diags.is_empty(), "{src}: {diags:?}");
        }
        let src = in_actor(body);
        let diags = adr0131_diagnostics_with(&src, &["c"]);
        assert!(
            !of_category(&diags, DiagnosticCategory::UnthreadedLocalWrite).is_empty(),
            "{src}: {diags:?}"
        );
    }
}

#[test]
fn a_loop_nested_in_an_actor_fold_through_a_closure_is_rejected() {
    // BT-3796: codegen's `in_fold_frame` crosses a closure between a fold and a
    // nested loop, as `local_producer_sites` does (the validator's
    // `frame_sites` stop being all frames there), so the nested loop is not a
    // frame site. In an actor it is a position-check error and so never
    // reaches the narrowing; the agreement test's closure two-level FRAMES
    // pin that the two sides agree on the rest.
    //
    // ADR 0131 Phase 3c (BT-3822): an arm between the two is a `BranchArm`
    // frame now (the conditional is a producer in the fold body), so the loop in
    // it is a frame site in every context: `armLoopInFoldStatement` and
    // `armLoopInFoldAssigned` in `adr0131loop_body_producer_test.bt` pin the
    // answers. BT-4263: so is an evaluated block with arguments (the arm that
    // always runs, `argFoldLoopInBlock` in adr0131eval_block_test.bt), so the
    // closure here is a block passed to a user method.
    let body = "r := 0\n#(1, 2) do: [:k | self ap: [1 to: 2 do: [:i | r := #(1, 2) inject: 0 into: [:a :x | t := t + x. a + x]]]]\n#[t, r]";
    assert!(
        !adr0131_diagnostics(&in_actor(body)).is_empty(),
        "an actor accepted {body}"
    );
    for body in [
        "r := 0\n#(1, 2) do: [:k | [:z | 1 to: 2 do: [:i | r := #(1, 2) inject: 0 into: [:a :x | t := t + x. a + x]]] value: k]\n#[t, r]",
        "r := 0\n#(1, 2) do: [:k | k > 0 ifTrue: [1 to: 2 do: [:i | r := #(1, 2) inject: 0 into: [:a :x | t := t + x. a + x]]]]\n#[t, r]",
        "#(1, 2) do: [:k | k > 0 ifTrue: [1 to: 2 do: [:i | t := t + 1]]]\nt",
        "#(1, 2) do: [:k | k > 0 ifTrue: [1 to: 2 do: [:i | #(1, 2) do: [:x | t := t + x]]]]\nt",
    ] {
        for src in [in_class(body), in_value(body), in_actor(body)] {
            assert!(adr0131_diagnostics(&src).is_empty(), "{src}");
        }
    }
}

#[test]
fn do_assignment_is_accepted_in_every_context() {
    // `r := coll do: [...]` dropped the write in class and value-type methods
    // and worked in an actor method. ADR 0131 Phase 2c (BT-3796) makes `do:` a
    // local-threading producer (`producer_body_arg_index`), so it is accepted
    // in every context; the BUnit pins are `doAsAssignedValue` and friends in
    // `adr0131do_producer_test.bt`.
    let body = "r := #(1, 2) do: [:x | t := t + x]\nt";
    for src in [in_class(body), in_value(body), in_actor(body)] {
        assert!(adr0131_diagnostics(&src).is_empty(), "{src}");
    }
}

#[test]
fn nested_assignment_crossing_a_block_is_an_error() {
    // An assignment inside a loop body whose construct writes a method-level
    // local needs the loop to thread it on. A construct that is not a
    // local-threading producer in the body keeps the error: an actor's fold
    // frame does not lower a value-bearing site (`is_actor_fold_value_site`).
    let body = "r := 0\n#(1, 2) do: [:x | r := [:v | t := t + v] value: x]\n#[r, t]";
    let diags = adr0131_diagnostics(&in_actor(body));
    let p0 = value_send_errors(&diags);
    assert_eq!(p0.len(), 1, "{diags:?}");
    assert!(
        p0[0].message.contains("inside a block"),
        "{}",
        p0[0].message
    );
    // BT-4263: a class or value-type `do:` frame lowers it (the `value:` is a
    // producer there like a conditional is).
    for src in [in_class(body), in_value(body)] {
        assert!(adr0131_diagnostics(&src).is_empty(), "{src}");
    }
}

#[test]
fn a_conditional_assigned_in_a_loop_body_is_a_producer_in_class_and_value_methods() {
    // ADR 0131 Phase 3c (BT-3822): the conditional is a local-threading
    // producer at the assignment's whole value in a loop body
    // (`conditionalAssignedInDoBody` in adr0131loop_body_producer_test.bt). An
    // actor's fold frame does not lower a value-bearing site
    // (`is_actor_fold_value_site`), so the actor keeps the error.
    let body =
        "r := 0\n#(1, 2) do: [:x | r := x > 1 ifTrue: [t := t + x. 1] ifFalse: [0]]\n#[r, t]";
    for src in [in_class(body), in_value(body)] {
        assert!(adr0131_diagnostics(&src).is_empty(), "{src}");
    }
    assert!(!adr0131_diagnostics(&in_actor(body)).is_empty());
}

#[test]
fn nested_assignment_of_block_local_is_accepted() {
    // vt_threading_constructs_test.bt `branchNestedAssign:`: the construct only
    // writes locals of its own branch block, so it threads in that frame.
    let src = in_value(
        "4 > 3 ifTrue: [\n  n := 0\n  r := #(1, 2) collect: [:i | n := n + 1. i * 2]\n  t := r size + n\n]\nt",
    );
    let diags = adr0131_diagnostics(&src);
    assert!(diags.is_empty(), "{diags:?}");
}

#[test]
fn detect_if_none_handler_write_is_a_producer_everywhere() {
    // s2: a verifier panic (class), unbound `State` (value) or a silently
    // dropped write (actor) before BT-3745. ADR 0131 Phase 2c (BT-3794): the
    // fold packs the `ifNone:` handler's writes with its search block's, so a
    // handler-writing `detect:ifNone:` is a producer at every method-body
    // operand site and a statement, in every method context.
    for body in [
        "r := #(1, 2) detect: [:x | x > 5] ifNone: [t := t + 1. 0]\n#[r, t]",
        "#(1, 2) detect: [:x | x > 5] ifNone: [t := t + 1]\nt",
        "^(#(1, 2) detect: [:x | x > 5] ifNone: [t := t + 1. 0]) + t",
        "r := t + (#(1, 2) detect: [:x | x > 5] ifNone: [t := t + 1. 0])\n#[r, t]",
        "#(1, 2) detect: [:x | t := t + 1. x > 5] ifNone: [t := t + 10. 0]\nt",
        "u := 0\nr := #(1) detect: [:x | t := t + 1. false] ifNone: [u := 1. 0]\n#[r, t, u]",
        "u := 0\nr := (#(1) detect: [:x | t := t + 1. false] ifNone: [u := 1. 0]) + 1\n#[r, t, u]",
    ] {
        for src in [in_class(body), in_value(body), in_actor(body)] {
            let diags = adr0131_diagnostics(&src);
            assert!(diags.is_empty(), "{src}: {diags:?}");
        }
    }
    // BT-3841: also an assignment in an arm; ADR 0133 Phase 3 (BT-3911): in an
    // actor method too, where the fold was measured wrong until its frames
    // lowered a `detect:ifNone:` like any other fold.
    let arm = "true ifTrue: [r := #(1, 2) detect: [:x | x > 5] ifNone: [t := t + 1. 0]]\nt";
    for src in [in_class(arm), in_value(arm), in_actor(arm)] {
        let diags = adr0131_diagnostics(&src);
        assert!(diags.is_empty(), "{src}: {diags:?}");
    }
}

#[test]
fn detect_if_none_handler_write_in_a_counted_loop_body_is_a_producer_in_every_context() {
    // BT-3822 review: a handler that writes an outer local inside a
    // direct-params `to:do:` must never be a silently dropped write or a leaked
    // tuple. BT-3841 lowers it for a class or value-type method (the loop body
    // is a producer frame there); ADR 0133 Phase 3 (BT-3911, closing BT-3861)
    // lowers it in an actor method too.
    let body = "t := 0\nn := 0\n1 to: 3 do: [:i |\n  n := n + 1\n  \
                #(1, 2) detect: [:e | e > 5] ifNone: [t := t + 1]\n]\n#[t, n]";
    for src in [in_class(body), in_value(body), in_actor(body)] {
        let diags = adr0131_diagnostics(&src);
        assert!(diags.is_empty(), "{src}: {diags:?}");
    }
}

/// BT-4059: redundant parentheses around a send operand are transparent — the
/// analysis runs on the tree with them peeled (`ast::normalize`), so a
/// parenthesised block argument or receiver is the literal block it wraps, and
/// gets exactly the bare form's verdict in every method context. These rows
/// once pinned the parenthesised form as a block value (§6) or an unpacked
/// search block (BT-3794); BT-4091 found codegen rejecting them.
#[test]
fn parenthesised_block_operands_analyse_like_bare_ones() {
    let verdict = |src: &str| -> Vec<(Option<DiagnosticCategory>, String)> {
        adr0131_diagnostics(src)
            .into_iter()
            .map(|d| (d.category, d.message.to_string()))
            .collect()
    };
    for (parenthesised, bare) in [
        (
            "#(1, 2) detect: ([:x | x > 5]) ifNone: [t := 7]\nt",
            "#(1, 2) detect: [:x | x > 5] ifNone: [t := 7]\nt",
        ),
        (
            "r := #(1, 2) detect: ([:x | x > 5]) ifNone: [t := t + 1. 0]\n#[r, t]",
            "r := #(1, 2) detect: [:x | x > 5] ifNone: [t := t + 1. 0]\n#[r, t]",
        ),
        (
            "r := t + (#(1, 2) detect: ([:x | x > 5]) ifNone: [t := t + 1. 0])\n#[r, t]",
            "r := t + (#(1, 2) detect: [:x | x > 5] ifNone: [t := t + 1. 0])\n#[r, t]",
        ),
        (
            "#(1, 2) detect: ([:x | t := t + 1. x > 5]) ifNone: [t := t + 10. 0]\nt",
            "#(1, 2) detect: [:x | t := t + 1. x > 5] ifNone: [t := t + 10. 0]\nt",
        ),
        (
            "d := #{#a => 1}\nr := d at: #k ifAbsent: ([t := t + 1. 0])\n#[r, t]",
            "d := #{#a => 1}\nr := d at: #k ifAbsent: [t := t + 1. 0]\n#[r, t]",
        ),
        (
            "d := #{#a => 1}\n#(1, 2) do: [:x | d at: x ifAbsent: ([t := t + 1. 0])]\nt",
            "d := #{#a => 1}\n#(1, 2) do: [:x | d at: x ifAbsent: [t := t + 1. 0]]\nt",
        ),
        (
            "d := #{#a => 1}\nr := d at: #k ifPresent: ([:v | t := t + v. 0])\n#[r, t]",
            "d := #{#a => 1}\nr := d at: #k ifPresent: [:v | t := t + v. 0]\n#[r, t]",
        ),
        ("([t := t + 1]) value\nt", "[t := t + 1] value\nt"),
        ("(([t := t + 1])) value\nt", "[t := t + 1] value\nt"),
        (
            "([t := t + 1. 1]) on: Error do: [:e | 0]\nt",
            "[t := t + 1. 1] on: Error do: [:e | 0]\nt",
        ),
        (
            "([t := t + 1. t < 3]) whileTrue: [nil]\nt",
            "[t := t + 1. t < 3] whileTrue: [nil]\nt",
        ),
        (
            "#(1, 2) do: ([:k | t := t + 1])\nt",
            "#(1, 2) do: [:k | t := t + 1]\nt",
        ),
        (
            "1 to: 2 do: ([:k | t := t + 1])\nt",
            "1 to: 2 do: [:k | t := t + 1]\nt",
        ),
        ("self ap: ([t := t + 1])\nt", "self ap: [t := t + 1]\nt"),
        (
            "b := [t := t + 1]\n(b) value\nt",
            "b := [t := t + 1]\nb value\nt",
        ),
    ] {
        for (p, b) in [
            (in_class(parenthesised), in_class(bare)),
            (in_value(parenthesised), in_value(bare)),
            (in_actor(parenthesised), in_actor(bare)),
        ] {
            assert_eq!(verdict(&p), verdict(&b), "{p}");
        }
    }
    // The REPL threads its bindings map either way.
    let known = ["t"];
    let ok = adr0131_diagnostics_with(
        "r := #(1, 2) detect: ([:x | x > 5]) ifNone: [t := t + 1. 0]\n",
        &known,
    );
    assert!(ok.is_empty(), "{ok:?}");
}

#[test]
fn repl_conditional_receiver_keeps_the_error() {
    let known = ["t"];
    // REPL o4: receiver position. A local-threading producer since BT-3795
    // (ADR 0131 Phase 2d); a conditional's receiver is not a site, and keeps
    // the diagnostic.
    let diags = adr0131_diagnostics_with("(#(1, 2) collect: [:x | t := t + x]) size\n", &known);
    assert!(diags.is_empty(), "{diags:?}");
    let diags = adr0131_diagnostics_with(
        "(#(1, 2) collect: [:x | t := t + x]) isEmpty ifTrue: [0]\n",
        &known,
    );
    let p0 = of_category(&diags, DiagnosticCategory::UnthreadedLocalWrite);
    assert_eq!(p0.len(), 1, "{diags:?}");
    assert!(p0[0].message.contains("in a top-level expression"));
    // REPL s2 works: detect:ifNone: RHS.
    let ok = adr0131_diagnostics_with(
        "r := #(1, 2) detect: [:x | x > 5] ifNone: [t := t + 1. 0]\n",
        &known,
    );
    assert!(ok.is_empty(), "{ok:?}");
}

// ---------------------------------------------------------------------------
// The ADR 0131 probe matrix (stdlib/test/adr0131local_rebind_test.bt)
// ---------------------------------------------------------------------------

// ---------------------------------------------------------------------------
// ADR 0131 Phase 4 (BT-3750): `Result tryDo:` as a local-threading producer
// ---------------------------------------------------------------------------

#[test]
fn try_do_is_a_producer_in_every_position_of_every_method_context() {
    for body in [
        // statement, last expression, assignment value, operand
        "Result tryDo: [t := t + 1. 1]\nt",
        "Result tryDo: [t := t + 1. 1]",
        "r := Result tryDo: [t := t + 1. 1]\n#[r isOk, t]",
        "r := (Result tryDo: [t := t + 1. 1]) valueOr: 0\n#[r, t]",
        "r := t + ((Result tryDo: [t := t + 1. 1]) valueOr: 0)\n#[r, t]",
        // a write-only block, two locals, and a nested producer
        "Result tryDo: [t := 5]\nt",
        "Result tryDo: [t := t + 1. u := u + 1. 1]\n#[t, u]",
        "Result tryDo: [#(1, 2) do: [:x | t := t + x]. t]\nt",
        // in the frames of other producers
        "#(1, 2) do: [:k | Result tryDo: [t := t + k. 1]]\nt",
        "(t < 3) ifTrue: [Result tryDo: [t := t + 1. 1]]\nt",
        "[Result tryDo: [t := t + 1. 1]] on: Error do: [:e | 0]\nt",
    ] {
        let body = format!("u := 0\n{body}");
        for src in [in_class(&body), in_value(&body), in_actor(&body)] {
            let diags = adr0131_diagnostics(&src);
            assert!(diags.is_empty(), "{src}: {diags:?}");
        }
    }
}

#[test]
fn try_do_that_is_not_a_producer_keeps_an_error() {
    // A `tryDo:` whose Tier 2 block reaches the arity-0 native raises, so
    // wherever the producer does not lower it the write is a compile error:
    // inside a closure, as the argument of a send that does not sequence its
    // operands, and on a receiver other than the `Result` class.
    for body in [
        "CvA ap: [Result tryDo: [t := t + 1. 1]]\nt",
        "r := Set tryDo: [t := t + 1. 1]\nt",
    ] {
        for src in [in_class(body), in_value(body)] {
            let diags = adr0131_diagnostics(&src);
            assert!(
                diags.iter().any(|d| d.severity == Severity::Error),
                "{src}: {diags:?}"
            );
        }
    }
}

#[test]
fn a_try_do_sent_to_another_receiver_takes_the_ordinary_section6_path() {
    // Only `Result tryDo:` is a §1 construct. An actor's own `tryDo:` taking
    // the block is a plain `self` send, so the block escapes (ADR 0133),
    // whatever the callee does with it.
    let actor = |callee: &str| {
        format!(
            "Actor subclass: Ac\n  state: n = 0\n\n{callee}\n\n  probe =>\n    t := 0\n    self tryDo: [t := t + 1]\n    t\n"
        )
    };
    for callee in [
        "  sealed tryDo: b => b value",
        "  sealed tryDo: b => #(1) do: [:x | b value]",
    ] {
        let src = actor(callee);
        assert_eq!(section6_errors(&src), 1, "{src}");
    }
}

#[test]
fn a_try_do_assigned_in_an_actor_fold_body_keeps_the_phase0_error() {
    // The value of `r := Result tryDo: [...]` in the body of an actor `do:` is a
    // value-bearing site the fold frame does not lower (BT-3797), so it is
    // rejected rather than compiled to a dropped write; the statement form and
    // a lookup behind `on:do:` are accepted and pinned at runtime by
    // `result_try_do_tier2test.bt` / `result_try_do_tier2matrix_test.bt`.
    let rejected = in_actor(
        "#(1, 2) do: [:k | r := Result tryDo: [#{#a => 1} at: #k ifAbsent: [t := t + 1. 0]. 2]]\nt",
    );
    let diags = adr0131_diagnostics(&rejected);
    assert!(
        of_category(&diags, DiagnosticCategory::UnthreadedLocalWrite)
            .iter()
            .any(|d| d.message.contains("`tryDo:` writes outer local `t`")),
        "{diags:?}"
    );
    for body in [
        "#(1, 2) do: [:k | Result tryDo: [#{#a => 1} at: #k ifAbsent: [t := t + 1. 0]. 2]]\nt",
        "#(1, 2) do: [:k | [#{#a => 1} at: #k ifAbsent: [t := t + 1. 0]] on: Error do: [:e | 0]]\nt",
    ] {
        let diags = adr0131_diagnostics(&in_actor(body));
        assert!(diags.is_empty(), "{body}: {diags:?}");
    }
}

#[test]
fn try_do_with_a_block_that_writes_no_local_is_not_a_construct_that_threads() {
    // The block is Tier 1 and reaches `tryDo/1`: nothing to thread, nothing
    // to reject, in a position that would reject a writing one.
    let src = in_class("CvA ap: [Result tryDo: [1]]\nt");
    assert!(adr0131_diagnostics(&src).is_empty());
}

/// BT-3913: every method in the compiled probe fixtures
/// (`adr0131local_rebind_{class,value,actor}.bt`) is accepted — the retired
/// position check rejects nothing they hold. (The inert
/// `*_pending.bt.pending` fixtures are long gone: the last pending shape
/// moved to the compiled fixture with BT-3798, so there is no pending half
/// left to pin.)
#[test]
fn adr0131_probe_matrix_pins() {
    let root = beamtalk_workspace::cargo_workspace_root!().join("stdlib/test/fixtures");
    let read = |name: &str| {
        std::fs::read_to_string(root.join(name)).unwrap_or_else(|e| panic!("{name}: {e}"))
    };
    for context in ["class", "value", "actor"] {
        let pending = format!("adr0131local_rebind_{context}_pending.bt.pending");
        assert!(
            !root.join(&pending).exists(),
            "{pending} exists: the pending fixtures are gone, move its methods to the \
             compiled fixture"
        );
        let compiled = format!("adr0131local_rebind_{context}.bt");
        let diags = adr0131_diagnostics(&read(&compiled));
        assert!(diags.is_empty(), "{compiled}: {diags:?}");
    }
}

/// ADR 0131 probe s4 (a stored closure invoked directly) was a permanent §6
/// error until ADR 0132 Phase 0b (I5, BT-3867) evaluated the stored block in
/// place in class and value-type methods; ADR 0133 makes it the escaping-block
/// error again, like a stored block passed as an argument (I4/I6).
#[test]
fn adr0131_probe_s4_is_an_escaping_block() {
    for src in [
        "Object subclass: P\n  class s4 =>\n    t := 0\n    b := [t := t + 1]\n    b value\n    t\n",
        "Value subclass: P\n  s4 =>\n    t := 0\n    b := [t := t + 1]\n    b value\n    t\n",
        "Object subclass: P\n  class s4 =>\n    t := 0\n    b := [t := t + 1]\n    P hom: b\n    t\n",
        "Value subclass: P\n  s4 =>\n    t := 0\n    b := [t := t + 1]\n    #(1) do: b\n    t\n",
    ] {
        let diags = adr0131_diagnostics(src);
        assert_eq!(
            of_category(&diags, DiagnosticCategory::Tier2BlockNoReturnChannel).len(),
            1,
            "{src}: {diags:?}"
        );
    }
}

// ---------------------------------------------------------------------------
// PR #4210 review: cascades, parenthesized receivers, scoping, destructuring
// ---------------------------------------------------------------------------

#[test]
fn section6_cascade_messages_are_never_inlined() {
    // `generate_cascade` sends every message through ordinary dispatch, so a
    // `do:` block in a cascade drops its write, in either message order.
    for body in [
        "#(1, 2) yourself; do: [:x | t := t + x]\nt",
        "#(1, 2) do: [:x | t := t + x]; yourself\nt",
    ] {
        for src in [in_class(body), in_value(body), in_actor(body)] {
            let diags = adr0131_diagnostics(&src);
            assert_eq!(
                of_category(&diags, DiagnosticCategory::Tier2BlockNoReturnChannel).len(),
                1,
                "{src}: {diags:?}"
            );
        }
    }
}

/// BT-3913 (BT-3738 follow-up), BT-4367: a loop or fold that writes a local of
/// its own conditional arm, as the value of an assignment in that arm. The
/// conditional writes no outer local, so its arms are plain `BranchArm` frames
/// in which a loop or fold is a producer (BT-3911, BT-3949): an actor or
/// value-type method lowers it right (`bt4367arm_local_test.bt` runs it on a
/// BEAM). A class method's plain arm does not (`Tuple does not understand
/// 'plusFromNumber:'`, wrong sums), so it keeps the `UnthreadedLocalWrite` error.
#[test]
fn arm_local_producer_as_assign_value_is_accepted_in_actor_and_value_methods() {
    for body in [
        "true ifTrue: [\n  m := 0\n  s := #(1, 2) inject: 0 into: [:a :e | m := m + e. a + e]\n  m + s]",
        "true ifTrue: [\n  m := 0\n  sq := #(1, 2) collect: [:e | m := m + e]\n  sq size + m]",
        "true ifTrue: [\n  m := 0\n  sq := #(1, 2, 3) select: [:e | m := m + e. e > 1]\n  sq size + m]",
        "true ifTrue: [\n  m := 0\n  f := #(1, 2) anySatisfy: [:e | m := m + e. e > 5]\n  m]",
    ] {
        for (kind, src) in [("actor", in_actor(body)), ("value", in_value(body))] {
            let diags = adr0131_diagnostics(&src);
            assert!(diags.is_empty(), "{kind}: {body}: {diags:?}");
        }
    }
}

/// BT-4460: a conditional, `on:do:` or `match:` nested in a plain arm is a
/// producer there by the arm-frame rule (`arm_frame_conditional_producer`), as
/// codegen's plain arm registers every arm-frame site
/// (`generate_plain_arm`). Its own arms are then frames, so a loop
/// in one that writes a local of the plain arm is a producer of that frame, as
/// an operand or as an assigned value. Before BT-4460 the two sides disagreed:
/// these were rejected (BT-4367 review), because a loop in a nested `on:do:`
/// body silently dropped its write. `bt4460plain_arm_nested_grid_test.bt` runs
/// the nested selectors x positions x writers on a BEAM, in actor, value-type
/// and `Object` class-side methods.
#[test]
fn arm_local_producer_nested_in_a_plain_arm_construct_is_accepted() {
    for body in [
        // In a nested conditional's arm, as an operand and as an assigned value.
        "true ifTrue: [\n  m := 0\n  true ifTrue: [r := 1 + (#(1, 2) inject: 0 into: [:a :e | m := m + e. a + e]). r] ifFalse: [0]\n  m]",
        "true ifTrue: [\n  m := 0\n  true ifTrue: [r := #(1, 2) inject: 0 into: [:a :e | m := m + e. a + e]. r] ifFalse: [0]\n  m]",
        // In the protected body of an `on:do:`.
        "true ifTrue: [\n  m := 0\n  [r := 1 + (#(1, 2) inject: 0 into: [:a :e | m := m + e. a + e]). r] on: Error do: [:e | 0]\n  m]",
        // In an evaluated block in an arm of a `match:`.
        "true ifTrue: [\n  m := 0\n  3 match: [_ -> [r := 1 + (#(1, 2) inject: 0 into: [:a :e | m := m + e. a + e]). r] value]\n  m]",
    ] {
        for (kind, src) in [("actor", in_actor(body)), ("value", in_value(body))] {
            let diags = adr0131_diagnostics(&src);
            assert!(
                of_category(&diags, DiagnosticCategory::UnthreadedLocalWrite).is_empty(),
                "{kind}: {body}: {diags:?}"
            );
        }
    }
}

/// BT-4367 review: a conditional that is not at the method root (a plain arm
/// inside a loop or fold body) is not covered by the runtime differential, so
/// a loop writing a local of its arm keeps the error. So does a loop in a
/// `match:` arm written as `[...]`, which is a Block value that never runs.
#[test]
fn arm_local_producer_in_a_loop_plain_arm_or_an_unrun_match_arm_is_still_rejected() {
    for body in [
        "#(1, 2) do: [:x |\n  true ifTrue: [\n    m := 0\n    s := #(1, 2) inject: 0 into: [:a :e | m := m + e. a + e]\n    m + s]]",
        "true ifTrue: [\n  m := 0\n  3 match: [_ -> [r := 1 + (#(1, 2) inject: 0 into: [:a :e | m := m + e. a + e]). r]]\n  m]",
    ] {
        for (kind, src) in [("actor", in_actor(body)), ("value", in_value(body))] {
            let diags = adr0131_diagnostics(&src);
            assert!(
                !of_category(&diags, DiagnosticCategory::UnthreadedLocalWrite).is_empty(),
                "{kind}: {body}: {diags:?}"
            );
        }
    }
}

/// BT-4367 review: only the `Conditional` family with a proven selector has
/// plain arms. A `Dictionary` lookup handler (`at:ifAbsent:` and the
/// `ifPresent:` forms) is a real closure in codegen, since only a producer
/// lookup is inlined, and a loop in it answered a crash in an actor method
/// (`Tuple does not understand 'plusFromNumber:'`); `and:`/`or:` are not
/// exercised by the runtime grid. Both keep the position error.
#[test]
fn arm_local_producer_in_a_lookup_handler_or_and_or_is_still_rejected() {
    for body in [
        "d := Dictionary new\nd at: #b ifAbsent: [\n  m := 0\n  s := #(1, 2) inject: 0 into: [:a :e | m := m + e. a + e]\n  m + s]",
        "d := Dictionary new\nd at: #b ifPresent: [:v | 0] ifAbsent: [\n  m := 0\n  s := #(1, 2) inject: 0 into: [:a :e | m := m + e. a + e]\n  m + s]",
        "true and: [\n  m := 0\n  s := #(1, 2) inject: 0 into: [:a :e | m := m + e. a + e]\n  m + s > 0]",
        "false or: [\n  m := 0\n  s := #(1, 2) inject: 0 into: [:a :e | m := m + e. a + e]\n  m + s > 0]",
    ] {
        for (kind, src) in [("actor", in_actor(body)), ("value", in_value(body))] {
            let diags = adr0131_diagnostics(&src);
            assert!(
                !of_category(&diags, DiagnosticCategory::UnthreadedLocalWrite).is_empty(),
                "{kind}: {body}: {diags:?}"
            );
        }
    }
}

/// Every proven selector accepts the assigned loop in its taken arm, in actor
/// and value-type methods (the runtime grid runs each on a BEAM).
#[test]
fn arm_local_producer_is_accepted_for_every_proven_conditional_selector() {
    let arm = "m := 0\n  s := #(1, 2) inject: 0 into: [:a :e | m := m + e. a + e]\n  m + s";
    for conditional in [
        format!("true ifTrue: [\n  {arm}] ifFalse: [0]"),
        format!("false ifTrue: [0] ifFalse: [\n  {arm}]"),
        format!("true ifTrue: [\n  {arm}]"),
        format!("false ifFalse: [\n  {arm}]"),
        format!("nil ifNil: [\n  {arm}] ifNotNil: [:x | x]"),
        format!("1 ifNil: [0] ifNotNil: [:x | {arm}]"),
        format!("1 ifNotNil: [:x | {arm}] ifNil: [0]"),
        format!("1 ifNotNil: [:x | 0] ifNil: [\n  {arm}]"),
        format!("nil ifNil: [\n  {arm}]"),
        format!("1 ifNotNil: [:x | {arm}]"),
    ] {
        for (kind, src) in [
            ("actor", in_actor(&conditional)),
            ("value", in_value(&conditional)),
        ] {
            let diags = adr0131_diagnostics(&src);
            assert!(diags.is_empty(), "{kind}: {conditional}: {diags:?}");
        }
    }
}

/// `PLAIN_ARM_SELECTORS` claims each selector is proven by the runtime grid; this
/// is the check that backs the claim (no keep-in-sync comment without a test).
/// The grid names each test `test_<context>_<selector>_<position>_<body>` with the
/// selector's colons turned into underscores, and a two-arm selector's loop in
/// the second arm as `<selector>Second`. The prefix is anchored on the position
/// token so a single-keyword selector is not satisfied by a longer one's tests
/// (`test_actor_ifTrue_` is a prefix of `test_actor_ifTrue_ifFalse_...`), and
/// every position is required, in both contexts, in each arm the validator
/// accepts (it makes every block argument of the conditional a plain arm).
#[test]
fn plain_arm_selectors_are_all_in_the_runtime_grid() {
    let grid = include_str!("../../../../../stdlib/test/bt4367arm_local_grid_test.bt");
    assert!(
        !crate::semantic_analysis::validators::PLAIN_ARM_SELECTORS.is_empty(),
        "the selector list is not empty"
    );
    for selector in crate::semantic_analysis::validators::PLAIN_ARM_SELECTORS {
        let token = selector.as_str().trim_end_matches(':').replace(':', "_");
        let mut tokens = vec![token.clone()];
        if token.contains('_') {
            tokens.push(format!("{token}Second"));
        }
        for token in tokens {
            for context in ["actor", "value"] {
                for position in ["last", "nonlast", "assign", "return", "operand"] {
                    let prefix = format!("test_{context}_{token}_{position}_");
                    assert!(
                        grid.contains(&prefix),
                        "`{}` is in PLAIN_ARM_SELECTORS but the runtime grid has no `{prefix}...` test",
                        selector.as_str()
                    );
                }
            }
        }
    }
}

/// A fold assigned inside a loop that is itself inside a plain arm is judged by
/// the ordinary loop-body frame rule, exactly as the same loop is at the method
/// root: an actor method rejects it either way (an actor fold's value-bearing
/// site is not lowered, BT-3797), a value-type method accepts it either way
/// (`bt4367arm_local_test.bt` runs it on a BEAM). The plain arm adds nothing.
#[test]
fn fold_in_a_loop_inside_a_plain_arm_is_judged_as_at_the_method_root() {
    let at_root =
        "m := 0\n#(1, 2) do: [:x | s := #(1, 2) inject: 0 into: [:a :e | m := m + e. a + e]. s]\nm";
    let in_arm = "true ifTrue: [\n  m := 0\n  #(1, 2) do: [:x | s := #(1, 2) inject: 0 into: [:a :e | m := m + e. a + e]. s]\n  m] ifFalse: [0]";
    let count = |src: String| {
        of_category(
            &adr0131_diagnostics(&src),
            DiagnosticCategory::UnthreadedLocalWrite,
        )
        .len()
    };
    assert!(
        count(in_actor(at_root)) > 0,
        "an actor rejects it at the root"
    );
    assert_eq!(
        count(in_actor(in_arm)) > 0,
        count(in_actor(at_root)) > 0,
        "an actor arm is judged as the root"
    );
    assert_eq!(
        count(in_value(at_root)),
        0,
        "a value type accepts it at the root"
    );
    assert_eq!(
        count(in_value(in_arm)),
        0,
        "a value-type arm is judged as the root"
    );
}

/// A loop at an operand or array-literal site of a plain arm keeps the error:
/// an actor `ifTrue:ifFalse:` arm lowers it to Core Erlang with an unbound
/// arm-local.
#[test]
fn arm_local_producer_at_an_operand_site_of_a_plain_arm_is_still_rejected() {
    for body in [
        "true ifTrue: [\n  m := 0\n  r := 1 + (#(1, 2) inject: 0 into: [:a :e | m := m + e. a + e])\n  r + m]",
        "true ifTrue: [\n  m := 0\n  arr := #[(#(1, 2) collect: [:e | m := m + e])]\n  m + arr size]",
        // A chained assignment: the loop is the value of the inner assignment,
        // which the runtime grid never runs.
        "true ifTrue: [\n  m := 0\n  a := s := #(1, 2) inject: 0 into: [:acc :e | m := m + e. acc + e]\n  a + m + s]",
    ] {
        for (kind, src) in [("actor", in_actor(body)), ("value", in_value(body))] {
            let diags = adr0131_diagnostics(&src);
            assert!(
                !of_category(&diags, DiagnosticCategory::UnthreadedLocalWrite).is_empty(),
                "{kind}: {body}: {diags:?}"
            );
        }
    }
}

#[test]
fn arm_local_producer_as_assign_value_is_still_rejected_in_a_class_method() {
    for body in [
        "true ifTrue: [\n  m := 0\n  s := #(1, 2) inject: 0 into: [:a :e | m := m + e. a + e]\n  m + s]",
        "true ifTrue: [\n  m := 0\n  sq := #(1, 2) collect: [:e | m := m + e]\n  sq size + m]",
    ] {
        let diags = adr0131_diagnostics(&in_class(body));
        assert_eq!(
            of_category(&diags, DiagnosticCategory::UnthreadedLocalWrite).len(),
            1,
            "{body}: {diags:?}"
        );
    }
}

/// The compliant rewrite (the writing loop as a statement of its own, the pure
/// fold value captured) draws no diagnostic in any method context.
#[test]
fn arm_local_producer_hoisted_to_a_statement_draws_no_diagnostic() {
    for body in [
        "true ifTrue: [\n  m := 0\n  #(1, 2) do: [:e | m := m + e]\n  s := #(1, 2) inject: 0 into: [:a :e | a + e]\n  m + s]",
        "true ifTrue: [\n  m := 0\n  #(1, 2) do: [:e | m := m + e]\n  sq := #(1, 2) collect: [:e | e * 2]\n  sq size + m]",
    ] {
        for src in [in_actor(body), in_value(body), in_class(body)] {
            let diags = adr0131_diagnostics(&src);
            assert!(diags.is_empty(), "{body}: {diags:?}");
        }
    }
}

#[test]
fn section6_cascade_block_receiver_is_reported_once() {
    let src = in_class("[t := t + 1] value; value; yourself\nt");
    let diags = adr0131_diagnostics(&src);
    assert_eq!(
        of_category(&diags, DiagnosticCategory::Tier2BlockNoReturnChannel).len(),
        1,
        "{diags:?}"
    );
}

#[test]
fn section6_stored_block_is_reported_once_whatever_reuses_its_name() {
    // A sibling scope's parameter or a destructuring rebind of the same name
    // does not add a second diagnostic, nor remove the binding's (ADR 0133).
    for src in [
        in_value(
            "#(1) do: [:e | blk := [t := t + 1]. blk]\n#(1, 2) do: [:blk | blk printString]\nt",
        ),
        in_class("b := [t := t + 1]\n#[b, _x] := #[[0], 1]\nb value\nt"),
    ] {
        assert_eq!(section6_errors(&src), 1, "{src}");
    }
}

#[test]
fn value_type_return_of_list_op_is_accepted_like_implicit_last() {
    // BT-3745 probed `^#(1, 2) inject: 0 into: [...]` in a value-type method
    // answering the leaked `{3, StateAcc}` tuple, and pinned it as a Phase 0
    // error. ADR 0131 Phase 2 (BT-3749) lowers the `^` value as a
    // local-threading producer, so it answers 3 like the implicit last
    // statement. The BUnit pins are `vtLastInject` and `vtReturnInject`
    // (adr0131local_rebind_value.bt).
    for body in [
        "^#(1, 2) inject: 0 into: [:a :x | t := t + 1. a + x]",
        "#(1, 2) inject: 0 into: [:a :x | t := t + 1. a + x]",
    ] {
        let src = in_value(body);
        assert!(adr0131_diagnostics(&src).is_empty(), "{body}");
    }
}

// ---------------------------------------------------------------------------
// ADR 0131 Phase 2 (BT-3749): loops and folds as local-threading producers
// ---------------------------------------------------------------------------

#[test]
fn producer_operand_sites_are_accepted_in_every_method_context() {
    for body in [
        // o4, s9: a fold as a message receiver.
        "r := (#(1, 2) collect: [:x | t := t + x]) size\n#[r, t]",
        "r := (#(1, 2) reject: [:x | t := t + 1. false]) size\n#[r, t]",
        // A fold as an argument, after a read of `t` (ADR 0131 §1a).
        "r := t + (#(1, 2) inject: 0 into: [:a :x | t := t + 1. a + x])\n#[r, t]",
        // Loops as an element of a literal and as a `^` operand.
        "r := #[1 to: 3 do: [:i | t := t + i], t]\nr",
        "^(#(1, 2) detect: [:x | t := t + 1. x > 1]) + t",
        "s := 0\n^#[[s < 3] whileTrue: [s := s + 1. t := t + s], t]",
        // A plain statement whose argument is a fold.
        "#(1) add: (#(1, 2) count: [:x | t := t + 1. true])\nt",
    ] {
        for src in [in_class(body), in_value(body), in_actor(body)] {
            let diags = adr0131_diagnostics(&src);
            assert!(diags.is_empty(), "{src}: {diags:?}");
        }
    }
}

#[test]
fn producer_sites_stop_at_blocks_conditionals_and_unthreaded_writes() {
    for body in [
        // A conditional's receiver is threaded by the conditional (Phase 3).
        "(#(1, 2) collect: [:x | t := t + x]) isEmpty ifTrue: [0]\nt",
        // Under a cascade.
        "(#(1, 2) collect: [:x | t := t + x]) size; yourself\nt",
    ] {
        for src in [in_class(body), in_value(body), in_actor(body)] {
            let diags = adr0131_diagnostics(&src);
            assert_eq!(
                of_category(&diags, DiagnosticCategory::UnthreadedLocalWrite).len()
                    + of_category(&diags, DiagnosticCategory::Tier2BlockNoReturnChannel).len(),
                1,
                "{src}: {diags:?}"
            );
        }
    }
}

// ---------------------------------------------------------------------------
// ADR 0131 Phase 2d (BT-3795): the REPL root and field-write values
// ---------------------------------------------------------------------------

#[test]
fn repl_operand_sites_are_producers() {
    let known = ["t", "u"];
    for src in [
        // o4, s9: a fold as a message receiver, bare and as an assignment's
        // value.
        "(#(1, 2) collect: [:x | t := t + x]) size\n",
        "r := (#(1, 2) reject: [:x | t := t + 1. false]) size\n",
        // A fold as an argument, after a read of `t` (ADR 0131 §1a).
        "r := t + (#(1, 2) inject: 0 into: [:a :x | t := t + 1. a + x])\n",
        "t + (#(1, 2) inject: 0 into: [:a :x | t := t + 1. a + x])\n",
        // A loop as an element of a literal.
        "#[1 to: 3 do: [:i | t := t + i], t]\n",
        "#[[t < 3] whileTrue: [t := t + 1], t]\n",
        // A fold in the receiver of the fold that is the whole value.
        "r := (#(1, 2) collect: [:x | t := t + x]) inject: 0 into: [:a :x | u := u + 1. a + x]\n",
        // A handler-writing `detect:ifNone:`.
        "(#(1, 2) detect: [:x | x > 5] ifNone: [t := t + 1. 0]) + 1\n",
        // Several statements in one input.
        "t := 0\nr := (#(1, 2) collect: [:x | t := t + x]) size\n#[r, t]\n",
        // BT-3823: at an operand site of a REPL arm (a conditional arm, an
        // `on:do:` block), where the producer adopts the bindings map.
        "true ifTrue: [(#(1, 2) collect: [:x | t := t + x]) size]\n",
        "r := [(#(1, 2) collect: [:x | t := t + x]) size] on: Error do: [:e | 0]\n",
        "r := [1 / 0] on: Error do: [:e | [:k | t := t + k] value: 4. t]\n",
        // An evaluated block is a REPL arm too.
        "[(#(1, 2) collect: [:x | t := t + x]) size] value\n",
    ] {
        let diags = adr0131_diagnostics_with(src, &known);
        assert!(diags.is_empty(), "{src}: {diags:?}");
    }
}

#[test]
fn repl_producer_sites_stop_at_blocks_conditionals_and_statement_constructs() {
    let known = ["t", "u"];
    for src in [
        // Inside a block that is not a REPL arm: a loop body, a stored block.
        "#(1) do: [:z | (#(1, 2) collect: [:x | t := t + x]) size]\n",
        "b := [(#(1, 2) collect: [:x | t := t + x]) size]\n",
        // A conditional's receiver is threaded by the conditional (Phase 3).
        "(#(1, 2) collect: [:x | t := t + x]) isEmpty ifTrue: [0]\n",
        // Under a cascade.
        "(#(1, 2) collect: [:x | t := t + x]) size; yourself\n",
        // The receiver of a construct that is itself the statement: the
        // statement lowering compiles its own operands.
        "(#(1, 2) collect: [:x | t := t + x]) do: [:e | u := u + e]\n",
        // A destructuring's value.
        "#(a, b) := (#(1, 2) collect: [:x | t := t + x]) asArray\n",
        // A `self.f :=` has no REPL meaning.
        "self.n := (#(1, 2) collect: [:x | t := t + x]) size\n",
    ] {
        let diags = adr0131_diagnostics_with(src, &known);
        assert!(
            !of_category(&diags, DiagnosticCategory::UnthreadedLocalWrite).is_empty(),
            "{src}: {diags:?}"
        );
    }
}

#[test]
fn field_write_value_sites_are_producers_in_class_and_actor_methods() {
    for value in [
        "(#(1, 2) collect: [:x | t := t + x]) size",
        "t + (#(1, 2) inject: 0 into: [:a :x | t := t + 1. a + x])",
        "#(1, 2) inject: 0 into: [:a :x | t := t + 1. a + x]",
        "(#(1, 3) collect: [:e | t := t + 1. e]) inject: 0 into: [:a :e | u := u + 1. a + e]",
        "#(1, 2) detect: [:x | x > 5] ifNone: [t := t + 1. 0]",
        "0 max: ((1 to: 3 do: [:i | t := t + i]) isNil ifTrue: [1] ifFalse: [2])",
    ] {
        let actor = format!(
            "Actor subclass: Ac\n  state: n = 0\n\n  probe =>\n    t := 0\n    u := 0\n    self.n := {value}\n    #[self.n, t, u]\n"
        );
        {
            let src = actor;
            let diags = adr0131_diagnostics(&src);
            // The last value is a conditional's receiver: still rejected.
            let expect_rejected = value.contains("ifTrue:");
            assert_eq!(
                !of_category(&diags, DiagnosticCategory::UnthreadedLocalWrite).is_empty(),
                expect_rejected,
                "{src}: {diags:?}"
            );
        }
    }
}

#[test]
fn field_write_value_sites_stop_at_returns_assignments_and_blocks() {
    for body in [
        // The value of a `^` write is not a method-body site.
        "^self.n := (#(1, 2) collect: [:x | t := t + x]) size",
        // A write nested in a local assignment's value or another write's.
        "r := (self.n := (#(1, 2) collect: [:x | t := t + x]) size)\nr",
        "self.n := (self.n := (#(1, 2) collect: [:x | t := t + x]) size)\nt",
        // A cascade on the value.
        "self.n := (#(1, 2) collect: [:x | t := t + x]) size; yourself\nt",
    ] {
        let actor = format!(
            "Actor subclass: Ac\n  state: n = 0\n\n  probe =>\n    t := 0\n{}\n",
            indent(body)
        );
        {
            let src = actor;
            let diags = adr0131_diagnostics(&src);
            assert_eq!(
                of_category(&diags, DiagnosticCategory::UnthreadedLocalWrite).len(),
                1,
                "{src}: {diags:?}"
            );
        }
    }
}

#[test]
fn field_write_value_sites_include_the_statements_of_an_arm_and_a_loop_body() {
    // ADR 0131 Phase 3b (BT-3817): the frame's field-write lowering splices the
    // value's prelude ahead of the write, so a producer in the value of a
    // field write inside an arm or a loop body is lowered (`fieldValueInArm`,
    // `fieldValueInLoop` in `adr0131exc_producer_test.bt`).
    for body in [
        "true ifTrue: [self.n := (#(1, 2) collect: [:x | t := t + x]) size]\nt",
        "1 to: 2 do: [:i | self.n := (#(1, 2) collect: [:x | t := t + x]) size]\nt",
    ] {
        let actor = format!(
            "Actor subclass: Ac\n  state: n = 0\n\n  probe =>\n    t := 0\n{}\n",
            indent(body)
        );
        {
            let src = actor;
            let diags = adr0131_diagnostics(&src);
            assert!(diags.is_empty(), "{src}: {diags:?}");
        }
    }
}

#[test]
fn field_write_in_a_value_type_is_still_a_hard_error() {
    // A value type cannot write `self.n :=` (ADR 0042), so codegen never sees
    // a field-write value site in one.
    let src = "Value subclass: Vt\n  field: n = 0\n\n  probe =>\n    t := 0\n    self.n := (#(1, 2) collect: [:x | t := t + x]) size\n    t\n";
    let diags = analyse_full(&parse_bt(src), AnalysisContext::default())
        .result
        .diagnostics;
    assert!(
        diags
            .iter()
            .any(|d| d.severity == Severity::Error && d.message.contains("value type")),
        "{diags:?}"
    );
}

// ---------------------------------------------------------------------------
// BT-3794 (kept by BT-3913): a handler-writing `detect:ifNone:` with a stored
// search block is not packed, so its write would be dropped
// ---------------------------------------------------------------------------

#[test]
fn stored_search_detect_in_an_arm_keeps_the_error_naming_the_block() {
    // The `detect:ifNone:` with a stored search block is rejected where it
    // sits (a statement under the conditional arm, inside the evaluated
    // block); the enclosing `value:` send itself is a producer shape and
    // draws no error of its own.
    let src = in_class(&format!(
        "{NON_PRODUCER_VALUE_PRELUDE}4 > 3 ifTrue: [{NON_PRODUCER_VALUE}]\nt"
    ));
    let diags = adr0131_diagnostics(&src);
    let p0 = of_category(&diags, DiagnosticCategory::UnthreadedLocalWrite);
    assert_eq!(p0.len(), 1, "{diags:?}");
    assert_eq!(
        p0[0].message.as_str(),
        "`detect:ifNone:` writes outer local `t`, but as a statement inside a conditional arm \
         in a class method the write is not threaded back (BT-3913)"
    );
    assert!(
        p0[0]
            .hint
            .as_deref()
            .is_some_and(|h| h.contains("not inside a conditional arm")),
        "{:?}",
        p0[0]
    );
}

#[test]
fn stored_search_detect_as_a_statement_keeps_the_error() {
    // A `detect:ifNone:` with a stored search block loses the write as a
    // class method statement, in an arm or at the root alike.
    let body = format!("{NON_PRODUCER_VALUE_PRELUDE}{NON_PRODUCER_VALUE}\nt");
    let diags = adr0131_diagnostics(&in_class(&body));
    let p0 = of_category(&diags, DiagnosticCategory::UnthreadedLocalWrite);
    assert_eq!(p0.len(), 1, "{diags:?}");
    assert!(
        p0[0].message.contains("as a statement inside"),
        "{:?}",
        p0[0]
    );
    // BT-4263: one whose block it can lower is a producer in every context
    // (`argStA` in adr0131eval_block_test.bt).
    let body = "t := 0\n[:v | t := t + v] value: 1\nt";
    for src in [in_class(body), in_value(body), in_actor(body)] {
        assert!(adr0131_diagnostics(&src).is_empty(), "{src}");
    }
}

/// BT-3841: `eachWithIndex:`/`do:separatedBy:` are producers like `do:`
/// (`producer_body_arg_index`, the separator packed as a handler): accepted as
/// a statement, an operand, in an arm and in a loop body in every method
/// context.
#[test]
fn enumerations_are_producers_where_the_frame_lowers_them() {
    for construct in [
        "#(1, 2) eachWithIndex: [:x :i | t := t + x]",
        "#(1, 2) do: [:x | t := t + x] separatedBy: [t := t + 10]",
    ] {
        for body in [
            format!("t := 0\n{construct}\nt"),
            format!("t := 0\nr := {construct}\n#[r, t]"),
            format!("t := 0\ntrue ifTrue: [{construct}]\nt"),
            format!("t := 0\n#(1, 2) do: [:z | {construct}]\nt"),
            format!("t := 0\n[{construct}] on: Error do: [:e | 0]\nt"),
        ] {
            for src in [in_class(&body), in_value(&body), in_actor(&body)] {
                let diags = adr0131_diagnostics(&src);
                // An actor `r :=` of a `do:` body operand is the one shape the
                // actor frames do not lower (erlc), see the operand matrix.
                assert!(
                    diags.is_empty() || src.contains("Actor subclass"),
                    "{src}: {diags:?}"
                );
            }
        }
    }
}

/// BT-3776: a construct that writes only a local of its own enclosing block
/// (`crosses: false`) is judged by the measurement like every other cell. It
/// answers right, and is accepted, everywhere: an actor `detect:` /
/// `detect:ifNone:` in a protected body, a handler or a loop body read the
/// local unchanged or failed erlc until ADR 0133 Phase 3 (BT-3911, closing
/// BT-3878) lowered it as a producer in those frames (the `deny_block_local`
/// rows are gone).
#[test]
fn block_local_writes_are_accepted_in_every_frame() {
    let collect =
        "4 > 3 ifTrue: [\n  u := 0\n  #(1, 2) collect: [:i | u := u + 1. i]\n  t := t + u\n]\nt";
    for src in [in_class(collect), in_value(collect), in_actor(collect)] {
        assert!(adr0131_diagnostics(&src).is_empty(), "{src}");
    }
    // A local bound inside the search block itself is not a write of the
    // construct.
    let own = "i := 0\n[i < 2] whileTrue: [i := i + 1. #(1, 2) detect: [:e | v := e * 2. v > 5] ifNone: [nil]]\nt";
    assert!(adr0131_diagnostics(&in_actor(own)).is_empty(), "{own}");
    let detect = "#(1, 2) detect: [:e | u := u + 1. e > 5] ifNone: [nil]";
    for body in [
        format!("4 > 3 ifTrue: [u := 0. {detect}. t := u]\nt"),
        format!("#(1, 2) do: [:z | u := 0. {detect}. t := u]\nt"),
        format!("[u := 0. {detect}. t := u] on: Error do: [:e | 0]\nt"),
        format!("[Error signal: \"x\"] on: Error do: [:e | u := 0. {detect}. t := u]\nt"),
        format!("2 timesRepeat: [u := 0. {detect}. t := u]\nt"),
        // A loop as the innermost block, under an arm or a `do:` body.
        format!("4 > 3 ifTrue: [2 timesRepeat: [u := 0. {detect}. t := u]]\nt"),
        format!(
            "#(1, 2) do: [:z | i := 0. [i < 2] whileTrue: [i := i + 1. u := 0. {detect}. t := u]]\nt"
        ),
        format!("2 timesRepeat: [#(1, 2) do: [:z | u := 0. {detect}. t := u]]\nt"),
        format!(
            "i := 0\n[i < 2] whileTrue: [i := i + 1. 4 > 3 ifTrue: [u := 0. {detect}. t := u]]\nt"
        ),
        format!("i := 0\n[i < 2] whileTrue: [i := i + 1. u := 0. {detect}. t := u]\nt"),
    ] {
        for src in [in_class(&body), in_value(&body), in_actor(&body)] {
            let diags = adr0131_diagnostics(&src);
            assert!(diags.is_empty(), "{src}: {diags:?}");
        }
    }
}

#[test]
fn a_nested_do_in_a_class_loop_body_is_accepted_with_or_without_state_access() {
    // A `do:` in a `to:do:` body used to lose the write unless the loop body
    // touched the class's state (class_method_protected_locals.bt
    // `nestedDoInACountedLoop`, probed). ADR 0131 Phase 2c (BT-3796) lowers it
    // as a local-threading producer in the enclosing frame, so both answer
    // right (`doInToDo`, `doInToDoStateful` in
    // `adr0131loop_body_producer_test.bt`).
    for body in [
        "1 to: 2 do: [:i | #(1, 2) do: [:j | t := t + j]]\nt",
        "1 to: 2 do: [:i | #(1, 2) do: [:j | t := t + j. self ap: [nil]]]\nt",
    ] {
        let diags = adr0131_diagnostics(&in_class(body));
        assert!(
            of_category(&diags, DiagnosticCategory::UnthreadedLocalWrite).is_empty(),
            "{body}: {diags:?}"
        );
    }
}

// ---------------------------------------------------------------------------
// BT-3753: the statement-position probe matrix (retired with the check,
// BT-3913)
// ---------------------------------------------------------------------------

use crate::test_helpers::statement_probes::{
    Matrix, ProbeRow, class_source, probe_class_source, probe_method, probe_rows, statement_probe,
};

/// The ADR 0131 diagnostics the probe `(context, container, target, kind)`
/// draws (`repl` rows run as module-level expressions).
fn probe_diagnostics(context: &str, container: &str, target: &str, kind: &str) -> Vec<Diagnostic> {
    if context == "repl" {
        let body = statement_probe(kind, container, target, "4 =:= 4");
        adr0131_diagnostics_with(&format!("{body}\n"), &["t"])
    } else {
        adr0131_diagnostics(&probe_class_source(context, "P", container, target, kind))
    }
}

/// BT-3913: the retired statement-position probe matrix. Every `ok` row is
/// accepted; every `bad` row is rejected by a permanent diagnostic. (None is
/// left: the last, the loop-condition cells, became `ok` when a
/// `whileTrue:`/`whileFalse:` condition's write started threading in compiled
/// methods, BT-4602, re-measured on a BEAM.) The block-local
/// cells (targets `local` and `dlocal`) were `gap` lines until BT-3776
/// measured them; the only `gap` lines left are two REPL method-body rows
/// (unmeasured, BT-3823), which this test does not judge. Whether an
/// accepted row answers right is the oracle's question, not this pin's:
/// `adr0131_measured.tsv` for the method rows, the REPL oracle script for
/// the `repl` rows.
#[test]
fn adr0131_statement_probe_pins() {
    let mut checked = 0;
    let mut wrong = Vec::new();
    for ProbeRow {
        context,
        container,
        target,
        kind,
        verdict,
    } in probe_rows()
    {
        let rejected = !probe_diagnostics(&context, &container, &target, &kind).is_empty();
        let expected_rejected = match verdict.as_str() {
            "bad" | "over" => Some(true),
            "ok" => Some(false),
            "gap" => None,
            other => panic!("unknown verdict {other}"),
        };
        if expected_rejected.is_some_and(|e| e != rejected) {
            wrong.push(format!(
                "{context}\t{container}\t{target}\t{kind}\tmeasured {verdict}, but {}",
                if rejected { "rejected" } else { "accepted" }
            ));
        }
        checked += 1;
    }
    assert!(checked > 1000, "only {checked} probes");
    assert!(
        wrong.is_empty(),
        "{} mismatches:\n{}",
        wrong.len(),
        wrong.join("\n")
    );
}

/// The ADR 0131 diagnostics the operand-matrix probe `(context, container,
/// position, kind)` draws.
fn operand_diagnostics(
    context: &str,
    container: &str,
    position: &str,
    kind: &str,
) -> Vec<Diagnostic> {
    let method = probe_method(
        Matrix::Operand,
        context,
        "probe:",
        container,
        position,
        kind,
    );
    adr0131_diagnostics(&class_source(context, "P", &[method]))
}

/// BT-3913: the operand-position half of the retired position check is
/// sound. `adr0131_operand_measured.tsv` records what a construct answers as
/// the value of an assignment, a receiver, an argument, a cascade part, a
/// literal element, a `match:` subject or an interpolation, run on a BEAM;
/// every cell that does not answer right must be rejected. Not every right
/// cell is accepted (only producer sites thread the write there): the count
/// of those is backlog, not asserted.
#[test]
fn adr0131_phase0_operand_positions_are_sound() {
    let measured = Matrix::Operand.measured();
    assert!(measured.len() > 1000, "only {} cells", measured.len());
    let mut unsound = Vec::new();
    for [context, container, position, kind, answer] in measured {
        let right = match answer.as_str() {
            "right" => true,
            "wrong" | "erlc" => false,
            other => panic!("unknown answer {other}"),
        };
        let rejected = !operand_diagnostics(&context, &container, &position, &kind).is_empty();
        if !right && !rejected {
            unsound.push(format!(
                "{context}\t{container}\t{position}\t{kind}\t{answer}"
            ));
        }
    }
    assert!(
        unsound.is_empty(),
        "{} operand cells answer wrong but compile:\n{}",
        unsound.len(),
        unsound.join("\n")
    );
}

/// The BT-3841 summary: for the statement matrix, how many cells answer right,
/// wrong or fail to compile, by family, by block-role group and by context; for
/// the operand matrix, the same by position plus what the position check does
/// with them.
fn phase0_summary() -> String {
    use crate::test_helpers::statement_probes::{container_group, statement_family};
    use std::collections::BTreeMap;
    let mut text = String::from(
        "# ADR 0131 measurement summary (BT-3841; the check retired in BT-3913),\n\
         # generated from the two measured tables by\n\
         # `adr0131_phase0_summary_is_checked_in`; regenerate with\n\
         # `ADR0131_BLESS=1 cargo test -p beamtalk-core --lib adr0131_phase0_summary`.\n\
         # statement<TAB>family<TAB>context<TAB>right<TAB>wrong<TAB>erlc\n\
         # statement-group<TAB>group<TAB>family<TAB>context<TAB>not-right cells\n\
         # operand<TAB>position<TAB>context<TAB>cells<TAB>right<TAB>wrong<TAB>erlc<TAB>accepts<TAB>rejects-right\n",
    );
    let mut by_family: BTreeMap<(String, String), [usize; 3]> = BTreeMap::new();
    let mut by_group: BTreeMap<(String, String, String), usize> = BTreeMap::new();
    for [context, container, _target, kind, answer] in Matrix::Statement.measured() {
        let slot = match answer.as_str() {
            "right" => 0,
            "wrong" => 1,
            _ => 2,
        };
        let family = statement_family(&container, &kind);
        by_family
            .entry((family.to_string(), context.clone()))
            .or_default()[slot] += 1;
        if slot != 0 {
            *by_group
                .entry((
                    container_group(&container).to_string(),
                    family.to_string(),
                    context,
                ))
                .or_default() += 1;
        }
    }
    for ((family, context), [r, w, e]) in &by_family {
        let _ = writeln!(text, "statement\t{family}\t{context}\t{r}\t{w}\t{e}");
    }
    for ((group, family, context), n) in &by_group {
        let _ = writeln!(text, "statement-group\t{group}\t{family}\t{context}\t{n}");
    }
    let mut by_position: BTreeMap<(String, String), [usize; 6]> = BTreeMap::new();
    for [context, container, position, kind, answer] in Matrix::Operand.measured() {
        let rejected = !operand_diagnostics(&context, &container, &position, &kind).is_empty();
        let slot = match answer.as_str() {
            "right" => 1,
            "wrong" => 2,
            _ => 3,
        };
        let row = by_position.entry((position, context)).or_default();
        row[0] += 1;
        row[slot] += 1;
        if !rejected {
            row[4] += 1;
        } else if slot == 1 {
            row[5] += 1;
        }
    }
    for ((position, context), [n, r, w, e, acc, over]) in &by_position {
        let _ = writeln!(
            text,
            "operand\t{position}\t{context}\t{n}\t{r}\t{w}\t{e}\t{acc}\t{over}"
        );
    }
    text
}

/// BT-3913: the checked-in summary of the measurement
/// (`adr0131_phase0_summary.tsv`) is the one the measured tables and the
/// position check produce now; the family counts in the PR and the ADR are
/// read off it.
#[test]
fn adr0131_phase0_summary_is_checked_in() {
    let summary = phase0_summary();
    let path = std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("src/semantic_analysis/tests/adr0131_phase0_summary.tsv");
    if std::env::var_os("ADR0131_BLESS").is_some() {
        std::fs::write(&path, &summary).expect("write the summary");
        return;
    }
    assert!(
        summary == include_str!("adr0131_phase0_summary.tsv").replace("\r\n", "\n"),
        "the summary drifted; regenerate with ADR0131_BLESS=1:\n{summary}"
    );
}

/// BT-3841 review: the unfinished families were rejected past depth two
/// (`anySatisfy:`, the keyed iterations, the enumerations and
/// `detect:ifNone:` were gated until their producers landed; an `anySatisfy:`
/// chain once accepted raised `bad argument` in a value-type method).
/// BT-4263: a block `value:` was the last one. It is a producer by rule at
/// any depth, like `[...] value` (BT-3841):
/// the depth-3 chain (a `value:` in an arm in a protected body in a `do:`
/// body) and the depth-4 one are accepted in every context and answer 2 and 4
/// on a BEAM (`argDeep3`/`argDeep4` in `adr0131eval_block_test.bt`).
#[test]
fn block_value_chains_past_the_measured_depth_are_producers() {
    let header = |context: &str| match context {
        "class" => "Object subclass: P\n  class plain => 0\n  class probe: c =>\n",
        "value" => "Value subclass: P\n  plain => 0\n  probe: c =>\n",
        _ => "Actor subclass: P\n  state: n = 0\n  plain => 0\n  probe: c =>\n",
    };
    let source = |context: &str, body: &str| {
        let lines = body
            .lines()
            .fold(String::new(), |acc, l| acc + "    " + l + "\n");
        format!("{}{lines}", header(context))
    };
    for depth in [
        "t := 0\n#(1, 2) do: [:z | [c ifTrue: [[:v | t := t + v] value: 1]] on: Error do: [:e | 0]]\nt",
        "t := 0\n#(1, 2) do: [:y | #(1, 2) do: [:z | [c ifTrue: [[:v | t := t + v] value: 1]] on: Error do: [:e | 0]]]\nt",
    ] {
        for context in ["class", "value", "actor"] {
            let src = source(context, depth);
            let diags = adr0131_diagnostics(&src);
            assert!(diags.is_empty(), "{context}: {src}: {diags:?}");
        }
    }
}

/// BT-3841 review: the middle roles of a three-block nesting were rejected for
/// the unfinished families, whatever the outermost and innermost roles were.
/// An evaluated literal block is not one of them since BT-3841, nor one with
/// arguments since BT-4263: it is a producer by rule at any depth
/// (`evaluated_literal_blocks_are_producers_at_any_depth`), and these chains
/// answer 6, 2 and 2 on a BEAM (`argThreeDeep*` in
/// `adr0131eval_block_test.bt`).
#[test]
fn three_deep_block_value_chains_are_producers() {
    for src in [
        in_actor(
            "t := 0\n#(1, 2) do: [:z | true ifTrue: [[:v | t := t + v] value: 1]]\n#(1, 2) do: [:z | [#(1, 2) do: [:y | true ifTrue: [[:v | t := t + v] value: 1]]] on: Error do: [:e | 0]]\nt",
        ),
        in_actor(
            "t := 0\ntrue ifTrue: [#(1, 2) do: [:z | true ifTrue: [[:v | t := t + v] value: 1]]]\nt",
        ),
        in_actor(
            "t := 0\n#(1, 2) do: [:z | [Error signal: \"x\"] on: Error do: [:e | true ifTrue: [[:v | t := t + v] value: 1]]]\nt",
        ),
    ] {
        let diags = adr0131_diagnostics(&src);
        assert!(diags.is_empty(), "accepted:\n{src}: {diags:?}");
    }
}

/// BT-3841: `keysAndValuesDo:`/`doWithKey:` are producers like `do:`. Accepted
/// as a statement, in an arm, in a loop body and in an evaluated literal block
/// (`[...] value`, an arm frame) in every method context; a `^` of one in a plain
/// closure is rejected like `^xs do: [...]` there.
#[test]
fn keyed_iterations_are_producers_where_the_frame_lowers_them() {
    for sel in ["keysAndValuesDo:", "doWithKey:"] {
        let kv = format!("#{{#a => 1}} {sel} [:k :v | t := t + v]");
        for body in [
            format!("t := 0\n{kv}\nt"),
            format!("t := 0\ntrue ifTrue: [{kv}]\nt"),
            format!("t := 0\n#(1, 2) do: [:z | {kv}]\nt"),
            format!("t := 0\n[{kv}] on: Error do: [:e | 0]\nt"),
            format!("t := 0\n[{kv}] value\nt"),
            format!("t := 0\ntrue ifTrue: [[{kv}] value]\nt"),
            // BT-4263: an evaluated block with arguments is the same arm frame
            // (`argKeyedInDo` answers 1, `argKeyedReturnInDo` `nil`).
            format!("t := 0\n#(1) do: [:z | [:y | {kv}] value: z]\nt"),
            format!("t := 0\n#(1, 2) do: [:z | [:y | ^{kv}] value: z]\nt"),
        ] {
            for src in [in_class(&body), in_value(&body), in_actor(&body)] {
                let diags = adr0131_diagnostics(&src);
                assert!(diags.is_empty(), "{src}: {diags:?}");
            }
        }
        for body in [format!(
            "t := 0\n#(1, 2) do: [:z | b := [:y | ^{kv}]. b value: z]\nt"
        )] {
            for src in [in_class(&body), in_value(&body)] {
                assert!(
                    !adr0131_diagnostics(&src).is_empty(),
                    "{src}: accepted but unmeasured or unlowered"
                );
            }
        }
    }
}

/// BT-3841 review: the inline keyed fold is valid for a `Dictionary` receiver
/// only (`Ets` and any class that defines the selector run their own method
/// with a closure). The one rule the lookups use
/// (`receiver_statically_not_dictionary`) keeps a permanent §6 error for a
/// receiver known not to be one; an unknown receiver compiles and is guarded at
/// run time (`beamtalk_map:pairs_for_threading/2`).
#[test]
fn keyed_iterations_on_a_statically_non_dictionary_receiver_keep_the_section6_error() {
    for sel in ["keysAndValuesDo:", "doWithKey:"] {
        let write = format!("t := 0\nself {sel} [:k :v | t := t + v]\nt");
        for src in [in_class(&write), in_value(&write), in_actor(&write)] {
            let diags = adr0131_diagnostics(&src);
            assert!(
                of_category(&diags, DiagnosticCategory::Tier2BlockNoReturnChannel).len() == 1,
                "{src}: {diags:?}"
            );
        }
        // A typed non-Dictionary local.
        let typed = format!("t := 0\ne := 3\ne {sel} [:k :v | t := t + v]\nt");
        let diags = adr0131_diagnostics(&in_class(&typed));
        assert!(
            of_category(&diags, DiagnosticCategory::Tier2BlockNoReturnChannel).len() == 1,
            "{typed}: {diags:?}"
        );
        // A block that writes a field (object state), not a local, is the same
        // error: the receiver's own method would run it as a closure.
        let field = format!("t := 0\ne := 3\ne {sel} [:k :v | self.n := self.n + v]\nt");
        let diags = adr0131_diagnostics(&in_actor(&field));
        assert!(
            of_category(&diags, DiagnosticCategory::Tier2BlockNoReturnChannel).len() == 1,
            "{field}: {diags:?}"
        );
        // ... but only in an actor method, the one context that inlines a
        // state-only keyed block: in a class or value-type method a self-send
        // block on such a receiver dispatches normally and is accepted.
        let selfsend = format!("t := 0\ne := 3\ne {sel} [:k :v | self plain]\nt");
        for src in [in_class(&selfsend), in_value(&selfsend)] {
            assert!(adr0131_diagnostics(&src).is_empty(), "{src}");
        }
        // A `self.n :=` write in the block (a class-variable write before
        // ADR 0153) is no Tier 2 return-channel error in a class method.
        let cvar = format!("t := 0\ne := 3\ne {sel} [:k :v | self.n := self.n + v]\nt");
        let diags = adr0131_diagnostics(&in_class(&cvar));
        assert!(
            of_category(&diags, DiagnosticCategory::Tier2BlockNoReturnChannel).is_empty(),
            "{cvar}: {diags:?}"
        );
        let selfrecv = format!("t := 0\nself {sel} [:k :v | self plain]\nt");
        for src in [in_class(&selfrecv), in_value(&selfrecv)] {
            assert!(adr0131_diagnostics(&src).is_empty(), "{src}");
        }
        // A map literal and an unknown receiver are Dictionary-inline.
        for recv in ["#{#a => 1}", "d"] {
            let body = format!("t := 0\nd := #{{#a => 1}}\n{recv} {sel} [:k :v | t := t + v]\nt");
            for src in [in_class(&body), in_value(&body), in_actor(&body)] {
                assert!(adr0131_diagnostics(&src).is_empty(), "{src}");
            }
        }
        // A closure between the frame and the construct (an opaque or stored
        // block) is not a producer frame: the write is rejected there.
        let kv = format!("#{{#a => 1}} {sel} [:k :v | t := t + v]");
        for body in [
            format!("t := 0\nself ap: [{kv}]\nt"),
            format!("t := 0\n#(1) do: [:z | self ap: [{kv}]]\nt"),
        ] {
            for src in [in_class(&body), in_value(&body)] {
                assert!(
                    !adr0131_diagnostics(&src).is_empty(),
                    "{src}: a keyed iteration in a closure was accepted"
                );
            }
        }
    }
}

#[test]
fn while_loop_in_a_loop_body_is_accepted_everywhere() {
    // BT-3746 follow-up (PR #4230): a `whileTrue:` nested as a statement in a
    // `to:do:` or `do:` body answered 0 instead of 3 in every method context.
    // ADR 0131 Phase 2b (BT-3793) lowers it as a local-threading producer in
    // the enclosing body's frame, so it answers 3 (the BUnit pins are
    // `whileInToDo`, `whileInDo` and `whileFalseInToDo` in
    // `adr0131loop_body_producer_test.bt`).
    for body in [
        "s := 0\n1 to: 3 do: [:i | [s < i] whileTrue: [s := s + 1]]\ns",
        "s := 0\n#(1, 2, 3) do: [:i | [s < i] whileTrue: [s := s + 1]]\ns",
        "s := 0\n1 to: 3 do: [:i | [s >= i] whileFalse: [s := s + 1]]\ns",
    ] {
        for src in [in_class(body), in_value(body), in_actor(body)] {
            let diags = adr0131_diagnostics(&src);
            assert!(diags.is_empty(), "{src}: {diags:?}");
        }
    }
}

/// ADR 0131 Phase 2b (BT-3793): what the loop-body producer accept does not
/// cover stays a position-check error: a closure around the construct and, in an
/// actor, a value-bearing site (`detect:ifNone:` was on this list until ADR
/// 0133 Phase 3, BT-3911).
#[test]
fn loop_body_producer_accept_stops_where_codegen_does() {
    for (body, expect_error) in [
        // ADR 0131 Phase 3c (BT-3822): an arm between the frame and the
        // construct is a `BranchArm` frame (the conditional is a producer in
        // the loop body), so the construct is a frame site in every context
        // (`whileInArmInToDo` in adr0131loop_body_producer_test.bt).
        (
            "s := 0\n1 to: 3 do: [:i | true ifTrue: [[s < i] whileTrue: [s := s + 1]]]\ns",
            [false, false, false],
        ),
        // A closure between the frame and the construct.
        (
            "s := 0\n1 to: 3 do: [:i | self ap: [[s < i] whileTrue: [s := s + 1]]]\ns",
            [true, true, true],
        ),
        // BT-4263: an evaluated block with arguments is no closure: its block
        // is an arm frame that always runs (`argWhileInToDo` answers 3).
        (
            "s := 0\n1 to: 3 do: [:i | [:k | [s < i] whileTrue: [s := s + 1]] value: 1]\ns",
            [false, false, false],
        ),
        // A search-block write inside a `do:` body answers right in every
        // context (`iter`/`outer`/`dinS` in `adr0131_statement_measured.tsv`;
        // the actor row was wrong until ADR 0133 Phase 3, BT-3911).
        (
            "t := 0\n#(1, 2) do: [:i | #(1, 2) detect: [:x | t := t + 1. x > 5] ifNone: [0]]\nt",
            [false, false, false],
        ),
        // ADR 0131 Phase 2c (BT-3796): a nested `do:` is a producer in every
        // context.
        (
            "t := 0\n#(1, 2) do: [:i | #(1, 2) do: [:j | t := t + j]]\nt",
            [false, false, false],
        ),
        // ... as a statement of a letrec loop or a fold body.
        (
            "t := 0\n1 to: 2 do: [:i | #(1, 2) do: [:j | t := t + j]]\nt",
            [false, false, false],
        ),
        // BT-3797: an actor's assigned fold in a `do:` body compiled and then
        // crashed ("expected a Dictionary"); a letrec loop frame
        // (`timesRepeat:`, `to:do:`) lowers it (`assignInjectInTimes`,
        // `assignInjectInToDo` in adr0131loop_body_producer_test.bt).
        (
            "t := 0\n#(1, 2) do: [:i | r := #(1, 2) inject: 0 into: [:a :x | t := t + x. a + x]. t := t + r]\nt",
            [false, false, true],
        ),
        (
            "t := 0\n2 timesRepeat: [r := #(1, 2) inject: 0 into: [:a :x | t := t + x. a + x]. t := t + r]\nt",
            [false, false, false],
        ),
        (
            "t := 0\n1 to: 2 do: [:i | r := #(1, 2) inject: 0 into: [:a :x | t := t + x. a + x]. t := t + r]\nt",
            [false, false, false],
        ),
        // An actor's value-bearing site in a `do:` body.
        (
            "t := 0\n#(1, 2) do: [:i | r := (#(1, 2) collect: [:x | t := t + x]) size. t := t + r]\nt",
            [false, false, true],
        ),
        // BT-3796: and under *any* enclosing actor fold frame, not only the
        // innermost one (a letrec loop inside a `do:` wrote nothing back).
        (
            "t := 0\n#(1, 2) do: [:i | 1 to: 2 do: [:k | r := #[#(1, 2) do: [:x | t := t + x], t]. t := t + r size]]\nt",
            [false, false, true],
        ),
        // A letrec loop frame alone lowers value-bearing sites, in an actor too.
        (
            "t := 0\n1 to: 2 do: [:i | r := #[#(1, 2) do: [:x | t := t + x], t]. t := t + r size]\nt",
            [false, false, false],
        ),
    ] {
        for (src, expect_error) in [in_class(body), in_value(body), in_actor(body)]
            .into_iter()
            .zip(expect_error)
        {
            let diags = adr0131_diagnostics(&src);
            let errors = of_category(&diags, DiagnosticCategory::UnthreadedLocalWrite).len()
                + of_category(&diags, DiagnosticCategory::Tier2BlockNoReturnChannel).len();
            assert_eq!(errors > 0, expect_error, "{src}: {diags:?}");
        }
    }
}

/// BT-3749 review: a statement whose actor lowering compiles its operands
/// without sequencing them (`super`, `error:`, `fieldAt:put:`, a stored-block
/// `value:` call, a self-send with a block argument) must not make a fold in
/// its operands a producer site: the fold's construct tuple would leak and
/// the write be dropped. They stay position-check errors in every context.
#[test]
fn producer_sites_stop_at_sends_that_do_not_sequence_their_operands() {
    let fold = "(#(1, 2) collect: [:x | t := t + x])";
    for body in [
        format!("r := super respondsTo: {fold} printString\nr"),
        format!("^super respondsTo: {fold} printString"),
        format!("self error: {fold} printString\nt"),
        format!("b := [:x | x]\nr := b value: {fold}\nr"),
        format!("r := self pick: [1] with: {fold}\nr"),
        format!("r := self.blk valueWithArguments: {fold}\nr"),
        format!("^self.blk valueWithArguments: {fold}"),
        format!("self.blk valueWithArguments: {fold}\nt"),
        format!("r := self.blk value: {fold}\nr"),
    ] {
        for src in [in_class(&body), in_value(&body), in_actor(&body)] {
            let diags = adr0131_diagnostics(&src);
            assert!(
                !of_category(&diags, DiagnosticCategory::UnthreadedLocalWrite).is_empty(),
                "{src}: {diags:?}"
            );
        }
    }
}

// ---------------------------------------------------------------------------
// §6: a Tier 2 block that escapes the method without a send (BT-3756)
// ---------------------------------------------------------------------------

/// The shapes in which a block that writes the method local `t` leaves the
/// method with no send: returned (explicitly, as the last statement, or via a
/// local), stored through a field, or placed in a collection
/// literal. Probed on a real build before the fix: each compiled, then raised
/// `Cannot call 'value' on Block ... captures mutable state` on the first
/// later `value`, in class, value-type and actor methods, except the actor
/// `b := [...]. self.f := b`, which ran and silently lost the write.
///
/// BT-3806 added the rows from "returned via last-statement assignment" on: a
/// returned value followed through a local assignment, the arms of an inlined
/// conditional, an evaluated literal block, an `on:do:`/`ensure:` body or a
/// `match:` arm, and a local bound more than once. Probed on a real build
/// before the fix (a `BUnit` probe calling `value` twice on the answer): every
/// one raised `Cannot call 'value' on Block via perform: (... the block
/// captures mutable state ...)` in class, value-type and actor methods,
/// except the actor's last-statement `b := [...]`, which answered `nil` (the
/// block was lost, and `nil value` raised `does_not_understand`).
/// Each is `(name, body)`.
const ESCAPE_SHAPES: &[(&str, &str)] = &[
    ("explicit return", "^[t := t + 1]"),
    ("implicit return", "[t := t + 1]"),
    ("returned local", "b := [t := t + 1]\n^b"),
    ("implicit returned local", "b := [t := t + 1]\nb"),
    ("returned in a branch", "true ifTrue: [^[t := t + 1]]\nnil"),
    ("list literal", "#([t := t + 1])"),
    ("array literal", "#[[t := t + 1]]"),
    ("map literal", "#{#a => [t := t + 1]}"),
    ("local in array", "b := [t := t + 1]\n#[b]"),
    ("local in list", "b := [t := t + 1]\n#(b)"),
    (
        "local stored in a field",
        "b := [t := t + 1]\nself.n := b\nnil",
    ),
    ("write-only block", "^[t := 5]"),
    ("parenthesized", "^([t := t + 1])"),
    (
        "returned via last-statement assignment",
        "b := [t := t + 1]",
    ),
    ("returned assignment", "^(b := [t := t + 1])"),
    ("returned unparenthesized assignment", "^b := [t := t + 1]"),
    (
        "local returned through an assignment",
        "b := [t := t + 1]\n^(c := b)",
    ),
    (
        "implicit branch value",
        "true ifTrue: [[t := t + 1]] ifFalse: [[0]]",
    ),
    (
        "returned branch value",
        "^true ifTrue: [[t := t + 1]] ifFalse: [[0]]",
    ),
    ("one-armed branch value", "true ifTrue: [[t := t + 1]]"),
    (
        "nil-test branch value",
        "nil ifNil: [[t := t + 1]] ifNotNil: [:v | [v]]",
    ),
    (
        "nested branch value",
        "true ifTrue: [false ifTrue: [0] ifFalse: [[t := t + 1]]] ifFalse: [0]",
    ),
    (
        "branch assigning the block",
        "true ifTrue: [b := [t := t + 1]] ifFalse: [nil]",
    ),
    (
        "branch value stored in a local",
        "b := true ifTrue: [[t := t + 1]] ifFalse: [[0]]\n^b",
    ),
    ("evaluated block value", "[[t := t + 1]] value"),
    (
        "on:do: body value",
        "[[t := t + 1]] on: Error do: [:e | nil]",
    ),
    (
        "on:do: handler value",
        "[nil] on: Error do: [:e | [t := t + 1]]",
    ),
    ("ensure: body value", "[[t := t + 1]] ensure: [nil]"),
    (
        "match arm value",
        "#a match: [#a -> [t := t + 1]; _ -> nil]",
    ),
    ("reassigned local", "b := nil\nb := [t := t + 1]\n^b"),
    (
        "local in a branch",
        "b := [t := t + 1]\ntrue ifTrue: [b] ifFalse: [nil]",
    ),
    // BT-3859: a local that aliases a block-valued local, directly or through
    // a conditional arm, counts as that block.
    ("returned alias", "b := [t := t + 1]\nc := b\n^c"),
    ("alias in a literal", "b := [t := t + 1]\nc := b\n#[c]"),
    (
        "alias of a branch value",
        "b := true ifTrue: [[t := t + 1]] ifFalse: [nil]\nc := b\n^c",
    ),
    (
        "alias through a branch",
        "b := [t := t + 1]\nc := true ifTrue: [b] ifFalse: [nil]\n^c",
    ),
    (
        "alias of an arm-local binding",
        "c := true ifTrue: [b := [t := t + 1]. b] ifFalse: [nil]\n^c",
    ),
    ("alias as the last statement", "b := [t := t + 1]\nc := b"),
    (
        "branch value as the last statement",
        "b := true ifTrue: [[t := t + 1]] ifFalse: [[0]]",
    ),
    (
        "reassigned local as the last statement",
        "b := nil\nb := [t := t + 1]",
    ),
];

/// The [`ESCAPE_SHAPES`] whose block is the value of the method body's last
/// statement, a local assignment: the method answers the assigned value in
/// every context, actor methods included (BT-3882), so the block is returned
/// from the method.
const LAST_STATEMENT_ASSIGNMENT_SHAPES: &[&str] = &[
    "returned via last-statement assignment",
    "alias as the last statement",
    "branch value as the last statement",
    "reassigned local as the last statement",
];

/// BT-3859: the [`ESCAPE_SHAPES`] whose block writes `u`, a local first bound
/// in a conditional arm the value passes through, rather than the method
/// local `t`. Probed before the fix: each compiled, and the first `value` of
/// the answer raised `captures mutable state` in class, value-type and actor
/// methods.
const ARM_LOCAL_ESCAPE_SHAPES: &[(&str, &str)] = &[
    (
        "arm-local write in a returned binding",
        "b := true ifTrue: [u := 0. [u := u + 1]] ifFalse: [nil]\n^b",
    ),
    (
        "arm-local write in a binding in a literal",
        "b := true ifTrue: [u := 0. [u := u + 1]] ifFalse: [nil]\n#[b]",
    ),
    (
        "arm-local write through an alias",
        "b := true ifTrue: [u := 0. [u := u + 1]] ifFalse: [nil]\nc := b\n^c",
    ),
    (
        "arm-local write in a nested arm",
        "b := true ifTrue: [u := 0. false ifTrue: [0] ifFalse: [[u := u + 1]]] ifFalse: [nil]\n^b",
    ),
];

#[test]
fn section6_escaping_blocks_are_errors_in_every_context() {
    let rows = ESCAPE_SHAPES
        .iter()
        .map(|&(name, body)| (name, body, "t"))
        .chain(
            ARM_LOCAL_ESCAPE_SHAPES
                .iter()
                .map(|&(name, body)| (name, body, "u")),
        );
    for (name, body, local) in rows {
        for (context, src) in [
            ("class", in_class(body)),
            ("value", in_value(body)),
            ("actor", in_actor(body)),
        ] {
            let diags = adr0131_diagnostics(&src);
            let s6 = of_category(&diags, DiagnosticCategory::Tier2BlockNoReturnChannel);
            assert_eq!(s6.len(), 1, "{name} in {context}: {src}\n{diags:?}");
            let d = s6[0];
            assert_eq!(d.severity, Severity::Error, "{name} in {context}");
            assert!(
                d.message
                    .starts_with(&format!("`{local}` is assigned in a block ")),
                "{name} in {context}: {}",
                d.message
            );
            let hint = d.hint.as_deref().unwrap_or_default();
            assert!(
                hint.contains("assign it where"),
                "{name} in {context}: {hint}"
            );
            let at = &src[d.span.start() as usize..d.span.end() as usize];
            assert!(
                at.starts_with(&format!("{local} := ")),
                "{name} in {context}: at `{at}`"
            );
            assert!(
                d.notes.iter().any(|n| n.message.contains("(ADR 0133)")),
                "{name} in {context}"
            );
        }
    }
}

#[test]
fn section6_escape_points_at_the_assignment_with_a_note_at_the_block() {
    let src = in_class("^[t := t + 1]");
    let diags = adr0131_diagnostics(&src);
    assert_eq!(diags.len(), 1, "{diags:?}");
    assert_eq!(
        diags[0].span.start() as usize,
        src.find("t := t + 1]").unwrap()
    );
    assert!(diags[0].message.contains("returned from `probe`"));
    let block = src.find("[t := t + 1]").unwrap();
    assert!(
        diags[0]
            .notes
            .iter()
            .any(|n| n.span.is_some_and(|s| s.start() as usize == block)),
        "{diags:?}"
    );

    // A local bound to the block is reported where it is bound, whatever the
    // local does later (an alias, a return, a field store).
    for body in [
        "b := [t := t + 1]\n^b",
        "b := [t := t + 1]\nc := b\n^c",
        "b := [t := t + 1]\nself.n := b\nnil",
    ] {
        let src = in_actor(body);
        let diags = adr0131_diagnostics(&src);
        assert_eq!(diags.len(), 1, "{body}: {diags:?}");
        assert!(
            diags[0].message.contains("stored in `b`"),
            "{body}: {diags:?}"
        );
    }
    let src = in_class("#([t := t + 1])");
    assert!(
        adr0131_diagnostics(&src)[0]
            .message
            .contains("placed in a collection literal")
    );
}

/// A block literal assigned straight to a field is reported once per method
/// kind: by §6 in a class method (`self.h := [...]`), by
/// the block analyzer's BT-2809 error for an instance (so the
/// `bt2809_mixed_...produces_one_error` test keeps its single diagnostic).
/// This pins that no context lets it through.
#[test]
fn section6_field_stored_literal_is_an_error_in_every_context() {
    let body = "self.n := [t := t + 1]\nnil";
    assert_eq!(section6_errors(&in_class(body)), 1);
    for src in [in_value(body), in_actor(body)] {
        let all = analyse_full(&parse_bt(&src), AnalysisContext::default())
            .result
            .diagnostics;
        let reported = all.iter().filter(|d| {
            d.severity == Severity::Error
                && d.message.contains("cannot mutate captured variable 't'")
        });
        assert_eq!(reported.count(), 1, "{src}: {all:?}");
    }
}

#[test]
fn section6_escaping_blocks_that_write_no_outer_local_are_accepted() {
    // Own locals, block parameters and reads need no write-back; in an actor a
    // field write has a home that outlives the method frame.
    for body in [
        "^[:x | x + 1]",
        "^[:x | y := x. y + 1]",
        "^[t + 1]",
        "#([:x | x], [t])",
        "b := [:x | y := x. y]\n^b",
        "b := [t + 1]\n#[b]",
        "^[:t | t := t + 1]",
    ] {
        for src in [in_class(body), in_value(body), in_actor(body)] {
            assert_eq!(section6_errors(&src), 0, "{src}");
        }
    }
}

/// BT-3922 (ADR 0133) rejected an escaping block that assigns `self.field`; ADR
/// 0137 lifts it for an actor field (and lifted it for a class variable, before
/// ADR 0153 removed them): the block writes the
/// actor's state through the cell when it runs inside the actor, and a write
/// from another process raises `actor_state_unreachable` at run time. A
/// value-type method cannot assign a slot, so the error there is not this one.
#[test]
fn section6_escaping_block_that_writes_a_field_is_accepted_in_an_actor_and_a_class() {
    for body in [
        "^[self.n := self.n + 1]",
        "b := [self.n := self.n + 1]\n^b",
        "#[[self.n := self.n + 1]]",
        "self.items foo: [self.n := self.n + 1]\nnil",
        "self foo: [self.n := self.n + 1]\nnil",
        "^[:x | #(1) do: [:y | self.n := y]]",
    ] {
        for src in [in_value(body), in_class(body), in_actor(body)] {
            assert_eq!(
                section6_errors(&src),
                0,
                "{src}: {:?}",
                adr0131_diagnostics(&src)
            );
        }
    }
}

/// ADR 0137: a block literal stored straight into a field that assigns a field
/// is accepted in class and actor methods (a value-type method's slot
/// assignment is the "Cannot assign to slot" error).
#[test]
fn section6_field_stored_literal_that_writes_a_field_is_accepted() {
    let body = "self.h := [:x | self.n := self.n + x]\nnil";
    for src in [in_class(body), in_actor(body), in_value(body)] {
        assert_eq!(section6_errors(&src), 0, "{src}");
    }
}

/// BT-3922: in a class method a `Dictionary` lookup handler that writes only a
/// field is not an escape;
/// `stdlib/test/lookup_field_write_test.bt` proves the write survives.
#[test]
fn section6_lookup_handler_that_writes_a_class_side_field_is_not_an_escape() {
    for (body, actor_errors) in [
        (
            "self.cache at: 1 ifAbsent: [self.misses := self.misses + 1. nil]\nnil",
            0,
        ),
        (
            "x := self.cache at: 1 ifAbsent: [self.misses := self.misses + 1. 0]\n^x",
            0,
        ),
        // One diagnostic per writing handler.
        (
            "self.cache at: 1 ifPresent: [:v | self.hits := self.hits + 1. v] ifAbsent: [self.misses := 1. nil]\nnil",
            0,
        ),
        (
            "^self.cache at: 1 ifAbsent: [self.misses := self.misses + 1. nil]",
            0,
        ),
    ] {
        let src = in_class(body);
        assert_eq!(
            section6_errors(&src),
            0,
            "{src}: {:?}",
            adr0131_diagnostics(&src)
        );
        // ADR 0137: an actor method runs the handler as a closure over the
        // cell, so its field write is kept and the handler is no escape; a
        // value-type method cannot assign a slot, and that error already
        // covers the write.
        let src = in_actor(body);
        assert_eq!(
            section6_errors(&src),
            actor_errors,
            "{src}: {:?}",
            adr0131_diagnostics(&src)
        );
        assert_eq!(section6_errors(&in_value(body)), 0, "{body}");
    }
}

/// BT-3922: where "Cannot assign to slot" does not fire (a `TestCase` subclass
/// and a plain `Object` subclass), an escaping block that writes a field is
/// reported by §6, or the write would be dropped silently. A true `Value`
/// subclass gets only the slot error.
#[test]
fn section6_field_write_in_testcase_and_object_methods_is_an_error() {
    for body in [
        "self.cache at: 1 ifAbsent: [self.misses := self.misses + 1. nil]\nnil",
        "^[self.n := self.n + 1]",
        "b := [self.n := self.n + 1]\n^b",
    ] {
        for src in [in_testcase(body), in_object(body)] {
            assert_eq!(
                section6_errors(&src),
                1,
                "{src}: {:?}",
                adr0131_diagnostics(&src)
            );
        }
        assert_eq!(section6_errors(&in_value(body)), 0, "{body}");
    }
}

/// BT-3952 (ADR 0133 amendment) rejected every actor block that reads
/// `self.field` and escapes, because it saw the `State` from when it was made.
/// ADR 0137: such a block reads the actor's current fields when it runs inside
/// the actor (and the values it was made with elsewhere), so every one of
/// these shapes compiles.
#[test]
fn section6_actor_block_that_reads_a_field_and_escapes_is_accepted() {
    for body in [
        "self foo: [self.n]\nnil",
        "super foo: [self.n]\nnil",
        "self foo: [:x | x + self.n]\nnil",
        // Through a nested, non-inlined block.
        "self foo: [self.items collect: [:x | x + self.n]]\nnil",
        "self foo: [self.flag ifTrue: [self.n] ifFalse: [0]]\nnil",
        "^[self.n]",
        "self.h := [self.n]\nnil",
        "#[[self.n]]",
        "self do: [:x | self.n]\nnil",
        // Bound to a local, then escaping (measured: `^b` answers stale).
        "b := [self.n]\n^b",
        "b := [self.n]\nself foo: b\nnil",
        "b := [self.n]\nself.h := b\nnil",
        "b := [self.n]\n#[b]",
        // The reflective read is a field read too.
        "self foo: [self fieldAt: #n]\nnil",
        "super foo: [super fieldAt: #n]\nnil",
        "^[self fieldAt: #n]",
        "self.h := [self fieldAt: #n]\nnil",
        "#[[self fieldAt: #n]]",
        "self foo: [:k | self fieldAt: k]\nnil",
        "b := [self fieldAt: #n]\n^b",
        "b := [self fieldAt: #n]\nself foo: b\nnil",
        "b := [self fieldAt: #n]\nself.n := 5\nb value",
        "^[self fieldAt: #n; yourself]",
        // A cascade to `self` dispatches to the actor's own method.
        "self foo: [self.n]; yourself\nnil",
        "super foo: [self.n]; yourself\nnil",
        "b := [self.n]\nself foo: b; yourself\nnil",
        // The blocks a collection operation answers leave with its result.
        "^self.items collect: [:x | [self.n]]",
        // A cascade to `self` may change the state.
        "b := [self.n]\nself bump; yourself\nb value",
        // Followed through an alias, a capture, and a rebinding that may run.
        "b := [self.n]\nc := b\n^c",
        // A wrapper that captures a tracked local holds its blocks.
        "b := [self.n]\nc := [b value]\n^c",
        "b := [self.n]\nc := [b value]\nself.n := 5\nc value",
        // A loop condition re-runs after a body that changes the state.
        "b := [self.n]\n[b value < 10] whileTrue: [self.n := self.n + 1]\nnil",
        "b := [self.n]\n[b value < 10] whileFalse: [self bump]\nnil",
        // Handed to another object after a write: it may call the block.
        "b := [self.n]\nself.n := 1\nother foo: b\nnil",
        "b := [self.n]\n^[b value]",
        "b := [self.n]\nself.h := [b value]\nnil",
        "b := [self.n]\nself foo: [b value]\nnil",
        "b := [self.n]\nself.flag ifTrue: [b := [1]]\n^b",
        // Called after something that may change the state (measured: a field
        // write or a self-send between the binding and the call reads stale).
        "b := [self.n]\nself.n := 5\nb value",
        "b := [self.n]\nself bump\nb value",
        "b := [self.n]\nself.flag ifTrue: [self.n := 1]\nb value",
        // In a loop whose body may change it, before or after the call.
        "b := [self.n]\nself.items do: [:x | self.n := x. b value]\nnil",
        "b := [self.n]\nself.items do: [:x | b value. self.n := x]\nnil",
        "b := [self.n]\nself.items do: [:x | self bump. b value]\nnil",
    ] {
        let src = in_actor(body);
        assert_eq!(
            section6_errors(&src),
            0,
            "{src}: {:?}",
            adr0131_diagnostics(&src)
        );
    }
}

/// BT-3952: the shapes that answer right keep compiling: a block run in place
/// by an inlined construct, passed to a non-self receiver, passed in as a
/// value, or in a context where a field read is not a stale `State` read.
#[test]
fn section6_actor_block_that_reads_a_field_in_place_is_not_an_error() {
    for body in [
        // Inlined control flow and collection messages on a non-self receiver.
        "self.items do: [:x | self.n]\nnil",
        "self.items detect: [:x | x > self.n] ifNone: [self.n]\nnil",
        "self.flag ifTrue: [self.n] ifFalse: [0]\nnil",
        "self.items collect: [:x | x + self.n]\nnil",
        // A non-self receiver runs its own code, not this actor's.
        "other foo: [self.n]\nnil",
        "self.peer foo: [self.n]\nnil",
        // The value is passed in, not read in the block.
        "self foo: self.n\nnil",
        "self foo: [:v | v + 1]\nnil",
        // A block that does not read a field of `self`.
        "self foo: [other.n]\nnil",
        "^[:x | x + 1]",
        // A local block run at once, before any write, answers right
        // (measured); with nothing that may change the state in between.
        "b := [self.n]\nb value",
        "b := [self.n]\nself.items do: [:x | b value]\nnil",
        "b := [self.n]\nb value\nself.n := 1\nnil",
        // Read directly in the method body, not in a block.
        "self foo: (self fieldAt: #n)\nnil",
        "x := self fieldAt: #n\n^x",
        "b := [self fieldAt: #n]\nb value",
        "b := [self.n]\nself.items do: [:x | b value. x]\nnil",
        // The operands run before the write or the self-send itself.
        "b := [self.n]\nself.n := b value + 1\nnil",
        // Handed to another object with nothing in between: like the literal.
        "b := [self.n]\nother foo: b\nnil",
        // A condition over a body that changes nothing.
        "b := [self.n]\n[b value < 10] whileTrue: [self.items add: 1]\nnil",
        "b := [self.n]\nself foo: b value\nnil",
        // A parameter that shadows the local is another variable.
        "b := [self.n]\nself.items do: [:b | self record: b]\nnil",
        "b := [self.n]\nself.items do: [:b | self.h := b]\nnil",
        // The local is rebound to a block that reads no field.
        "b := [self.n]\nb := [1]\n^b",
        // A class-builder method body rebinds `self` to its parameter.
        "^#{#get => [:self | self.n]}",
    ] {
        let src = in_actor(body);
        assert_eq!(
            section6_errors(&src),
            0,
            "{src}: {:?}",
            adr0131_diagnostics(&src)
        );
    }
    // A class method has no slots (ADR 0153), and a value type's fields
    // never change: neither can go stale.
    for body in [
        "self foo: [self.n]\nnil",
        "^[self.n]",
        "self.h := [self.n]\nnil",
    ] {
        assert_eq!(section6_errors(&in_class(body)), 0, "{body}");
        assert_eq!(section6_errors(&in_value(body)), 0, "{body}");
    }
}

/// BT-3952 rejected a stored, returned or placed block that sends to `self` or
/// `super`, because it dispatched against the `State` it captured. ADR 0137: a
/// self-send in a block is a message to the actor on its live state when the
/// block runs inside the actor (and a message to the actor elsewhere), so
/// every one of these shapes compiles.
#[test]
fn section6_actor_block_that_sends_to_self_and_is_stored_is_accepted() {
    for body in [
        "^[self total]",
        "^[super total]",
        "self.h := [self total]\nnil",
        "#[[self total]]",
        "^[:x | #(1) do: [:y | self record: y]]",
        "b := [self total]\n^b",
        "b := [self total]\nself.h := b\nnil",
        "b := [self total]\n#[b]",
        "^self.items collect: [:x | [self total]]",
        "^[self foo; bar]",
        // Followed through a capture and an alias.
        "b := [self total]\n^[b value]",
        "b := [self total]\nc := b\n^c",
    ] {
        let src = in_actor(body);
        assert_eq!(
            section6_errors(&src),
            0,
            "{src}: {:?}",
            adr0131_diagnostics(&src)
        );
    }
    for body in [
        // Passed to the actor's own method: BT-3936's runtime check.
        "self each: [:x | self record: x]\nnil",
        "self each: [self total]\nnil",
        // Run in place, or a local called later.
        "self.items do: [:x | self record: x]\nnil",
        "b := [self total]\nb value",
        "b := [self total]\nself bump\nb value",
        "b := [self total]\nself each: b\nnil",
        // The value is computed first and captured.
        "t := self total\n^[t]",
    ] {
        let src = in_actor(body);
        assert_eq!(
            section6_errors(&src),
            0,
            "{src}: {:?}",
            adr0131_diagnostics(&src)
        );
    }
    // Class methods and value types are not actors.
    for body in ["^[self total]", "self.h := [self total]\nnil"] {
        assert_eq!(section6_errors(&in_class(body)), 0, "{body}");
        assert_eq!(section6_errors(&in_value(body)), 0, "{body}");
    }
}

/// A field write in a block that the compiler lowers in place, or that never
/// leaves the method, is not an escape.
#[test]
fn section6_in_place_field_writes_are_not_escapes() {
    for body in [
        "#(1, 2) do: [:x | self.n := self.n + x]\nnil",
        "true ifTrue: [self.n := 1] ifFalse: [self.n := 2]\nnil",
        "[self.n := 1] value\nnil",
        // A class-builder method body takes `self` as a parameter.
        "^#{#bump => [:self | self.n := self.n + 1]}",
    ] {
        for src in [in_class(body), in_value(body), in_actor(body)] {
            assert_eq!(section6_errors(&src), 0, "{src}");
        }
    }
    // A returned block that only READS a field is no write and no error
    // anywhere (ADR 0137: an actor block reads the live fields inside the
    // actor; a class method has no slots, ADR 0153).
    let body = "^[:x | x + self.n]";
    assert_eq!(section6_errors(&in_class(body)), 0);
    assert_eq!(section6_errors(&in_value(body)), 0);
    assert_eq!(section6_errors(&in_actor(body)), 0);
}

#[test]
fn section6_non_escaping_uses_are_not_escapes() {
    assert_eq!(
        section6_errors(&in_class("true ifTrue: [t := t + 1]\n^t")),
        0
    );
    assert_eq!(
        section6_errors(&in_class("#(1, 2) do: [:x | t := t + x]\n#[t, t]")),
        0
    );
}

/// BT-3806: the value a returned operand is followed through is only what the
/// method answers. A block that is not the value of the last statement of an
/// arm and the cleanup of an `ensure:` are discarded, so they do not escape;
/// nor does a block that is evaluated in place.
#[test]
fn section6_values_that_are_not_returned_are_not_escapes() {
    for body in [
        "true ifTrue: [[t := t + 1]. 0] ifFalse: [0]",
        "[0] ensure: [[t := t + 1]]",
        "true ifTrue: [t := t + 1] ifFalse: [t := 0]",
        "b := [t := t + 1] value",
        "#(1) do: [:x | [t := t + x]]",
    ] {
        for src in [in_class(body), in_value(body), in_actor(body)] {
            assert_eq!(
                section6_errors(&src),
                0,
                "{src}: {:?}",
                adr0131_diagnostics(&src)
            );
        }
    }
    // ADR 0133: storing the block in a local is the escape, so rebinding the
    // local before it is returned no longer clears it (BT-3806, BT-3859
    // accepted these).
    for body in [
        "b := [t := t + 1]\nb := nil\n^b",
        "b := [t := t + 1]\nc := b\nnil",
        "x := [[t := t + 1]]\nnil",
        "x := true ifTrue: [[t := t + 1]] ifFalse: [nil]\nnil",
        "b := [t := t + 1]\nc := b\nc := nil\n^c",
        "b := [t := t + 1]\nc := nil\n#(1) do: [:b | c := b]\n^c",
    ] {
        for src in [in_class(body), in_value(body), in_actor(body)] {
            assert_eq!(
                section6_errors(&src),
                1,
                "{src}: {:?}",
                adr0131_diagnostics(&src)
            );
        }
    }
}

/// A local assigned more than once is reported once per block it is bound to.
#[test]
fn section6_escape_reports_every_stored_block_of_a_reassigned_local() {
    let src = in_class("b := [t := t + 1]\nb := [t := t + 2]\n^b");
    let s6: Vec<_> = adr0131_diagnostics(&src)
        .into_iter()
        .filter(|d| d.category == Some(DiagnosticCategory::Tier2BlockNoReturnChannel))
        .collect();
    assert_eq!(s6.len(), 2, "{s6:?}");
    assert_eq!(
        s6[1].span.start() as usize,
        src.find("t := t + 2]").unwrap()
    );
}

/// BT-3858 (ADR 0133): the REPL root reports the same diagnostic as a method
/// (surface parity): a block that is the input's value, stored in a session
/// binding, or placed in a literal escapes.
#[test]
fn section6_escape_in_a_repl_expression_list_is_checked() {
    for (src, message) in [
        (
            "[t := t + 1]",
            "`t` is assigned in a block that is the value of the expression",
        ),
        (
            "b := [t := t + 1]",
            "`t` is assigned in a block stored in `b`",
        ),
        (
            "d := #([t := t + 100])",
            "`t` is assigned in a block placed in a collection literal",
        ),
        (
            "c := true ifTrue: [[t := t + 10]] ifFalse: [[0]]",
            "`t` is assigned in a block stored in `c`",
        ),
    ] {
        let diags = adr0131_diagnostics_with(src, &["t"]);
        let s6 = of_category(&diags, DiagnosticCategory::Tier2BlockNoReturnChannel);
        assert_eq!(s6.len(), 1, "{src}: {diags:?}");
        assert_eq!(s6[0].message.as_str(), message, "{src}");
    }
    // The inline shapes still compile at the REPL.
    for src in [
        "#(1, 2, 3) do: [:x | t := t + x]",
        "[t < 10] whileTrue: [t := t + 1]",
        "[t := t + 1] value",
    ] {
        let diags = adr0131_diagnostics_with(src, &["t"]);
        assert!(
            of_category(&diags, DiagnosticCategory::Tier2BlockNoReturnChannel).is_empty(),
            "{src}: {diags:?}"
        );
    }
}

// ---------------------------------------------------------------------------
// BT-3817: a `match:` arm that assigns an outer local; BT-3947 (closes BT-3875)
// lowers it
// ---------------------------------------------------------------------------

/// BT-3947: a `match:` whose arm writes an outer local is a local-threading
/// producer (each arm a `BranchArm` frame), so it is accepted at the method root
/// (a statement, an assignment's value, an operand, the last expression) in every
/// context; the arms were a compile error (BT-3817) until then.
#[test]
fn match_arm_writing_an_outer_local_is_a_producer_in_every_context() {
    for body in [
        "#a match: [#a -> (t := t + 1); _ -> 0]\nt",
        "r := #a match: [#a -> (t := t + 1); _ -> 0]\n#[r, t]",
        "#a match: [#a -> (t := t + 1); _ -> 0]",
        "r := 1 + (#a match: [#a -> (t := 5); _ -> 0])\n#[r, t]",
        "#a match: [#a -> self ap: (t := t + 1); _ -> 0]\nt",
        "x := 3 match: [3 -> t := 7; _ -> 0]\nt",
        // A nested `match:` is a producer in its enclosing arm's frame, and an
        // inner arm's pattern variable shadows the outer local.
        "#a match: [#a -> (3 match: [y -> (t := t + y)]); _ -> 0]\nt",
        "x := 0\n#a match: [#a -> (3 match: [x -> (x := x + 1)]); _ -> 0]\nx",
        // In a loop body and in a conditional arm.
        "#(1, 2) do: [:e | e match: [1 -> (t := t + 1); _ -> (t := t + 10)]]\nt",
        "true ifTrue: [#a match: [#a -> (t := t + 1); _ -> 0]]\nt",
    ] {
        for src in [in_class(body), in_value(body), in_actor(body)] {
            let diags = adr0131_diagnostics(&src);
            assert!(diags.is_empty(), "{src}: {diags:?}");
        }
    }
}

/// What stays a structured error: a `match:` arm write that is not a producer
/// here. A guard runs before any arm is chosen, in no frame of the arm's, so a
/// write there is never threaded; and a `match:` that is the subject of another
/// is not at a producer site.
#[test]
fn match_arm_write_that_is_not_a_producer_stays_a_structured_error() {
    for body in [
        "#a match: [x when: [(t := t + 1) > 0] -> 1; _ -> 0]\nt",
        "(#a match: [#a -> (t := t + 1); _ -> 0]) match: [_ -> 1]\nt",
        // The subject assigns the local an arm also writes: evaluated before the
        // arms' scratch map is seeded, so the assignment would be lost.
        "(t := 5) match: [1 -> (t := 100); _ -> 0]\nt",
        // An unrelated local is no better: codegen does not sequence the subject
        // before the arms' scratch map is seeded.
        "(m := 5) match: [5 -> (t := 100); _ -> 0]\nt",
    ] {
        for src in [in_class(body), in_value(body), in_actor(body)] {
            let diags = adr0131_diagnostics(&src);
            let errors = of_category(&diags, DiagnosticCategory::UnthreadedLocalWrite);
            assert!(
                errors
                    .iter()
                    .any(|e| e.message.contains("`match:` arm writes outer local `t`")),
                "{src}: {diags:?}"
            );
        }
    }
}

#[test]
fn match_arm_binding_its_own_local_or_the_match_value_is_accepted() {
    for body in [
        "t := #a match: [#a -> 5; _ -> 0]\nt",
        "#a match: [#a -> (m := 1); _ -> 0]\nt",
        "#a match: [#a -> (t + 1); _ -> 0]",
        // The arm rebinds its own pattern variable.
        "3 match: [x -> (x := x + 1)]\nt",
        "#(1, 2) match: [{a, b} -> (a := a + b)]\nt",
    ] {
        for src in [in_class(body), in_value(body), in_actor(body)] {
            let diags = adr0131_diagnostics(&src);
            assert!(diags.is_empty(), "{src}: {diags:?}");
        }
    }
}

// ---------------------------------------------------------------------------
// ADR 0131 Phase 2d (BT-3798): `Dictionary at:ifAbsent:` as a producer
// ---------------------------------------------------------------------------

#[test]
fn dictionary_lookup_handler_write_is_a_producer_in_every_method_context() {
    // A statement, an assignment's value, an operand, a `^` value and the last
    // expression, with the handler reading and write-only, and the lookup
    // parenthesised.
    for body in [
        "d := #{#a => 1}\nd at: #k ifAbsent: [t := t + 1]\nt",
        "d := #{#a => 1}\nr := d at: #k ifAbsent: [t := t + 1. 0]\n#[r, t]",
        "d := #{#a => 1}\nr := d at: #k ifAbsent: [t := 7. 0]\n#[r, t]",
        "d := #{#a => 1}\nr := 1 + (d at: #k ifAbsent: [t := t + 1. 5])\n#[r, t]",
        "d := #{#a => 1}\nr := t + (d at: #k ifAbsent: [t := t + 1. 5])\n#[r, t]",
        "d := #{#a => 1}\n^(d at: #k ifAbsent: [t := t + 1. 5]) + t",
        "d := #{#a => 1}\n(d at: #k ifAbsent: [t := t + 1])\nt",
        "d := #{#a => 1}\nd at: #k ifAbsent: [t := t + 1. 3]",
        // The key and receiver are ordinary operands.
        "d := #{#a => 1}\nr := d at: t ifAbsent: [t := t + 1. 0]\n#[r, t]",
        // In an arm of a conditional producer and a protected body.
        "d := #{#a => 1}\nr := nil\n(t < 3) ifTrue: [r := d at: #k ifAbsent: [t := t + 1. 0]]\n#[r, t]",
        "d := #{#a => 1}\nr := [d at: #k ifAbsent: [t := t + 1. 0]] on: Error do: [:e | -1]\n#[r, t]",
        // The handler holds a loop, a conditional and another lookup.
        "d := #{#a => 1}\nr := d at: #k ifAbsent: [#(1, 2) do: [:x | t := t + x]. 0]\n#[r, t]",
        "d := #{#a => 1}\nr := d at: #k ifAbsent: [(t < 3) ifTrue: [t := t + 1. 1] ifFalse: [2]]\n#[r, t]",
        "d := #{#a => 1}\nr := d at: #k ifAbsent: [d at: #z ifAbsent: [t := t + 1. 4]]\n#[r, t]",
        // BT-3839: a statement of a loop or fold body, in an arm of a
        // conditional producer around the loop, and nested in two frames.
        "d := #{#a => 1}\n#(1, 2) do: [:x | d at: #k ifAbsent: [t := t + x]]\nt",
        "d := #{#a => 1}\n(t < 3) ifTrue: [#(1, 2) do: [:x | d at: #k ifAbsent: [t := t + x]]]\nt",
        "d := #{#a => 1}\n1 to: 2 do: [:i | #(1, 2) do: [:x | d at: x ifAbsent: [t := t + 1]]]\nt",
        "d := #{#a => 1}\n[t < 3] whileTrue: [d at: #k ifAbsent: [t := t + 1]]\nt",
    ] {
        for src in [in_class(body), in_value(body), in_actor(body)] {
            let diags = adr0131_diagnostics(&src);
            assert!(diags.is_empty(), "{src}: {diags:?}");
        }
    }
}

#[test]
fn dictionary_lookup_handler_write_in_a_loop_or_fold_body_is_a_producer() {
    // BT-3839: the value of an assignment or an operand in a letrec loop body
    // is a producer site in every method context; the same sites in an actor
    // fold body are value-bearing sites the actor fold frame does not lower
    // (`is_actor_fold_value_site`, BT-3797), so the actor keeps the error there,
    // exactly as for a conditional.
    for body in [
        "d := #{#a => 1}\n1 to: 2 do: [:i | r := d at: #k ifAbsent: [t := t + i. 0]]\nt",
        "d := #{#a => 1}\n2 timesRepeat: [r := 1 + (d at: #k ifAbsent: [t := t + 1. 0])]\nt",
    ] {
        for src in [in_class(body), in_value(body), in_actor(body)] {
            let diags = adr0131_diagnostics(&src);
            assert!(diags.is_empty(), "{src}: {diags:?}");
        }
    }
    for body in [
        "d := #{#a => 1}\n#(1, 2) do: [:x | r := d at: #k ifAbsent: [t := t + x. 0]]\nt",
        "d := #{#a => 1}\nr := #(1, 2) inject: 0 into: [:a :x | a + (d at: x ifAbsent: [t := t + 1. 0])]\n#[r, t]",
    ] {
        for src in [in_class(body), in_value(body)] {
            let diags = adr0131_diagnostics(&src);
            assert!(diags.is_empty(), "{src}: {diags:?}");
        }
        assert!(!adr0131_diagnostics(&in_actor(body)).is_empty(), "{body}");
    }
}

#[test]
fn dictionary_lookup_that_the_producer_cannot_lower_keeps_the_section6_error() {
    for body in [
        // A block key is a block value too.
        "d := #{#a => 1}\nr := d at: [t := t + 1. #k] ifAbsent: [0]\n#[r, t]",
        // The handler takes a parameter: the primitive calls it with none.
        "d := #{#a => 1}\nr := d at: #k ifAbsent: [:x | t := t + 1. 0]\n#[r, t]",
        // A cascade message is never inlined.
        "d := #{#a => 1}\nd at: #k ifAbsent: [t := t + 1]; yourself\nt",
        // In a closure that is not inlined (BT-3839 keeps this: the lookup
        // producer has no frame there), alone and in a loop body.
        "d := #{#a => 1}\nb := [d at: #k ifAbsent: [t := t + 1. 0]]\nb value",
        "d := #{#a => 1}\n#(1, 2) do: [:x | self ap: [d at: x ifAbsent: [t := t + 1. 0]]]\nt",
    ] {
        for src in [in_class(body), in_value(body), in_actor(body)] {
            let diags = adr0131_diagnostics(&src);
            assert!(!diags.is_empty(), "{src}");
        }
    }
}

#[test]
fn lookup_selectors_that_dictionary_does_not_implement_stay_rejected() {
    // `Dictionary` does not implement `at:ifAbsentPut:` or
    // `removeKey:ifAbsent:` (permanently: it is immutable; pinned against the
    // class hierarchy by `dictionary_inline_rows_are_dictionary_selectors`), so
    // those rows have no behaviour to lower: a handler that writes an outer
    // local is a §6 error in every context and position.
    for body in [
        "d := #{#a => 1}\nr := d at: #k ifAbsentPut: [t := t + 1. 0]\n#[r, t]",
        "d := #{#a => 1}\nr := d removeKey: #k ifAbsent: [t := t + 1. 0]\n#[r, t]",
    ] {
        for src in [in_class(body), in_value(body), in_actor(body)] {
            let diags = adr0131_diagnostics(&src);
            assert_eq!(
                of_category(&diags, DiagnosticCategory::Tier2BlockNoReturnChannel).len(),
                1,
                "{src}: {diags:?}"
            );
        }
    }
}

#[test]
fn dictionary_if_present_handler_write_is_a_producer_in_every_method_context() {
    // BT-3824: `at:ifPresent:` and `at:ifPresent:ifAbsent:` are `Dictionary`
    // selectors, lowered like `at:ifAbsent:`; the present handler takes the
    // found value as its one parameter.
    for body in [
        "d := #{#a => 1}\nd at: #k ifPresent: [:v | t := t + v]\nt",
        "d := #{#a => 1}\nr := d at: #a ifPresent: [:v | t := t + v. v]\n#[r, t]",
        "d := #{#a => 1}\nr := 1 + (d at: #a ifPresent: [:v | t := t + v. v])\n#[r, t]",
        "d := #{#a => 1}\n^(d at: #a ifPresent: [:v | t := v. 5]) + t",
        "d := #{#a => 1}\nr := d at: #k ifPresent: [:v | v] ifAbsent: [t := t + 1. 0]\n#[r, t]",
        "d := #{#a => 1}\nr := d at: #k ifPresent: [:v | t := t + v. v] ifAbsent: [0]\n#[r, t]",
        "d := #{#a => 1}\nr := d at: #k ifPresent: [:v | t := t + v. v] ifAbsent: [t := 9. 0]\n#[r, t]",
        "d := #{#a => 1}\nr := nil\n(t < 3) ifTrue: [r := d at: #a ifPresent: [:v | t := t + v]]\n#[r, t]",
    ] {
        for src in [in_class(body), in_value(body), in_actor(body)] {
            let diags = adr0131_diagnostics(&src);
            assert!(diags.is_empty(), "{src}: {diags:?}");
        }
    }
}

#[test]
fn dictionary_if_present_that_the_producer_cannot_lower_keeps_the_section6_error() {
    for body in [
        // The present handler takes no parameter: the primitive passes one.
        "d := #{#a => 1}\nr := d at: #k ifPresent: [t := t + 1. 0]\n#[r, t]",
        // The absent handler takes a parameter: the primitive passes none.
        "d := #{#a => 1}\nr := d at: #k ifPresent: [:v | v] ifAbsent: [:x | t := t + 1. 0]\n#[r, t]",
        // The present handler takes no parameter, in a loop body.
        "d := #{#a => 1}\n#(1, 2) do: [:x | d at: #a ifPresent: [t := t + 1]]\nt",
    ] {
        for src in [in_class(body), in_value(body), in_actor(body)] {
            let diags = adr0131_diagnostics(&src);
            assert!(!diags.is_empty(), "{src}");
        }
    }
    // A receiver statically known not to be a Dictionary.
    let src = format!(
        "Value subclass: Own\n  probe: cache :: Ets =>\n    t := 0\n{}\n",
        indent("r := cache at: #k ifPresent: [:v | t := t + v. 0]\n#[r, t]")
    );
    let diags = adr0131_diagnostics(&src);
    assert_eq!(
        of_category(&diags, DiagnosticCategory::Tier2BlockNoReturnChannel).len(),
        1,
        "{src}: {diags:?}"
    );
}

#[test]
fn dictionary_lookup_is_not_a_producer_at_the_repl() {
    // The REPL threads its bindings map through its own lowering, which has no
    // lookup row: the §6 error stays.
    let known = ["t", "d"];
    for src in [
        "d at: #k ifAbsent: [t := t + 1. 0]\n",
        "r := d at: #k ifAbsent: [t := t + 1. 0]\n",
        "1 + (d at: #k ifAbsent: [t := t + 1. 0])\n",
    ] {
        let diags = adr0131_diagnostics_with(src, &known);
        assert_eq!(
            of_category(&diags, DiagnosticCategory::Tier2BlockNoReturnChannel).len(),
            1,
            "{src}: {diags:?}"
        );
    }
}

#[test]
fn dictionary_lookup_that_writes_no_outer_local_is_not_judged() {
    for body in [
        "d := #{#a => 1}\nr := d at: #k ifAbsent: [0]\n#[r, t]",
        "d := #{#a => 1}\nr := d at: #k ifAbsent: [m := 1. m + 1]\n#[r, t]",
        "d := #{#a => 1}\n#(1, 2) do: [:x | d at: #k ifAbsent: [m := x. m]]\nt",
    ] {
        for src in [in_class(body), in_value(body), in_actor(body)] {
            let diags = adr0131_diagnostics(&src);
            assert!(diags.is_empty(), "{src}: {diags:?}");
        }
    }
}

#[test]
fn lookup_on_a_receiver_statically_known_not_to_be_a_dictionary_keeps_the_section6_error() {
    // BT-3798 review: the runtime guard would raise on every call, so the
    // compile-time error stays for `self`/`super` and for an inferred type
    // that is a known class other than Dictionary.
    let own = "  at: key ifAbsent: block => block value\n";
    for (header, body) in [
        // `self` in a class that defines its own `at:ifAbsent:`.
        (
            format!("Value subclass: Own\n{own}\n  probe =>\n    t := 0"),
            "r := self at: #k ifAbsent: [t := t + 1. 0]\n#[r, t]",
        ),
        // `super`.
        (
            format!("Value subclass: Own\n{own}\n  probe =>\n    t := 0"),
            "r := super at: #k ifAbsent: [t := t + 1. 0]\n#[r, t]",
        ),
        // `self` of an actor.
        (
            format!("Actor subclass: Own\n  state: n = 0\n\n{own}\n  probe =>\n    t := 0"),
            "r := self at: #k ifAbsent: [t := t + 1. 0]\n#[r, t]",
        ),
        // A parameter typed with a class that is not a Dictionary.
        (
            "Value subclass: Own\n  probe: cache :: Ets =>\n    t := 0".to_string(),
            "r := cache at: #k ifAbsent: [t := t + 1. 0]\n#[r, t]",
        ),
        (
            "Value subclass: Own\n  probe: xs :: List =>\n    t := 0".to_string(),
            "xs at: 1 ifAbsent: [t := t + 1]\nt",
        ),
        // A class object.
        (
            "Value subclass: Own\n  probe =>\n    t := 0".to_string(),
            "r := Own at: #k ifAbsent: [t := t + 1. 0]\n#[r, t]",
        ),
    ] {
        let src = format!("{header}\n{}\n", indent(body));
        let diags = adr0131_diagnostics(&src);
        assert_eq!(
            of_category(&diags, DiagnosticCategory::Tier2BlockNoReturnChannel).len(),
            1,
            "{src}: {diags:?}"
        );
    }
}

#[test]
fn lookup_on_a_receiver_that_may_be_a_dictionary_stays_a_producer() {
    // Unknown, Dynamic, an ancestor of Dictionary and Dictionary itself keep
    // the producer and its runtime guard.
    for (header, body) in [
        (
            "Value subclass: Own\n  probe: d =>\n    t := 0",
            "r := d at: #k ifAbsent: [t := t + 1. 0]\n#[r, t]",
        ),
        (
            "Value subclass: Own\n  probe: d :: Dictionary =>\n    t := 0",
            "r := d at: #k ifAbsent: [t := t + 1. 0]\n#[r, t]",
        ),
        (
            "Value subclass: Own\n  probe: d :: Object =>\n    t := 0",
            "r := d at: #k ifAbsent: [t := t + 1. 0]\n#[r, t]",
        ),
        (
            "Value subclass: Own\n  probe: d :: Collection =>\n    t := 0",
            "r := d at: #k ifAbsent: [t := t + 1. 0]\n#[r, t]",
        ),
        (
            "Value subclass: Own\n  probe: d :: Dictionary | Ets =>\n    t := 0",
            "r := d at: #k ifAbsent: [t := t + 1. 0]\n#[r, t]",
        ),
        (
            "Value subclass: Own\n  probe =>\n    t := 0",
            "r := #{#a => 1} at: #k ifAbsent: [t := t + 1. 0]\n#[r, t]",
        ),
    ] {
        let src = format!("{header}\n{}\n", indent(body));
        let diags = adr0131_diagnostics(&src);
        assert!(diags.is_empty(), "{src}: {diags:?}");
    }
}

/// ADR 0131 Phase 5a (BT-3751): the names an arm binds exclude those a block
/// nested in it binds. A stored closure in a protected body whose own loop
/// writes the closure's local (`i := 0. [i < 3] whileTrue: [i := i + 1]`) is
/// the closure's business, not the arm's, so it must not make the enclosing
/// `on:do:` (an operand here) or the `tryDo:` inside it stop being producers.
/// The class-variable corpus found it as a `did not compile` program (seed
/// 9462456777465831732).
#[test]
fn closure_local_loop_in_a_protected_body_does_not_unbind_the_producers() {
    let body = "t + ([_b := [i := 0. [i < 3] whileTrue: [i := i + 1]]. \
                true ifTrue: [true ifTrue: [^t + ((Result tryDo: [t := t + 1. 5]) valueOr: 0)]]. 9] \
                on: Error do: [:_e | 0])";
    for src in [in_class(body), in_value(body), in_actor(body)] {
        let diags = adr0131_diagnostics(&src);
        assert!(diags.is_empty(), "{src}: {diags:?}");
    }
}

/// BT-3782 / BT-4602: a keyword `whileTrue:`/`whileFalse:` CONDITION block that
/// writes an outer local threads it back exactly when the loop's body is a block
/// literal, in every method context and whatever the body or the condition
/// does: codegen carries the condition's writes in the loop's `StateAcc`
/// (BT-4015), proven by `while_condition_binding_corpus.rs`. Before BT-4602 the
/// write threaded only where the condition also had a state effect outside a
/// class method. The decision is the shared leaf
/// `block_facts::while_condition_threads`; the accepted shapes run in
/// `stdlib/test/bt3746stateful_while_test.bt` and
/// `stdlib/test/bt4313unary_while_test.bt`.
///
/// BT-4062: a body that is not a block literal is rejected in every context,
/// the REPL included, with its own message (`block_facts::while_body_block`).
#[test]
fn while_condition_outer_local_write_threads_with_a_literal_body() {
    type Wrap = fn(&str) -> String;
    let contexts: [(&str, Wrap); 3] = [
        ("class", in_class),
        ("value", in_value),
        ("actor", in_actor),
    ];
    let selectors = [("whileTrue:", "t < 3"), ("whileFalse:", "t >= 3")];
    let conditions = [
        "t := t + 1. {c}",
        "(t := t + 1). {c}",
        "t := t + 1. self check: t. {c}",
        "t := t + 1. self.n := t. {c}",
    ];
    let bodies = [
        // (body, literal block)
        ("[]", true),
        ("[nil]", true),
        ("body", false),
        ("[u := u + 1]", true),
        ("[u := u + 1. self check: u]", true),
    ];
    let mut checked = 0;
    for (ctx_name, wrap) in contexts {
        for (selector, cmp) in selectors {
            for cond_shape in conditions {
                for (body, literal) in bodies {
                    let cond = cond_shape.replace("{c}", cmp);
                    let source = wrap(&format!(
                        "u := 0\nbody := [nil]\n[{cond}] {selector} {body}\n#[t, u]"
                    ));
                    let diags = adr0131_diagnostics(&source);
                    let errors = of_category(&diags, DiagnosticCategory::Tier2BlockNoReturnChannel);
                    assert_eq!(
                        errors.is_empty(),
                        literal,
                        "{ctx_name} {selector} cond=[{cond}] body={body}: {diags:?}"
                    );
                    // BT-4062: a non-literal body is named as the reason.
                    assert_eq!(
                        errors
                            .iter()
                            .any(|d| d.message.contains("whose body is not a block literal")),
                        !literal,
                        "{ctx_name} {selector} cond=[{cond}] body={body}: {diags:?}"
                    );
                    checked += 1;
                }
            }
        }
    }
    assert_eq!(checked, 120);
}

/// BT-4313 / BT-4602: the unary `[c] whileTrue` / `[c] whileFalse` is
/// canonicalised to `[c] whileTrue: []` (`ast::normalize::desugar_unary_loops`),
/// so its condition write gets exactly the keyword loop's verdict: threaded in
/// every context, whatever the condition does. Before BT-4602 it was rejected
/// unless the condition had a state effect outside a class method, which
/// rejected the most common way the loop is written
/// (`[t := t + 1. t < 3] whileTrue`).
#[test]
fn unary_while_condition_write_has_the_keyword_loop_verdict() {
    type Wrap = fn(&str) -> String;
    let contexts: [(&str, Wrap); 3] = [
        ("class", in_class),
        ("value", in_value),
        ("actor", in_actor),
    ];
    let selectors = [("whileTrue", "t < 3"), ("whileFalse", "t >= 3")];
    let conditions = [
        "t := t + 1. {c}",
        "(t := t + 1) < 10 and: [{c}]",
        "t := t + 1. self check: t. {c}",
        "t := t + 1. self.n := t. {c}",
        "(t > 0) ifTrue: [u := t]. t := t + 1. {c}",
    ];
    let mut checked = 0;
    for (ctx_name, wrap) in contexts {
        for (selector, cmp) in selectors {
            for cond_shape in conditions {
                let cond = cond_shape.replace("{c}", cmp);
                let verdict = |send: &str| {
                    let source = wrap(&format!("u := 0\n[{cond}] {send}\n#[t, u]"));
                    adr0131_diagnostics(&source)
                };
                let unary = verdict(selector);
                assert!(
                    unary.is_empty(),
                    "{ctx_name} [{cond}] {selector}: {unary:?}"
                );
                let keyword = verdict(&format!("{selector}: []"));
                assert!(
                    keyword.is_empty(),
                    "{ctx_name} [{cond}] {selector}: []: {keyword:?}"
                );
                checked += 1;
            }
        }
    }
    assert_eq!(checked, 30);
}

/// BT-4589: a `repeat` is canonicalised to `[true] whileTrue: [...]`
/// (`ast::normalize::desugar_unary_loops`), and a unary `whileTrue` to
/// `whileTrue: []`; a diagnostic about either names the selector as written,
/// in a construct-position error and in a cascade escape.
#[test]
fn canonicalised_loop_diagnostics_name_the_written_selector() {
    let cases = [
        (
            in_actor(
                "x := 0\n#(1, 2) do: [:e | y := ([x := x + 1. x > 3 ifTrue: [^x]] repeat) printString]\nx",
            ),
            "`repeat` writes outer local `x`",
        ),
        (
            in_actor(
                "x := 0\n#(1, 2) do: [:e | y := ([x := x + 1. x < 3] whileTrue) printString]\nx",
            ),
            "`whileTrue` writes outer local `x`",
        ),
        (
            in_class("x := 0\n[x := x + 1. x > 3 ifTrue: [^x]] repeat; yourself\nx"),
            "(`repeat`)",
        ),
        // BT-4603: the cascade's shared receiver block, the unary loop's
        // condition (BT-4602 review repro).
        (
            in_class("x := 0\n[x := x + 1. x < 3] whileTrue; yourself\nx"),
            "(`whileTrue`)",
        ),
        (
            in_value("x := 0\n[x := x + 1. x >= 3] whileFalse; yourself\nx"),
            "(`whileFalse`)",
        ),
        // BT-7062: a two-block send with its operands in hidden temporaries.
        (
            in_actor(
                "x := 0\n#(1, 2) do: [:e | y := (e ifNil: [x := 1] ifNotNil: (self handler)) printString]\nx",
            ),
            "`ifNil:ifNotNil:` writes outer local `x`",
        ),
    ];
    for (source, expected) in cases {
        let diags = adr0131_diagnostics(&source);
        assert!(!diags.is_empty(), "{source}: no diagnostic");
        // (A unary loop's help may show the keyword loop to write instead.)
        for d in &diags {
            assert!(!d.message.contains("whileTrue:"), "{source}: {}", d.message);
            assert!(
                !d.message.contains("whileFalse:"),
                "{source}: {}",
                d.message
            );
        }
        // A cascade's receiver block is told to answer the new value as the
        // receiver, in the selector as written (BT-4603).
        if source.contains("; yourself") && !source.contains("repeat") {
            let hint = diags
                .iter()
                .find_map(|d| d.hint.as_deref())
                .unwrap_or_default()
                .to_string();
            assert!(hint.contains("+ 1] while"), "{source}: {hint}");
            assert!(
                !hint.contains("whileTrue:") && !hint.contains("whileFalse:"),
                "{hint}"
            );
        }
        assert!(
            diags.iter().any(|d| d.message.contains(expected)),
            "{source}: {diags:?}"
        );
    }
}

/// BT-3782: a condition that only reads outer locals, and a loop body that
/// writes them, stay accepted in every context.
#[test]
fn while_condition_without_outer_write_is_accepted() {
    for wrap in [in_class, in_value, in_actor] {
        let source = wrap("[t < 3] whileTrue: [t := t + 1]\nt");
        let diags = adr0131_diagnostics(&source);
        assert!(diags.is_empty(), "{source}: {diags:?}");
    }
}

/// BT-3841: an evaluated literal block (`[...] value`) that writes an outer local
/// is an arm-like local-threading producer by rule, the one `conditional_arm_blocks`
/// site rule: accepted as a statement, as an operand, in an arm, a protected body,
/// a handler and a loop body, and nested in itself, at any depth, in every method
/// context. BT-4263: so is one with arguments (`value:`, `value:value:`): its
/// arguments are operands of the enclosing frame, threaded first. The REPL
/// keeps its own lowering and its verdict. A parenthesised receiver is the
/// literal it wraps (BT-4059,
/// `parenthesised_block_operands_analyse_like_bare_ones`).
#[test]
fn evaluated_literal_blocks_are_producers_at_any_depth() {
    for body in [
        "t := 0\n[t := t + 1] value\nt",
        "t := 0\nr := [t := t + 1. 5] value\n#[r, t]",
        "t := 0\nr := t + ([t := t + 1. 5] value)\n#[r, t]",
        "t := 0\ntrue ifTrue: [[t := t + 1] value]\nt",
        "t := 0\n[[t := t + 1] value] value\nt",
        "t := 0\n#(1, 2) do: [:z | [t := t + z] value]\nt",
        "t := 0\n#(1, 2) do: [:z | true ifTrue: [[t := t + z] value]]\nt",
        "t := 0\n[[t := t + 1] value] on: Error do: [:e | 0]\nt",
        "t := 0\n[Error signal: \"x\"] on: Error do: [:e | [t := t + 1] value. 0]\nt",
        "t := 0\ntrue ifTrue: [#(1, 2) do: [:z | [[t := t + z] value] on: Error do: [:e | 0]]]\nt",
        "t := 0\n#(1, 2) do: [:y | #(1, 2) do: [:z | true ifTrue: [[t := t + 1] value]]]\nt",
        "t := 0\n1 to: 2 do: [:i | [t := t + i. [t := t + 1] value] value]\nt",
    ] {
        for src in [in_class(body), in_value(body), in_actor(body)] {
            let diags = adr0131_diagnostics(&src);
            assert!(diags.is_empty(), "{src}: {diags:?}");
        }
    }
    // BT-4263: the `value:` family, in the same positions (the `arg*` cells of
    // adr0131eval_block_test.bt pin the answers).
    for body in [
        "t := 0\n[:v | t := t + v] value: 1\nt",
        "t := 0\nr := [:v | t := t + v. 5] value: 1\n#[r, t]",
        "t := 0\nr := t + ([:v | t := t + v. 5] value: 1)\n#[r, t]",
        "t := 0\n{[:y | t := y] value: 5, t}",
        "t := 0\n{[:a :b | t := a + b] value: 2 value: 3, t}",
        "t := 0\ntrue ifTrue: [[:v | t := t + v] value: 1]\nt",
        "t := 0\n[:v | [:w | t := t + w] value: v] value: 1\nt",
        "t := 0\n#(1, 2) do: [:z | [:v | t := t + v] value: z]\nt",
        "t := 0\n#(1, 2) do: [:z | true ifTrue: [[:v | t := t + v] value: 1]]\nt",
        "t := 0\n[[:v | t := t + v] value: 1] on: Error do: [:e | 0]\nt",
        "t := 0\n[Error signal: \"x\"] on: Error do: [:e | true ifTrue: [[:v | t := t + v] value: 1]]\nt",
        "t := 0\ntrue ifTrue: [#(1, 2) do: [:z | true ifTrue: [[:v | t := t + v] value: 1]]]\nt",
        "t := 0\n#(1, 2) do: [:y | #(1, 2) do: [:z | true ifTrue: [[:v | t := t + v] value: 1]]]\nt",
        "t := 0\n{[:y | t := t + y] value: (t := 5), t}",
    ] {
        for src in [in_class(body), in_value(body), in_actor(body)] {
            let diags = adr0131_diagnostics(&src);
            assert!(diags.is_empty(), "{src}: {diags:?}");
        }
    }
    // The REPL keeps its own lowering and its verdict.
    let diags = adr0131_diagnostics_with("[t := t + 1] value\n", &["t"]);
    assert!(diags.is_empty(), "{diags:?}");
}

/// BT-3823 review: an arm or loop-body statement that assigns a Tier 2 block
/// call whose argument is a writing fold (`u := [:k | t := t + k. k] value:
/// (xs inject: ...)`, or the same through a stored block) is rejected in class,
/// value-type and actor methods, so codegen never lowers it there. (Codegen's
/// C3 lowering stays for any Tier 2 call that is not itself a producer.)
#[test]
fn a_tier2_call_with_a_producer_argument_in_an_arm_is_rejected_in_methods() {
    let call = "[:k | t := t + k. k] value: (#(1, 2) inject: 0 into: [:a :x | t := t + x. a + x])";
    let stored = "blk value: (#(1, 2) inject: 0 into: [:a :x | t := t + x. a + x])";
    for (header, prefix) in [
        ("Object subclass: P", "class "),
        ("Value subclass: P", ""),
        ("Actor subclass: P\n  state: n = 0\n", ""),
    ] {
        for value in [call, stored] {
            for stmt in [
                format!("4 =:= 4 ifTrue: [u := {value}]"),
                format!("#(1) do: [:z | u := {value}]"),
                format!("u := {value}"),
            ] {
                let src = format!(
                    "{header}\n  {prefix}probe =>\n    t := 0\n    u := 0\n    blk := [:k | t := t + k. k]\n    {stmt}\n    #[t, u]\n"
                );
                assert!(!adr0131_diagnostics(&src).is_empty(), "{src}");
            }
        }
    }
    // The third Tier 2 receiver codegen recognises, an actor field
    // (`self.blk value: ...`), whose block the §6 check does not see: the
    // writing fold in its argument is rejected all the same (probed on a BEAM:
    // the root, an arm and a loop body all report it).
    let field = "self.blk value: (#(1, 2) inject: 0 into: [:a :x | t := t + x. a + x])";
    for stmt in [
        format!("4 =:= 4 ifTrue: [u := {field}]"),
        format!("#(1) do: [:z | u := {field}]"),
        format!("u := {field}"),
    ] {
        let src = format!(
            "Actor subclass: P\n  state: blk = nil\n\n  probe =>\n    t := 0\n    u := 0\n    {stmt}\n    #[t, u]\n"
        );
        assert!(
            !of_category(
                &adr0131_diagnostics(&src),
                DiagnosticCategory::UnthreadedLocalWrite
            )
            .is_empty(),
            "{src}"
        );
    }
}

// ---------------------------------------------------------------------------
// BT-3910 (ADR 0131 §1): a local assignment in value position is a producer
// ---------------------------------------------------------------------------

/// The categorised errors of `src`, analysed as a module (with `known_vars` for
/// a top-level expression list). (`in_value` has two classes in one module, an
/// uncategorised error.)
fn analysis_errors(src: &str, known_vars: &[&str]) -> Vec<Diagnostic> {
    let ctx = AnalysisContext::default().with_known_vars(known_vars);
    analyse_full(&parse_bt(src), ctx)
        .result
        .diagnostics
        .into_iter()
        .filter(|d| d.severity == Severity::Error && d.category.is_some())
        .collect()
}

/// A local assignment used as a value is accepted in every context, the REPL
/// included: codegen lowers it as a `LocalRebind` of the enclosing frame (the
/// BT-3864 stopgap error is gone), `^t := e` too.
#[test]
fn a_value_position_local_assignment_is_accepted_in_every_context() {
    for body in [
        "x := (t := t + 1) + 1\n#[t, x]",
        "#[t, (t := 7), t]",
        "x := t := 7\n#[t, x]",
        "(t := t + 1) > 0 ifTrue: [x := 9]\nt",
        "#(1, 2) do: [:k | (t := t + 1) > 1 ifTrue: [x := 9]]\nt",
        "^t := t + 1",
        "^(t := t + 1)",
        "^(t := t + 1) + 1",
    ] {
        for src in [in_class(body), in_value(body), in_actor(body)] {
            let errors = analysis_errors(&src, &[]);
            assert!(errors.is_empty(), "{src}: {errors:?}");
        }
        let errors = analysis_errors(&format!("{body}\n"), &["t", "x"]);
        assert!(errors.is_empty(), "REPL {body}: {errors:?}");
    }
}

#[test]
fn a_match_arm_write_to_an_outer_local_is_reported_once() {
    // (A subject-position `match:` is not a producer site: one error per write.)
    let src = in_class("x := (3 match: [3 -> t := 7; _ -> 0]) match: [_ -> 1]\nt");
    let diags = analyse_full(&parse_bt(&src), AnalysisContext::default())
        .result
        .diagnostics;
    let at_arm: Vec<_> = diags
        .iter()
        .filter(|d| {
            d.severity == Severity::Error
                && &src[d.span.start() as usize..d.span.end() as usize] == "t := 7"
        })
        .collect();
    assert_eq!(at_arm.len(), 1, "{at_arm:?}");
}

/// A `^` out of the protected block of an `ensure:` whose cleanup reads a
/// local the block writes is rejected, by design (ADR 0133; lowering it would
/// need a new runtime mechanism, rejected in BT-4063): the cleanup would read
/// the old `t`, silently (measured on a BEAM in a class, a value type and an
/// actor: `t := 0. [t := t + 1. ^t] ensure: [sink record: t]` records 0; the
/// correct answer is 1). It is the same whether the write is the returned
/// value (`^t := t + 1`) or a statement before the `^`, and whether the `^` is
/// in the protected block or a block nested in it. Without a `^` in the protected block, with a
/// cleanup that does not read the written local, or for `on:do:` and the
/// cleanup itself, it is accepted.
#[test]
fn a_returned_assignment_inside_an_ensure_protected_block_is_rejected() {
    for body in [
        "[^t := t + 1] ensure: [t printString]\nt",
        "[[^t := t + 1] on: Error do: [:e | 0]] ensure: [t printString]\nt",
        "#(1, 2) do: [:k | [k > 1 ifTrue: [^t := k]] ensure: [t printString]]\nt",
        "[t := t + 1. ^t] ensure: [t printString]\nt",
        "[t := t + 1. #(1) do: [:e | ^t]] ensure: [t printString]\nt",
        "[#(1, 2) do: [:k | t := t + k]. ^t] ensure: [t printString]\nt",
        "[[t < 3] whileTrue: [t := t + 1]. ^t] ensure: [t printString]\nt",
        "[#(1, 2) do: [:k | ^t := k]] ensure: [t printString]\nt",
        "[#(1, 2) collect: [:k | t := t + k]. ^t] ensure: [t printString]\nt",
        "[#(1, 2) inject: 0 into: [:a :k | t := t + k. a]. ^t] ensure: [t printString]\nt",
        "[1 to: 2 do: [:k | t := t + k]. ^t] ensure: [t printString]\nt",
        "[2 timesRepeat: [t := t + 1]. ^t] ensure: [t printString]\nt",
    ] {
        for src in [in_class(body), in_value(body), in_actor(body)] {
            let errors = analysis_errors(&src, &[]);
            assert_eq!(errors.len(), 1, "{src}: {errors:?}");
            assert!(
                errors[0].message.contains("ADR 0133"),
                "{}",
                errors[0].message
            );
            assert!(
                errors[0]
                    .hint
                    .as_deref()
                    .is_some_and(|h| h.contains("after the `ensure:`")),
                "{:?}",
                errors[0].hint
            );
        }
        let errors = analysis_errors(&format!("{body}\n"), &["t"]);
        assert!(
            errors.iter().any(|e| e.message.contains("ADR 0133")),
            "REPL {body}: {errors:?}"
        );
    }
    for body in [
        "[0] ensure: [t printString]\n^t := t + 1",
        "[^t := t + 1] on: Error do: [:e | t]\nt",
        "[0] ensure: [^t := t + 1]\nt",
        "[t := t + 1] ensure: [t printString]\nt",
        "[t := t + 1. ^t] ensure: [0]\nt",
        "[^t := t + 1] ensure: [0]\nt",
        "[t := t + 1. ^t] on: Error do: [:e | t]\nt",
        "#(1, 2) do: [:k | [t := t + k] ensure: [t printString]]\nt",
        "#(1, 2) do: [:k | [t := t + k. ^t] ensure: [0]]\nt",
        "[#(1, 2) do: [:k | z := k. z printString]. ^t] ensure: [t printString]\nt",
    ] {
        for src in [in_class(body), in_value(body), in_actor(body)] {
            let errors = analysis_errors(&src, &[]);
            assert!(errors.is_empty(), "{src}: {errors:?}");
        }
    }
}

/// BT-3993: the throw out of an `ensure:` protected block can
/// come from a block value created elsewhere, not only a `^` written in it.
/// Measured on a BEAM in a class, a value type and an actor: `b := [^0]`
/// evaluated as `[t := 1. b value] ensure: [sink record: t]`, a parameter
/// evaluated the same way, and either passed on to a method that evaluates it,
/// all record the old `t` (0), silently. They are rejected like the literal
/// `^`. Fully conservative where the static view cannot tell which value is a
/// block: any `value`-family send to a non-literal receiver (a call result, a
/// collection element, an `at:` result), and any local, parameter or field
/// passed as a keyword-send argument, is a possible non-local return. The
/// rejection is permanent (ADR 0133, BT-4063).
#[test]
fn an_ensure_protected_block_evaluating_a_returning_block_value_is_rejected() {
    let rejected = [
        // A local bound to a block holding a `^`.
        "t := 0\nb := [^0]\n[t := 1. b value] ensure: [t printString]\n9",
        "t := 0\nb := [^0]\n[t := 1. b value: 3] ensure: [t printString]\n9",
        // Forwarded to a method that evaluates it.
        "t := 0\nb := [^0]\n[t := 1. CvA ap: b] ensure: [t printString]\n9",
        // The shapes the static view cannot follow: a block from a call
        // result, a collection element, an `at:` result, and a local that is
        // not a block literal passed on.
        "t := 0\n[t := 1. (CvA ap: [3]) value] ensure: [t printString]\n9",
        "t := 0\nbs := #(1)\n[t := 1. (bs at: 1) value] ensure: [t printString]\n9",
        "t := 0\nd := #{#k => 1}\n[t := 1. (d at: #k) value] ensure: [t printString]\n9",
        "t := 0\nb := [3]\n[t := 1. b value] ensure: [t printString]\n9",
        "t := 0\nb := CvA ap: [3]\n[t := 1. CvA ap: b] ensure: [t printString]\n9",
        // A block local used as the receiver of any send, not only `value`:
        // parenthesised, in a cascade, a unary or a keyword send.
        "t := 0\nb := [^0]\n[t := 1. b on: Error do: [:e | 0]] ensure: [t printString]\n9",
        "t := 0\nb := [^0]\n[t := 1. b ensure: [0]] ensure: [t printString]\n9",
        "t := 0\nb := [^0]\n[t := 1. b whileFalse] ensure: [t printString]\n9",
        "t := 0\nh := [^0]\n[t := 1. h run] ensure: [t printString]\n9",
        "t := 0\nh := [^0]\n[t := 1. (h) run] ensure: [t printString]\n9",
        "t := 0\nh := [^0]\n[t := 1. (h) run; yourself] ensure: [t printString]\n9",
        "t := 0\nh := [^0]\n[t := 1. CvA ap: (h)] ensure: [t printString]\n9",
        "t := 0\nb := [^0]\n[t := 1. b yourself; value] ensure: [t printString]\n9",
        "t := 0\nb := [^0]\n[t := 1. CvA ap: 1; ap: b] ensure: [t printString]\n9",
        // Locals bound by destructuring or a `match:` pattern are locals of the
        // enclosing scope too.
        "{u, w} := {0, 0}\n[u := 5. ^u] ensure: [u printString]\n9",
        "arr := #[1, 2]\n#[u, w] := arr\n[u := 5. ^u] ensure: [u printString]\n9",
        // A block parameter shadowing a literal-only name is not a constant.
        "k := 3\n#(1) do: [:k | [t := 1. CvA ap: k] ensure: [t printString]]\n9",
        // An assignment the cleanup might not run does not bind.
        "x := 1\n[x := 5. ^x] ensure: [false ifTrue: [x := 0]. x printString]\n9",
        "x := 1\n[x := 5. ^x] ensure: [#() do: [:k | x := 0]. x printString]\n9",
        // A parameter of an enclosing block is bound in the enclosing scope.
        "#(1, 2) do: [:x | [x := 5. ^x] ensure: [x printString]]\n9",
        "[:x | [x := 5. ^x] ensure: [x printString]] value: 1\n9",
    ];
    for body in rejected {
        for src in [in_class(body), in_value(body), in_actor(body)] {
            let errors = analysis_errors(&src, &[]);
            assert_eq!(errors.len(), 1, "{src}: {errors:?}");
            assert!(
                errors[0].message.contains("ADR 0133"),
                "{}",
                errors[0].message
            );
            assert!(
                errors[0].message.contains("non-local"),
                "{}",
                errors[0].message
            );
        }
    }
    for src in [
        "Object subclass: CvA\n  class doThen: blk =>\n    t := 0\n    [t := 1. blk value] ensure: [t printString]\n    5\n",
        "Value subclass: Vt\n  doThen: blk =>\n    t := 0\n    [t := 1. blk value] ensure: [t printString]\n    5\n",
        "Actor subclass: Ac\n  state: n = 0\n\n  doThen: blk =>\n    t := 0\n    [t := 1. blk value] ensure: [t printString]\n    5\n",
        // A parameter that is only forwarded, never evaluated here.
        "Object subclass: CvA\n  class ap: b => b value\n\n  class fwd: blk =>\n    t := 0\n    [t := 1. CvA ap: blk] ensure: [t printString]\n    5\n",
        "Value subclass: Vt\n  ap: b => b value\n\n  fwd: blk =>\n    t := 0\n    [t := 1. self ap: blk] ensure: [t printString]\n    5\n",
        // BT-6946: `->` is always sent, so its operand is forwarded the same way.
        "Object subclass: CvA\n  class fwd: blk to: r =>\n    t := 0\n    [t := 1. r -> blk] ensure: [t printString]\n    5\n",
        "Actor subclass: Ac\n  state: blk = nil\n\n  doThen =>\n    t := 0\n    [t := 1. self.blk value] ensure: [t printString]\n    5\n",
    ] {
        let errors = analysis_errors(src, &[]);
        assert_eq!(errors.len(), 1, "{src}: {errors:?}");
        assert!(
            errors[0].message.contains("non-local"),
            "{}",
            errors[0].message
        );
    }
    // Accepted: a cleanup that does not read the write, a protected block that
    // writes nothing the cleanup reads, `on:do:`, a constant passed on, a pure
    // protected block, and an `ensure:` in a loop.
    for body in [
        "t := 0\nk := 3\n[t := 1. CvA ap: k] ensure: [0]\n9",
        "t := 0\nk := 3\n[t := t + k] ensure: [t printString]\n9",
        "t := 0\n[t := t + 1] ensure: [t printString]\n9",
        "t := 0\n#(1, 2) do: [:e | [t := t + 1] ensure: [t printString]]\n9",
        "t := 0\nb := [^0]\n[t := 1. b value] ensure: [0]\n9",
        "t := 0\nb := [^0]\n[b value] ensure: [t printString]\n9",
        "t := 0\nb := [^0]\n[t := 1. b value] on: Error do: [:e | t]\n9",
        "t := 0\nb := [^0]\n[b value. t := 1] ensure: [u := 2. u printString]\n9",
    ] {
        for src in [in_class(body), in_value(body), in_actor(body)] {
            let errors = analysis_errors(&src, &[]);
            assert!(errors.is_empty(), "{src}: {errors:?}");
        }
    }
}

/// BT-3993: a `match:` pattern variable is a local of the enclosing scope for
/// the stale-cleanup rule (the arm itself also draws the BT-3743 error).
#[test]
fn an_ensure_in_a_match_arm_reading_a_pattern_variable_is_rejected() {
    let body = "3 match: [k -> [k := 5. ^k] ensure: [k printString]]\n9";
    for src in [in_class(body), in_value(body), in_actor(body)] {
        let errors = analysis_errors(&src, &[]);
        assert!(
            errors.iter().any(|e| e.message.contains("ADR 0133")),
            "{src}: {errors:?}"
        );
    }
}

/// BT-3993: every cleanup read counts, except a local the cleanup binds itself
/// first: a cleanup that binds its own `x` reads that.
#[test]
fn an_ensure_cleanup_that_binds_its_own_local_is_not_a_stale_read() {
    for body in [
        "[x := 5. ^x] ensure: [x := 0. x printString]\n9",
        "[x := 5. ^x] ensure: [x := 0. x printString]\nx",
    ] {
        for src in [in_class(body), in_value(body), in_actor(body)] {
            let errors = analysis_errors(&src, &[]);
            assert!(errors.is_empty(), "{src}: {errors:?}");
        }
    }
    // The same shape with `x` bound before the `ensure:` is the stale read.
    let body = "x := 1\n[x := 5. ^x] ensure: [x printString]\n9";
    for src in [in_class(body), in_value(body), in_actor(body)] {
        let errors = analysis_errors(&src, &[]);
        assert_eq!(errors.len(), 1, "{src}: {errors:?}");
    }
}

/// BT-3910: every method of the `adr0131nested_assign_*.bt` fixtures
/// (BT-3799's matrix, once inert `.pending` files) is accepted.
#[test]
fn adr0131_nested_assign_fixtures_are_accepted() {
    let root = beamtalk_workspace::cargo_workspace_root!().join("stdlib/test/fixtures");
    for context in ["class", "value", "actor"] {
        let name = format!("adr0131nested_assign_{context}.bt");
        let src =
            std::fs::read_to_string(root.join(&name)).unwrap_or_else(|e| panic!("{name}: {e}"));
        let errors = analysis_errors(&src, &[]);
        assert!(errors.is_empty(), "{name}: {errors:?}");
    }
}

/// BT-3882: a block that is the value of the method body's last-statement
/// assignment escapes in every context, so the actor diagnostic is the class
/// and value-type one (ADR 0133 names the local it is stored in).
#[test]
fn section6_last_statement_assignment_escape_is_the_same_in_every_context() {
    for &name in LAST_STATEMENT_ASSIGNMENT_SHAPES {
        let body = ESCAPE_SHAPES
            .iter()
            .find(|(shape, _)| *shape == name)
            .map(|&(_, body)| body)
            .expect("a LAST_STATEMENT_ASSIGNMENT_SHAPES row names an ESCAPE_SHAPES row");
        let reports: Vec<(EcoString, Option<EcoString>)> =
            [in_class(body), in_value(body), in_actor(body)]
                .iter()
                .map(|src| {
                    let diags = adr0131_diagnostics(src);
                    let s6 = of_category(&diags, DiagnosticCategory::Tier2BlockNoReturnChannel);
                    assert_eq!(s6.len(), 1, "{name}: {src}\n{diags:?}");
                    (s6[0].message.clone(), s6[0].hint.clone())
                })
                .collect();
        assert!(
            reports[0].0.contains("stored in `b`"),
            "{name}: {}",
            reports[0].0
        );
        assert_eq!(reports[0], reports[1], "{name}: class vs value");
        assert_eq!(reports[0], reports[2], "{name}: class vs actor");
    }
}

// ---------------------------------------------------------------------------
// ADR 0133 Phase 3: the residuals made loud before the IR consolidation
// (BT-3909; the position check that once accepted them is retired in BT-3913)
// ---------------------------------------------------------------------------

/// The messages of the ADR 0131 errors `src` draws (as a module-level
/// expression list when `repl_vars` is `Some`, with those REPL bindings).
fn residual_messages(src: &str, repl_vars: Option<&[&str]>) -> Vec<String> {
    let diags = match repl_vars {
        Some(vars) => adr0131_diagnostics_with(src, vars),
        None => adr0131_diagnostics(src),
    };
    diags.into_iter().map(|d| d.message.to_string()).collect()
}

/// BT-3911 (closes BT-3891): an assignment inside a conditional arm nested in
/// a `whileTrue:`/`whileFalse:` condition block emitted an unbound `StateAcc`
/// (`erlc` rejected the module) in class, value-type and actor methods, until
/// the condition closure became a frame of its own (a nested conditional's
/// scratch map is then the closure's private one). The shapes are accepted in
/// every context; `stdlib/test/bt3911_arm_frames_test.bt` runs them.
#[test]
fn loop_condition_arm_write_is_accepted() {
    // The BT-3891 repro, verbatim.
    let repro = "Object subclass: Repro\n  class f: n :: Integer -> Integer =>\n    i := 0\n    [i < n and: [x := i. x < 5]] whileTrue: [i := i + 1]\n    i\n";
    assert!(residual_messages(repro, None).is_empty());
    // The BT-3891 shape matrix rows that failed, plus the measured nestings:
    // through a `do:` body or a closure in the condition, and a local bound
    // in the condition before the arm; and the controls (a direct write in
    // the condition, the same `and:` outside a loop, an arm write in the loop
    // body), which were always accepted.
    for body in [
        "i := 0\n[i < 3 and: [x := i. x < 5]] whileTrue: [i := i + 1]\ni",
        "i := 0\n[i >= 3 or: [x := i. x >= 5]] whileFalse: [i := i + 1]\ni",
        "i := 0\n[i < 3 ifTrue: [x := i. x < 5] ifFalse: [false]] whileTrue: [i := i + 1]\ni",
        "i := 0\n[nil ifNil: [x := 1]. i < 3] whileTrue: [i := i + 1]\ni",
        "i := 0\n[#(1) do: [:e | true ifTrue: [x := e]]. i < 3] whileTrue: [i := i + 1]\ni",
        "i := 0\n[[:k | true ifTrue: [x := k]] value: 1. i < 3] whileTrue: [i := i + 1]\ni",
        "i := 0\n[x := 0. true ifTrue: [x := 1]. i < 3] whileTrue: [i := i + 1]\ni",
        "i := 0\n[x := i. x < 3] whileTrue: [i := i + 1]\ni",
        "i := 3\ni < 5 and: [x := i. x < 5]\ni",
        "i := 0\n[i < 3] whileTrue: [true ifTrue: [x := i]. i := i + 1]\ni",
    ] {
        for src in [in_class(body), in_value(body), in_actor(body)] {
            assert!(residual_messages(&src, None).is_empty(), "{src}");
        }
    }
    let repl = "i := 0\n[i < 3 and: [x := i. x < 5]] whileTrue: [i := i + 1]\n";
    assert!(residual_messages(repl, Some(&[])).is_empty());
}

/// BT-3912 (closes BT-3897): an actor or REPL `groupBy:` whose block binds a
/// local (or, in an actor, writes a field or sends to `self`) answered the raw
/// `{Map, StateAcc}` carrier wherever its value was used outside the few positions
/// that unpacked it, and BT-3909 made those positions a compile error. A
/// `groupBy:` is a fold producer like `collect:` (`producer_body_arg_index`), so
/// the carrier is unpacked wherever it sits and every position is accepted
/// (`stdlib/test/bt3912group_by_test.bt` runs the actor ones on a BEAM,
/// `adr0131_local_rebind.btscript` the REPL's). Class and value-type methods
/// always answered the map.
#[test]
fn group_by_whose_block_binds_a_local_is_accepted_everywhere() {
    let g = "#(1, 3) groupBy: [:x | k := x > 2. k]";
    for body in [
        format!("({g}) at: true"),
        format!("#[({g})] size"),
        format!("#(1) collect: [:z | {g}]"),
        format!("#(1) do: [:z | ^{g}]\nnil"),
        format!("b := [:z | r := {g}. r]\nb value: 1"),
        format!("r := nil\n[r isNil] whileTrue: [r := {g}]\nr"),
        format!("r := nil\n1 to: 1 do: [:z | r := {g}]\nr"),
        format!("r := nil\n#(1) anySatisfy: [:z | r := {g}. true]\nr"),
        format!("r := nil\n#(1) detect: [:z | r := {g}. true]\nr"),
        format!("r := nil\nnil ifNil: [r := {g}]\nr"),
        format!("r := nil\ntrue and: [r := {g}. true]\nr"),
        format!("r := nil\n#{{#a => 1}} at: #k ifAbsent: [r := {g}. 0]\nr"),
        format!("r := nil\nResult tryDo: [r := {g}. 0]\nr"),
        format!("r := nil\n[Error signal: \"x\"] on: Error do: [:e | r := {g}. 0]\nr"),
        format!("r := nil\n[r := {g}] value\nr"),
        format!("r := nil\ntrue ifTrue: [#(1) do: [:z | r := {g}]]\nr"),
        format!("{g}\nnil"),
        g.to_string(),
        format!("r := {g}\nr at: true"),
        format!("^{g}"),
        "(#(1, 3) groupBy: [:x | x > 2]) at: true".to_string(),
    ] {
        let src = in_actor(&body);
        assert!(residual_messages(&src, None).is_empty(), "{src}");
    }
    let field = "Actor subclass: Ac\n  state: m = nil\n  probe =>\n    self.m := #(1, 3) groupBy: [:x | k := x > 2. k]\n    self.m\n";
    assert!(residual_messages(field, None).is_empty());
    for src in [
        in_class(&format!("({g}) at: true")),
        in_value(&format!("({g}) at: true")),
    ] {
        assert!(residual_messages(&src, None).is_empty(), "{src}");
    }
    // The REPL, top level and nested alike.
    for input in [
        format!("({g}) at: true\n"),
        format!("#(1) do: [:z | {g}. nil]\n"),
        format!("r := nil. #(1) do: [:z | r := {g}]\n"),
        format!("{g}\n"),
        format!("r := {g}\n"),
    ] {
        let messages = residual_messages(&input, Some(&[]));
        assert!(
            messages.iter().all(|m| !m.contains("groupBy")),
            "{input}: {messages:?}"
        );
    }
}

/// BT-3947 (closes BT-3875): a REPL `match:` arm that writes an outer local is a
/// REPL construct (each arm inlined over the bindings map), so it is accepted at
/// a statement, an assignment's value or an operand site, as a method's is. The
/// `match:` arm error (BT-3909, maintainer-approved REPL output change) is left
/// for a `match:` that is not a producer there: a write in a guard, or a
/// `match:` that is the subject of another.
#[test]
fn residual_repl_match_arm_write_is_accepted_where_it_is_a_producer() {
    for input in [
        "r := 3 match: [1 -> (t := 5); _ -> (t := t + 9)]\n",
        "3 match: [1 -> (t := 5); _ -> (t := t + 9)]\n",
        "r := 1 + (3 match: [1 -> (t := 5); _ -> 0])\n",
        "true ifTrue: [3 match: [1 -> (t := 5); _ -> 0]]\n",
        "3 match: [1 -> (4 match: [4 -> (t := 5); _ -> 0]); _ -> 0]\n",
    ] {
        let messages = residual_messages(input, Some(&["t"]));
        assert!(messages.is_empty(), "{input}: {messages:?}");
    }
    for input in [
        "3 match: [x when: [(t := 5) > 0] -> 1; _ -> 0]\n",
        "(3 match: [1 -> (t := 5); _ -> 0]) match: [_ -> 1]\n",
    ] {
        let messages = residual_messages(input, Some(&["t"]));
        assert!(
            messages
                .iter()
                .any(|m| m.contains("a `match:` arm writes outer local `t`")),
            "{input}: {messages:?}"
        );
    }
    // An arm binding a local of its own is not an outer write; it is still
    // the value-position error.
    let messages = residual_messages("r := 3 match: [_ -> (z := 5)]\n", Some(&[]));
    assert!(
        messages.iter().all(|m| !m.contains("`match:` arm")),
        "{messages:?}"
    );
}

/// BT-3947 (closes BT-3948): in an actor method, a literal block applied in
/// place (`[:z | ...] value: i`, `[v := 1. v] value`) that assigns a local of
/// its own, in a `to:do:`/`whileTrue:`/`timesRepeat:` body, below a
/// conditional arm of one, in a loop condition, or with the loop inside
/// another block, emitted an unbound `StateAcc` (`erlc` rejected the module),
/// raised, or answered a `{Value, Locals}` carrier (every row below was
/// measured on a BEAM by BT-3948), so BT-3948's `InlineBlockLocalInLoop` row
/// made it a compile error. With BT-3912's closure-body frames and BT-3982's
/// evaluated-block producer every one of them answers what the same body
/// answers in a class method (re-measured on a BEAM with the row bypassed,
/// 2026-10-29), so BT-3947 deleted the row: they are accepted in every
/// context. `stdlib/test/bt3947inline_block_loop_test.bt` runs them (the
/// repro answers 6) and the codegen corpus
/// `inline_block_local_in_loop_corpus.rs` compiles the generated grid.
#[test]
fn inline_block_local_in_loop_is_accepted_in_every_context() {
    // The BT-3948 repro, in the language's newline syntax.
    let repro = "1 to: 3 do: [:i |\n  t := t + ([:z |\n    w := 0\n    z > 0 ifTrue: [w := z]\n    w] value: i)]\nt";
    for body in std::iter::once(repro).chain(INLINE_BLOCK_LOOP_BODIES.iter().copied()) {
        let mut srcs = vec![in_actor(body)];
        // A field write is the actor's (a class method has no `n`, a value
        // type cannot assign one).
        if !body.contains("self.n") {
            srcs.push(in_class(body));
            srcs.push(in_value(body));
        }
        for src in srcs {
            let messages = residual_messages(&src, None);
            assert!(messages.is_empty(), "{src}: {messages:?}");
        }
    }
    // Every cell of the BEAM-run fixtures too.
    for src in [
        include_str!("../../../../../stdlib/test/fixtures/bt3947inline_block_loop_actor.bt"),
        include_str!("../../../../../stdlib/test/fixtures/bt3947inline_block_loop_class.bt"),
        include_str!("../../../../../stdlib/test/fixtures/bt3947inline_block_loop_value.bt"),
    ] {
        let messages = residual_messages(src, None);
        assert!(messages.is_empty(), "{messages:?}");
    }
}

/// The bodies BT-3948's row rejected in an actor method (measured failing on a
/// BEAM unless marked conservative), and the neighbouring shapes it accepted.
const INLINE_BLOCK_LOOP_BODIES: &[&str] = &[
    "1 to: 3 do: [:i | t := t + ([:z | w := z. w] value: i)]\nt",
    "1 to: 3 do: [:i | t := t + ([:z | z := z + 1. z] value: i)]\nt",
    "1 to: 3 do: [:i | t := t + ([v := 1. v] value)]\nt",
    "1 to: 3 do: [:i | t := t + ([:z :y | v := z + y. v] value: i value: 1)]\nt",
    "1 to: 3 do: [:i |\n  t := t + 1\n  [:z | w := z. w] value: i]\nt",
    "1 to: 3 do: [:i |\n  t := t + 1\n  r := [:z | w := z. w] value: i\n  r]\nt",
    "[t < 3] whileTrue: [t := t + ([:z | w := z. w] value: 1)]\nt",
    "3 timesRepeat: [t := t + ([:z | w := z. w] value: 1)]\nt",
    // Below a conditional arm (BEAM-measured wrong or erlc failure).
    "c := true\n1 to: 3 do: [:i |\n  t := t + 1\n  c ifTrue: [[:z | w := z. w] value: i]]\nt",
    "c := true\n1 to: 3 do: [:i | c ifTrue: [t := t + ([:z | w := z. w] value: i)]]\nt",
    "c := true\n1 to: 3 do: [:i | c and: [([:z | w := z. w] value: i) > 0]]\nt",
    "c := true\n1 to: 3 do: [:i | c ifTrue: [t := ([:z | w := z. w] value: i)]]\nt",
    "c := true\n1 to: 3 do: [:i | c ifTrue: [c ifTrue: [t := t + ([:z | w := z. w] value: i)]]]\nt",
    "c := true\n[t < 3] whileTrue: [t := t + 1\n  c and: [([:z | w := z. w] value: 1) > 0]]\nt",
    // Measured: a loop inside a method-level arm, `on:do:`, `ensure:`,
    // `value`, a `do:` body or another loop answered a carrier or
    // raised; a `do:`, `collect:` or `inject:` body below the loop too.
    "c := true\nc ifTrue: [1 to: 3 do: [:i | t := t + ([:z | w := z. w] value: i)]]\nt",
    "[1 to: 3 do: [:i | t := t + ([:z | w := z. w] value: i)]] on: Error do: [:e | 0]\nt",
    "[1 to: 3 do: [:i | t := t + ([:z | w := z. w] value: i)]] ensure: [0]\nt",
    "[1 to: 3 do: [:i | t := t + ([:z | w := z. w] value: i)]] value\nt",
    "#(1) do: [:e | 1 to: 3 do: [:i | t := t + ([:z | w := z. w] value: i)]]\nt",
    "c := true\nc ifTrue: [c ifTrue: [1 to: 3 do: [:i | t := t + ([:z | w := z. w] value: i)]]]\nt",
    "2 timesRepeat: [1 to: 3 do: [:i | t := t + ([:z | w := z. w] value: i)]]\nt",
    "1 to: 2 do: [:j | 1 to: 2 do: [:k | 1 to: 3 do: [:i | t := t + ([:z | w := z. w] value: i)]]]\nt",
    "q := 0\n1 to: 2 do: [:j | q := q + 1\n  1 to: 3 do: [:i | t := t + ([:z | w := z. w] value: i)]]\nt",
    "1 to: 3 do: [:i | #(1, 2) do: [:e | t := t + ([:z | w := z. w] value: e)]]\nt",
    // Conservative rejections (not measured failing): a loop in a closure
    // stored by `add:`, and one in a method-level arm with the block
    // as a bare statement.
    "fs := OrderedCollection new\n1 to: 3 do: [:i | fs add: [:x | [:z | w := z. w] value: x]]\nt",
    "c := true\nc ifTrue: [1 to: 3 do: [:i | [:z | w := z. w] value: i]]\nt",
    // An assignment in a nested `do:` body or closure of a condition
    // statement is not the BT-3911 cell.
    "[[:z | #(1) do: [:e | w := e]. z] value: t\n  t < 3] whileTrue: [t := t + 1]\nt",
    // An arm inside a `do:` body or closure is not a bare arm.
    "[[:z | #(1) do: [:e | e > 0 ifTrue: [w := e]]] value: t\n  t < 3] whileTrue: [t := t + 1]\nt",
    "[[:z | [:y | y > 0 ifTrue: [w := y]] value: z] value: t\n  t < 3] whileTrue: [t := t + 1]\nt",
    // A state-touching body: the arm operand and `and:` shapes.
    "c := true\n1 to: 3 do: [:i |\n  self.n := self.n + 1\n  c ifTrue: [t := t + ([:z | w := z. w] value: i)]]\nt",
    "c := true\n1 to: 3 do: [:i |\n  self.n := self.n + 1\n  c and: [([:z | w := z. w] value: i) > 0]]\nt",
    // In a loop condition, whatever the body does.
    "[([:z | w := z. w] value: t) < 3] whileTrue: [self.n := self.n + 1\n  t := t + 1]\nt",
    "[([:z | z > 5 ifTrue: [z := 0]\n  z] value: t) < 3] whileTrue: [t := t + 1]\nt",
    "[([:z | z > 0 ifTrue: [w := z]\n  z] value: t) < 3] whileTrue: [t := t + 1]\nt",
    "[[:z | w := z. w] value: t\n  t < 3] whileTrue: [t := t + 1]\nt",
    "[[:z | z > 0 ifTrue: [w := z]\n  z] value: t\n  t < 3] whileTrue: [t := t + 1]\nt",
    "[([:z | w := z. w] value: t) < 0] whileTrue: [t := t + 1]\nt",
    "[([:z | w := z. w] value: t) > 5] whileFalse: [t := t + 1]\nt",
    "[([:z | w := z. w] value: t) < 0] whileTrue: [t := 5]\nt",
    "[t < 3 and: [([:z | w := z. w] value: t) > 0]] whileTrue: [t := t + 1]\nt",
    "[t < 3 ifTrue: [([:z | w := z. w] value: t) > 0] ifFalse: [false]] whileTrue: [t := t + 1]\nt",
    // The shapes BT-3948's row accepted.
    "#(1, 2, 3) do: [:i | t := t + ([:z | w := z. w] value: i)]\nt",
    "1 to: 3 do: [:i | [:z | w := z. w] value: i]\nt",
    "1 to: 3 do: [:i | r := [:z | w := z. w] value: i. r]\nt",
    "1 to: 3 do: [:i | t := t + ([:z | z + 1] value: i)]\nt",
    "1 to: 3 do: [:i |\n  self.n := self.n + 1\n  t := t + ([:z | w := z. w] value: i)]\nt",
    "t := t + ([:z | w := z. w] value: 2)\nt",
    "c := true\n1 to: 3 do: [:i |\n  t := t + 1\n  c ifTrue: [r := [:z | w := z. w] value: i\n    t := t + r]]\nt",
    "c := true\n1 to: 3 do: [:i | c ifTrue: [c ifTrue: [r := [:z | w := z. w] value: i\n  t := t + r]]]\nt",
    "c := true\n3 timesRepeat: [c and: [r := [:z | w := z. w] value: 2\n  t := t + r\n  true]]\nt",
    "c := true\n[t < 9] whileTrue: [c ifNotNil: [:u | r := [:z | w := z. w] value: 2\n  t := t + r + 1]]\nt",
    "c := true\n1 to: 3 do: [:i |\n  self.n := self.n + 1\n  t := t + 1\n  c ifTrue: [[:z | w := z. w] value: i]]\nt",
    "[[:k | true ifTrue: [x := k]] value: 1\n  t < 3] whileTrue: [t := t + 1]\nt",
];

/// BT-3948: an in-place block that assigns its own local AND writes an outer
/// local inside a loop is no BT-3948 shape: it was left to the Phase 0 position
/// check, which rejected it (measured with the CLI, 2026-10-20). BT-4263 makes
/// the `value:` a local-threading producer in the loop body, so it is accepted
/// and answers 6 on a BEAM in every context
/// (`argBlockLocalInToDo`/`argBlockLocalOperandInToDo` in
/// `adr0131eval_block_test.bt`).
#[test]
fn inline_block_local_that_also_writes_an_outer_local_in_a_loop_is_a_producer() {
    for body in [
        "1 to: 3 do: [:i | [:z | w := z. t := t + w] value: i]\nt",
        "1 to: 3 do: [:i | t := t + ([:z | w := z. t := t + w. w] value: i)]\nt",
    ] {
        for src in [in_class(body), in_value(body), in_actor(body)] {
            let diags = adr0131_diagnostics(&src);
            assert!(diags.is_empty(), "{src}: {diags:?}");
        }
    }
}

/// BT-3982 (closes BT-3981): an actor evaluated block literal (`[...] value`,
/// `[:k | ...] value: x`) that binds a local, writes a field or sends to `self`
/// is a `ThreadedIr` producer wherever it sits (codegen's
/// `generate_evaluated_block_producer`), so its `{Value, State}` carrier never
/// becomes the value. BT-3981's `EvaluatedBlockValue` row is gone: the repro,
/// verbatim, is accepted (it answers `#(3)` on a BEAM,
/// `stdlib/test/bt3982evalblock_test.bt` `testFfiLoopRepro`).
#[test]
fn the_bt3981_evaluated_block_repro_is_accepted() {
    let repro = "Actor subclass: A\n  evalValue =>\n    xs := #(1, 2)\n    (Erlang lists)\n      map: [:x |\n        r := [\n          n := 0\n          xs do: [:y | n := n + y]\n          n\n        ] value\n        r\n      ]\n      with: #(1)\n";
    assert_eq!(residual_messages(repro, None), Vec::<String>::new());
}

/// Whether `src` has no ADR 0131 position diagnostic at all.
fn evaluated_block_accepted(src: &str) -> bool {
    residual_messages(src, None).is_empty()
}

/// The generated corpus of BT-3981, hosts x positions x evaluated blocks x
/// contexts, is accepted everywhere. BT-3981 rejected the actor cells that
/// answered the raw tuple (any argument, `^E` in a block, `r := E` / `E` last /
/// `[E] value` in a plain block, the last statement of a protected body);
/// BT-3982 lowers them as producers, and every cell answers on a BEAM
/// (`stdlib/test/bt3981evalblock_test.bt`, which runs the whole grid). Measured
/// before the lowering (BT-3982): the plain-block hosts (`stored`, `ffi`,
/// `user`) already answered the value in every position once ADR 0137 made
/// them actor closures (fields in place, no `State`); the leaking cells were
/// the `State`-threading hosts (`method`, `arm`, `collect`, `protected`).
/// The grid is generated by the shared
/// [`evaluated_block_grid`](crate::test_helpers::evaluated_block_grid), which
/// `beamtalk-codegen`'s `evaluated_block_grid_corpus` compiles through the
/// `ThreadedIr` verifier and `erlc` (BT-4274).
#[test]
fn evaluated_block_value_corpus_is_accepted_everywhere() {
    let cells = evaluated_block_grid::cells();
    for cell in &cells {
        let src = cell.source();
        assert!(
            evaluated_block_accepted(&src),
            "{}:\n{src}\n{:?}",
            cell.label(),
            residual_messages(&src, None)
        );
    }
    assert_eq!(cells.len(), evaluated_block_grid::CELL_COUNT);
}

/// The shapes BT-3981 rejected outside the grid are accepted too: a
/// parenthesized evaluated block, an operand, a field assignment's value, a
/// non-last statement of a loop body, `value:` in a plain block (each has a
/// BEAM cell in `bt3982evalblock_test.bt`).
#[test]
fn a_parenthesized_operand_or_field_valued_evaluated_block_is_accepted() {
    for body in [
        "r := [n := 3. n] value\nr",
        "r := ([n := 3. n] value)\nr",
        "([n := 3. n] value)",
        "[:k | n := k. n] value: 3",
        "b := [:z | [:k | n := k. n] value: 3]\nb value: 1",
        "[n := 3. n] value + 1",
        "self.n := [m := 3. m] value",
        "#(1) do: [:z | [n := 3. n] value. nil]\nnil",
        "#(1) do: [:z | [n := 3. n] value]\nnil",
        "{[:y | self.n := y] value: 5, self.n}",
        "#[[:y | self.n := y] value: 5, self.n]",
        "([:y | self.n := y] value: 5) + self.n",
        "{[:y :z | self.n := y + z] value: 2 value: 3, self.n}",
    ] {
        let src = in_actor(body);
        assert!(evaluated_block_accepted(&src), "{src}");
    }
}

/// Every cell of the BEAM-run fixtures (`stdlib/test/bt3981evalblock_test.bt`,
/// `stdlib/test/bt3982evalblock_test.bt`) is a shape the check accepts.
#[test]
fn the_beam_run_evaluated_block_cells_are_accepted() {
    for src in [
        include_str!("../../../../../stdlib/test/fixtures/bt3981evalblock_actor.bt"),
        include_str!("../../../../../stdlib/test/fixtures/bt3981evalblock_value.bt"),
        include_str!("../../../../../stdlib/test/fixtures/bt3981evalblock_class.bt"),
        include_str!("../../../../../stdlib/test/fixtures/bt3982evalblock_actor.bt"),
    ] {
        assert!(
            evaluated_block_accepted(src),
            "{:?}",
            residual_messages(src, None)
        );
    }
}

/// BT-3982 (closes BT-3981): an evaluated block that binds a local, in the body
/// of a `do:`, collection operation or loop that writes an outer local, is
/// accepted at every position: before the producer, as a statement it was a
/// `ThreadedIr` verifier rejection or an `erlc` unbound `StateAcc` (the fold
/// body's raw Tier 2 tuple unpack), so BT-3981 rejected it. In a counted loop
/// (`to:do:`, `timesRepeat:`) or `whileTrue:` too, since BT-3947 deleted
/// BT-3948's `InlineBlockLocalInLoop` row (BEAM cells in
/// `bt3947inline_block_loop_test.bt`). Class and value-type methods answer
/// everywhere.
#[test]
fn evaluated_block_in_a_fold_that_writes_an_outer_local() {
    let hosts = [
        "#(1) do: [:z | {B}]",
        "#(1) collect: [:z | {B}]",
        "#(1) inject: 0 into: [:a :z | {B}]",
        "#(1) select: [:z | {B}. true]",
        "#(1) detect: [:z | {B}. true] ifNone: [0]",
        "1 to: 1 do: [:z | {B}]",
        "1 timesRepeat: [{B}]",
        "i := 0. [i < 1] whileTrue: [i := i + 1. {B}]",
    ];
    let bodies = [
        "r := 3. [n := 3. n] value",
        "r := 3. [n := 3. n] value. 4",
        "[n := 3. n] value. r := 3",
        "r := 3. [[n := 3. n] value] value",
        "r := 3. [:k | n := k. n] value: 3",
        "q := [n := 3. n] value. r := q",
        "r := 3. q := [n := 3. n] value. q",
        "r := [n := 3. n] value",
        "r := 3. true ifTrue: [[n := 4. n] value] ifFalse: [0]",
        "true ifTrue: [r := [n := 3. n] value] ifFalse: [0]",
    ];
    for host in hosts {
        for body in bodies {
            let program = format!("r := 0\n{}\nr", host.replace("{B}", body));
            for src in [in_actor(&program), in_class(&program), in_value(&program)] {
                assert!(evaluated_block_accepted(&src), "{src}");
            }
        }
    }
}

/// BT-3982: an evaluated block under any enclosing fold-like block that writes
/// an outer local, through a protected body, another evaluated block or an
/// unmeasured selector's block, nested more than four deep, under two folds
/// that write different locals, or in a block of a selector BT-3981 had no
/// cell for, is accepted (BEAM cells in `bt3982evalblock_test.bt`). The
/// BT-3917 pins (`bt3971test.bt` `assigned`, `bt3939tier2inlined_test.bt`
/// `evalValue`) too.
#[test]
fn evaluated_block_under_any_enclosing_construct_is_accepted() {
    for body in [
        "r := 0\n#(1) do: [:y | r := 1. #(1) do: [:z | [n := 3. n] value. 4]]\nr",
        "r := 0\n#(1) do: [:y | r := 1. #(1) collect: [:z | q := [n := 3. n] value. q]]\nr",
        "r := 0\n#(1) do: [:y | r := 1. [[n := 3. n] value. 4] on: Error do: [:e | 0]]\nr",
        "r := 0\n#(1) do: [:y | r := 1. [[[n := 3. n] value. 4] value. 5] value]\nr",
        "r := 0\n#(1) collect: [:y | r := 1. [[n := 3. n] value] ensure: [nil]]\nr",
        "r := 0\n#(1) do: [:z | r := 3. #(2) do: [:y | [n := 4. n] value]]\nr",
        "r := 0\n#(1) do: [:z | r := 3. [[n := 4. n] value. 5] on: Error do: [:e | 0]]\nr",
        "r := 0\n#(1) do: [:y | r := 1. true ifTrue: [q := [n := 3. n] value. q]]\nr",
        "[[[[n := 3. n] value] value] value] value",
        "[[[[[n := 3. n] value] value] value] value] value",
        "r := 0\ns := 0\n#(1) do: [:y | r := 1. #(1) do: [:z | s := [n := 3. n] value]]\nr",
        "s := 0\n#(1) do: [:y | #(1) do: [:z | s := [n := 3. n] value]]\ns",
        "#(1) at: 5 ifAbsent: [[n := 3. n] value]",
        "#(1) at: 5 ifAbsent: [r := [n := 3. n] value. r]",
        "flag := true\nflag or: [[n := true. n] value]",
        "#(1) reject: [:z | [n := true. n] value]",
        "#(1) anySatisfy: [:z | [n := true. n] value]",
        "#(1) keysAndValuesDo: [:k :v | [n := 3. n] value]",
        "r := 0\nflag := true\n#(1) do: [:y | r := 1. flag or: [[n := true. n] value. true]]\nr",
        "r := 0\n#(1) do: [:y | r := 1. #(1) at: 5 ifAbsent: [[n := 3. n] value. 4]]\nr",
        "r := 0\n#(1) do: [:y | r := 1. nil ifNil: [3] ifNotNil: [:v | [n := 3. n] value. 4]]\nr",
        "r := 0\nflag := true\n#(1) do: [:y | r := 1. flag or: [r := [n := true. n] value. true]]\nr",
        "r := 0\n#(1) reject: [:z | r := [n := 3. n] value. true]\nr",
        "r := 0\nflag := true\nflag or: [true ifTrue: [r := [n := 3. n] value] ifFalse: [0]. true]\nr",
    ] {
        let src = in_actor(body);
        assert!(evaluated_block_accepted(&src), "{src}");
    }
    // `whileFalse:` is a loop: the block's own local is accepted whether or
    // not the body also writes the counter (`testWhileFalseAssign` answers 3;
    // the first was BT-3948's until BT-3947, `bt3947inline_block_loop_test.bt`).
    for body in [
        "i := 0\n[i >= 1] whileFalse: [i := i + 1. [n := 3. n] value]\ni",
        "r := 0\n[r > 1] whileFalse: [r := [n := 3. n] value]\nr",
    ] {
        let src = in_actor(body);
        assert!(evaluated_block_accepted(&src), "{src}");
    }
    let bt3971 = "Actor subclass: A\n  state: hits = 0\n  assigned =>\n    (Erlang lists)\n      map: [:x |\n        r := [\n          n := 3\n          n\n        ] value\n        r\n      ]\n      with: #(1)\n";
    assert!(evaluated_block_accepted(bt3971));
}

/// BT-3947: measured correct on a BEAM by BT-3981 (answers 1: a `whileTrue:`
/// condition whose first statement is an evaluated block that assigns a
/// local, then `self.n < 1`), and conservatively rejected by BT-3948's
/// `InlineBlockLocalInLoop` until BT-3947 deleted the row. Accepted; the
/// `BUnit` cell `whileCondNonLast` (`bt3981evalblock_test.bt`) runs it, and so
/// does a nested evaluated block in a counted loop body.
#[test]
fn bt3981_measured_while_condition_cell_is_accepted() {
    for body in [
        "self.n := 0\n[\n  [w := 3. w] value\n  self.n < 1] whileTrue: [self.n := self.n + 1]\nself.n",
        "1 to: 3 do: [:i | t := t + ([[n := 3. n] value] value)]\nt",
    ] {
        let src = in_actor(body);
        assert!(evaluated_block_accepted(&src), "{src}");
    }
}

// ---------------------------------------------------------------------------
// BT-4003: the residuals found during BT-3912, made loud
// ---------------------------------------------------------------------------

/// BT-4003 item 1: an error leaving an `ensure:` protected block after it
/// wrote a local its cleanup reads. Measured on a BEAM in a class, a value
/// type, an actor and the REPL: `[[t := 9. 1 / 0] ensure: [rec record: t]] on:
/// Error do: [:e | nil]` records 0 (the entry `t`), silently, and so does a
/// raise in a later iteration of a loop that wrote `t`. Rejected, by design
/// (ADR 0133): anything that may raise after the write, in evaluation order.
/// Accepted (measured right): a write that is the last thing the protected
/// block does, one only preceded by what may raise, and a cleanup that does
/// not read the write.
#[test]
fn bt4003_an_ensure_protected_block_that_may_raise_after_a_write_is_rejected() {
    let rejected = [
        "[t := 9. 1 / 0] ensure: [t printString]\nt",
        "[t := 9. self foo] ensure: [t printString]\nt",
        "[#(1, 2, 3) do: [:i | t := t + i. i == 2 ifTrue: [1 / 0]]] ensure: [t printString]\nt",
        // A loop body's next iteration runs after this one's write.
        "[#(1, 2) do: [:i | t := t + i]] ensure: [t printString]\nt",
        "[t := t + 1. #(1, 2) size] ensure: [t printString]\nt",
        "[t := 1. #[1, 2] printString] ensure: [t printString]\nt",
        "[true ifTrue: [t := 1]. t printString] ensure: [t printString]\nt",
        "[t := 1. [3] ensure: [4]] ensure: [t printString]\nt",
        "[t := 1. #(1, 2) match: [_ -> 0]] ensure: [t printString]\nt",
        // BT-4248: conservative. A raise an inner `on:do:` catches still
        // counts, though the cleanup would see 9.
        "[[t := 9. 1 / 0] on: Error do: [:e | 0]] ensure: [t printString]\nt",
    ];
    for body in rejected {
        for src in [in_class(body), in_value(body), in_actor(body)] {
            let errors = analysis_errors(&src, &[]);
            assert_eq!(errors.len(), 1, "{src}: {errors:?}");
            let e = &errors[0];
            assert!(
                e.message.contains("may raise an error after writing it"),
                "{}",
                e.message
            );
            assert!(e.message.contains("(ADR 0133)"), "{}", e.message);
            assert!(
                e.hint
                    .as_deref()
                    .is_some_and(|h| h.contains("after the `ensure:`")
                        && h.contains("the check is conservative")
                        && h.contains("do not read `t` in the cleanup")),
                "{:?}",
                e.hint
            );
        }
        // (At the REPL `t` is a binding that may hold a block, so a send to
        // it may be the non-local-return cause instead.)
        let errors = analysis_errors(&format!("{body}\n"), &["t"]);
        assert!(
            errors
                .iter()
                .any(|e| e.message.contains("the cleanup would not see the new `t`")),
            "REPL {body}: {errors:?}"
        );
    }
    let accepted = [
        "[t := 9] ensure: [t printString]\nt",
        "[t := t + 1] ensure: [t printString]\nt",
        "[1 / 0. t := 9] ensure: [t printString]\nt",
        "[t := self foo] ensure: [t printString]\nt",
        "[t := 1. 7] ensure: [t printString]\nt",
        "[true ifTrue: [t := 1] ifFalse: [t := 2]] ensure: [t printString]\nt",
        "[t := 9. 1 / 0] ensure: [0]\nt",
        "[t := 9. 1 / 0] ensure: [t := 0]\nt",
        "[t := 9. 1 / 0] on: Error do: [:e | t printString]\nt",
        "#(1, 2) do: [:k | [t := t + k] ensure: [t printString]]\nt",
        "[#(1, 2) do: [:t | t printString]] ensure: [t printString]\nt",
    ];
    for body in accepted {
        for src in [in_class(body), in_value(body), in_actor(body)] {
            let errors = analysis_errors(&src, &[]);
            assert!(errors.is_empty(), "{src}: {errors:?}");
        }
    }
}

/// BT-4003 item 2: a `^` in a block that is not run where it is written (a
/// closure) answers the values of the locals it captured when it was created.
/// Measured on a BEAM in a class, a value type, an actor and the REPL: `t := 0.
/// b := [^t]. t := 5. b value` answers 0, silently, and so does a closure
/// created before a loop that writes `t`. Rejected when the closure reads a
/// local assigned after it (or in a loop or fold body around it); at the REPL,
/// when it reads any binding. Accepted (measured right): a closure that reads
/// only its own parameters and locals (`[:z | w := z. ... ^w]`), and one whose
/// locals are written only before it.
#[test]
fn bt4003_a_returning_closure_that_reads_a_local_assigned_later_is_rejected() {
    let rejected = [
        "b := [^t]\nt := 5\nb value\n0",
        "b := [^t]\n#(1, 2) do: [:x | t := t + x. x == 2 ifTrue: [b value]]\n0",
        "b := [:x | t > 0 ifTrue: [^t]. x]\nt := 5\nb value: 1",
        "#(1, 2) do: [:x | CvA ap: [^t]. t := t + x]\n0",
        "[t < 3] whileTrue: [t := t + 1. CvA ap: [^t]]\n0",
        // BT-4248: conservative. A block passed to a user method counts as
        // escaping (ADR 0133) even if the method runs it before returning.
        "CvA ap: [^t]\nt := 5\n0",
    ];
    for body in rejected {
        for src in [in_class(body), in_value(body), in_actor(body)] {
            let errors = analysis_errors(&src, &[]);
            assert_eq!(errors.len(), 1, "{src}: {errors:?}");
            let e = &errors[0];
            assert!(e.message.contains("returns non-locally"), "{}", e.message);
            assert!(e.message.contains("`t`"), "{}", e.message);
            assert!(e.message.contains("BT-4003"), "{}", e.message);
            // BT-4248: the stale answer is not stated as a certainty.
            assert!(e.message.contains("may answer a stale"), "{}", e.message);
            assert!(
                e.message.contains("rejected conservatively"),
                "{}",
                e.message
            );
        }
    }
    let accepted = [
        "b := [:z | w := z. #(1, 2) do: [:k | w := w + k. k == 2 ifTrue: [^w]]. -2]\nb value: 10\n0",
        "t := 5\nb := [^t]\nb value\n0",
        "b := [:x | ^x]\nt := 5\nb value: t",
        "b := [^0]\nt := 5\nb value",
        "t := 5\nCvA ap: [^t]\n0",
        // Run in place: the block sees the current `t`.
        "#(1, 2) do: [:x | t := t + x. x == 2 ifTrue: [^t]]\n0",
        "t := 5\n[^t] value",
        "b := [t]\nt := 5\nb value",
    ];
    for body in accepted {
        for src in [in_class(body), in_value(body), in_actor(body)] {
            let errors = analysis_errors(&src, &[]);
            assert!(errors.is_empty(), "{src}: {errors:?}");
        }
    }
    // The REPL: any binding the closure reads may be assigned by a later input.
    for (input, known) in [
        ("b := [^u]\n", &["u"][..]),
        ("u := 0\nb := [^u]\n", &[][..]),
    ] {
        let errors = analysis_errors(input, known);
        assert!(
            errors.iter().any(|e| e.message.contains("the binding `u`")),
            "REPL {input}: {errors:?}"
        );
    }
    for (input, known) in [("b2 := [:x | ^x]\n", &[][..]), ("[^u] value\n", &["u"][..])] {
        let errors = analysis_errors(input, known);
        assert!(errors.is_empty(), "REPL {input}: {errors:?}");
    }
}

/// An actor method holding `probe`'s body, with the fields and the
/// state-changing method the BT-4003 item 3 shapes send to.
fn in_items_actor(body: &str) -> String {
    format!(
        "Actor subclass: Ac\n  state: n = 0\n  state: items = #(1, 2)\n\n  bump =>\n    self.n := self.n + 1\n    self.n\n\n  probe =>\n    t := 0\n{}\n",
        indent(body)
    )
}

/// BT-4287 (BT-4003 item 3, closing the BT-4276 narrowing): in an actor
/// method, a loop or fold whose block sends to `self` or writes a field (and
/// writes no outer local), as an operand inside another loop or fold body, is
/// accepted at every producer site of its statement (and, since BT-4310, at
/// every other operand: `bt4310_*`). It was rejected until BT-4287: compiled in place,
/// it lost its state changes, answered the raw `{Value, State}` pair or
/// crashed. Codegen now lowers it as a producer of the frame that holds it
/// (`is_family_only_fold_value_site`, proved over
/// `arm_operand_carrier_corpus.rs`); measured right on a BEAM in
/// `stdlib/test/bt4003residuals_test.bt` (actor and class columns) and
/// `stdlib/test/bt4276fold_in_closure_test.bt`.
#[test]
fn bt4287_an_actor_state_fold_as_an_operand_in_a_fold_body_is_accepted() {
    let accepted = [
        // The shapes the BT-4003 row rejected.
        "r := #(1, 2) inject: 0 into: [:a :x | a + (self.items inject: 0 into: [:b :y | b + self bump])]\nr",
        "#(1, 2) do: [:x | x + (self.items inject: 0 into: [:b :y | b + self bump])]\nself.n",
        "r := #(1, 2) collect: [:x | x max: (self.items inject: 0 into: [:b :y | b + self bump])]\nr",
        "#(1, 2) do: [:x | (self.items do: [:y | self bump]) isNil]\nself.n",
        "#(1, 2) do: [:x | (self.items collect: [:y | self.n := self.n + 1]) size]\nself.n",
        "r := #(1, 2) collect: [:x | x + (self.items collect: [:y | self.n := self.n + 1]) size]\nr",
        "2 timesRepeat: [#[self.items do: [:y | self bump]]]\nself.n",
        "#(1, 2) do: [:x | [x + (self.items inject: 0 into: [:b2 :y | b2 + self bump])] value]\nself.n",
        "#(1, 2) do: [:x | x > 0 ifTrue: [x + (self.items inject: 0 into: [:b2 :y | b2 + self bump])]]\nself.n",
        "b := [#(1, 2) do: [:x | x + (self.items inject: 0 into: [:b2 :y | b2 + self bump])]]\nb value\nself.n",
        // The shapes it accepted.
        "#(1, 2) do: [:x | self.items do: [:y | self bump]]\nself.n",
        "#(1, 2) do: [:x | q := self.items inject: 0 into: [:b :y | b + self bump]. q]\nself.n",
        "#(1, 2) do: [:x | self.items do: [:y | self.n := self.n + 1]]\nself.n",
        "r := #(1, 2) collect: [:x | x + (self.items collect: [:y | self bump]) size]\nr",
        "#(1, 2) do: [:x | (self.items collect: [:y | self bump]) size]\nself.n",
        "r := #(1, 2) collect: [:x | (self.items select: [:y | self bump > 0]) size]\nr",
        "2 timesRepeat: [(self.items collect: [:y | self bump]) size]\nself.n",
        "#(1, 2) do: [:x | x > 0 ifTrue: [(self.items collect: [:y | self bump]) size]]\nself.n",
        "#(1, 2) do: [:x | b := [x + (self.items inject: 0 into: [:b2 :y | b2 + self bump])]. t := b value]\nt",
        "r := #(1, 2) collect: [:x | [x + (self.items inject: 0 into: [:b2 :y | b2 + self bump])]]\nr collect: [:blk | blk value]",
        "#(1, 2) do: [:x | b := [(self.items do: [:y | self bump]) isNil]. b value]\nself.n",
        "#(1, 2) do: [:x | b := [(self.items collect: [:y | self.n := self.n + 1]) size]. b value]\nself.n",
        // At the method level, and with a pure inner fold.
        "r := 1 + (self.items inject: 0 into: [:b :y | b + self bump])\nr",
        "#(1, 2) do: [:x | x + (self.items inject: 0 into: [:b :y | b + y])]\nself.n",
        // One that writes an outer local is the position check's.
        "1 to: 2 do: [:i | t := #[#(1, 2) do: [:x | t := t + 1. self.n := self.n + 1], t] size]\nt",
    ];
    for body in accepted {
        let src = in_items_actor(body);
        let errors = analysis_errors(&src, &[]);
        assert!(errors.is_empty(), "{src}: {errors:?}");
    }
}

/// BT-4310 (found in the BT-4287 review; was PIN-BUG
/// `bt4310_..._is_rejected`): in an actor method, a loop or fold whose block
/// sends to `self` or writes a field, at an operand the sequencing rule leaves
/// to another lowering (a conditional's receiver, a lookup key, a cascade
/// message's argument, an argument of a `super`, `error:`, block-invocation,
/// cast or block-taking send), at the method root and in every frame, is
/// accepted. Measured on a BEAM before BT-4310 lowered it, every shape below
/// crashed (`Tuple does not understand '>'`), answered the raw carrier or a
/// wrong value, or dropped the writes, so the `StateFoldUnsequencedOperand`
/// row rejected it. Codegen now registers it as a producer site of the frame
/// that lowers the statement (`family_only_operand_site_exprs`, proved over
/// `arm_operand_carrier_corpus.rs`); measured right in
/// `stdlib/test/bt4003residuals_test.bt` (actor and class columns).
#[test]
fn bt4310_an_actor_state_fold_at_an_unsequenced_operand_is_accepted() {
    let fold = "(self.items inject: 0 into: [:b :y | b + self bump])";
    let positions = [
        "({f} > 3) ifTrue: [1] ifFalse: [0]",
        "(0 < {f}) ifTrue: [1] ifFalse: [0]",
        "({f} > 3) and: [true]",
        "({f} > 3) or: [false]",
        "{f} ifNil: [0] ifNotNil: [:v | v + 1]",
        "#{3 => 30} at: {f} ifAbsent: [0]",
        "super printString: {f}",
        "self error: {f} printString",
        "[:z | z + 1] value: {f}",
        "self apply: {f} with: [:z | z]",
        "0 max: 1; max: {f}",
        "self fieldAt: #n put: ({f} max: 1)",
    ];
    for position in positions {
        let value = position.replace("{f}", fold);
        for body in [
            format!("r := {value}\nr"),
            format!("r := #(1, 2) collect: [:x | {value}]\nr"),
            format!("#(1, 2) do: [:x | 2 timesRepeat: [{value}]]\nself.n"),
            format!("#(1, 2) do: [:x | x match: [1 -> {value}; _ -> 0]]\nself.n"),
            format!("r := 1 match: [1 -> {value}; _ -> 0]\nr"),
            format!("b := [{value}]\nb value"),
        ] {
            // A `match:` arm holds an expression, not a cascade.
            if body.contains("->") && position.contains(';') {
                continue;
            }
            let src = in_items_actor(&body);
            let errors = analysis_errors(&src, &[]);
            assert!(errors.is_empty(), "{src}: {errors:?}");
        }
    }
    // A cast's argument (a cast is a statement only).
    for body in [
        format!("Transcript show: {fold} printString!\nself.n"),
        format!("#(1, 2) do: [:x | Transcript show: {fold} printString!]\nself.n"),
    ] {
        let src = in_items_actor(&body);
        let errors = analysis_errors(&src, &[]);
        assert!(errors.is_empty(), "{src}: {errors:?}");
    }
}

/// BT-4288 (BT-4003 item 5): a `^` in the body of a loop or collection
/// operation at the REPL ends the input with its value, as in a method (it
/// used to be ignored, and was a compile error until codegen established the
/// REPL eval's non-local-return boundary). So is a `^` at the root, in a
/// conditional arm, an evaluated block, a protected block and a stored
/// closure. Two shapes stay rejected: such a `^` inside the value of a
/// top-level assignment (the workspace would bind the variable to the input's
/// value, which a method never assigns), and, as on main (BT-4003), a loop
/// body `^` whose loop is held in a closure: the closure may run in a later
/// input, where no boundary catches the throw.
#[test]
fn bt4288_a_return_in_a_repl_loop_body_is_accepted() {
    for input in [
        "#(1, 2) do: [:x | ^x]\n",
        "#(1, 2) collect: [:x | ^x]\n",
        "3 timesRepeat: [^8]\n",
        "1 to: 3 do: [:i | ^i]\n",
        "#(1, 2) inject: 0 into: [:a :x | ^x]\n",
        "[n < 3] whileTrue: [^10]\n",
        "[^10] whileFalse\n",
        "#(1, 2) do: [:x | true ifTrue: [^x]]\n",
        "true ifTrue: [#(1, 2) do: [:x | ^x]]\n",
        "w := 0\n#(1, 2, 3) do: [:x | w := w + x. x == 2 ifTrue: [^w]]\n",
        "(#(1, 2) do: [:x | ^x]) size\n",
        "true ifTrue: [r := #(1, 2) do: [:x | ^x]]\n",
    ] {
        let errors = analysis_errors(input, &["n"]);
        assert!(errors.is_empty(), "REPL {input}: {errors:?}");
    }
    for input in [
        "r := #(1, 2) do: [:x | ^x]\n",
        "w := 0\nr := #(1, 2) inject: 0 into: [:a :x | x == 2 ifTrue: [^w]. a + x]\n",
        "r := (#(1, 2) collect: [:x | ^x]) size\n",
        "#(a, b) := #(1, 2) collect: [:x | ^x]\n",
    ] {
        let errors = analysis_errors(input, &[]);
        assert!(
            errors
                .iter()
                .any(|e| e.message.contains("never completes") && e.message.contains("BT-4312")),
            "REPL {input}: {errors:?}"
        );
    }
    for input in [
        "b := [#(1, 2) do: [:x | ^x]]\n",
        "Holder keep: [#(1, 2) do: [:x | ^x]]\n",
        "true ifTrue: [b := [#(1, 2) do: [:x | ^x]]]\n",
        "#(1, 2) do: [:x | b := [#(3) do: [:y | ^y]]]\n",
        "b := [:k | 1 to: k do: [:i | i == 2 ifTrue: [^i]]]\n",
    ] {
        let errors = analysis_errors(input, &[]);
        assert!(
            errors
                .iter()
                .any(|e| e.message.contains("loop would ignore it")),
            "REPL {input}: {errors:?}"
        );
    }
    for input in [
        "^7\n",
        "true ifTrue: [^3]\n",
        "[^4] value\n",
        "[^5] on: Error do: [:e | 0]\n",
        "[^55] ensure: [0]\n",
        "b2 := [:x | ^x]\n",
        "#(1, 2) do: [:x | b2 := [:y | ^y]]\n",
    ] {
        let errors = analysis_errors(input, &[]);
        assert!(errors.is_empty(), "REPL {input}: {errors:?}");
    }
    let body = "#(1, 2, 3) do: [:x | t := t + x. x == 2 ifTrue: [^t]]\n-1";
    for src in [in_class(body), in_value(body), in_actor(body)] {
        let errors = analysis_errors(&src, &[]);
        assert!(errors.is_empty(), "{src}: {errors:?}");
    }
}

/// BT-4312 (owner decision A + A1): every REPL `^` run in place ends the
/// input, as in a method, so the BT-4288 rule covers a `^` at the root, in a
/// conditional arm, an evaluated block and a protected block too. Such a `^`
/// in a multi-statement input is accepted wherever it sits; inside the value
/// of a top-level assignment it is the BT-4288 error, since the workspace
/// would bind the variable to the input's value. A `^` in a closure is
/// neither: it answers its value where it stands.
#[test]
fn bt4312_a_return_run_in_place_at_the_repl_ends_the_input() {
    for input in [
        "x := 1\n^7\nx := 2\n",
        "true ifTrue: [^3]\n5\n",
        "x := 4\nx > 3 ifTrue: [^x * 10] ifFalse: [0]\nx := 0\n",
        "[^4] value\nx := 0\n",
        "[1 / 0] on: Error do: [:e | ^#caught]\nx := 0\n",
        "[^55] ensure: [0]\nx := 0\n",
        "true ifTrue: [r := true ifTrue: [^3]]\n",
        "r := [:y | ^y]\nr value: 3\n",
        "r := [true ifTrue: [^3]]\n",
    ] {
        let errors = analysis_errors(input, &[]);
        assert!(errors.is_empty(), "REPL {input}: {errors:?}");
    }
    for input in [
        "r := true ifTrue: [^3]\n",
        "r := false ifTrue: [0] ifFalse: [^4]\n",
        "x := 1\nr := x > 0 ifTrue: [^3] ifFalse: [4]\n",
        "r := [^3] value\n",
        "r := [^3] on: Error do: [:e | 0]\n",
        "r := [1 / 0] on: Error do: [:e | ^0]\n",
        "r := [^3] ensure: [0]\n",
        "r := (true ifTrue: [^3]) + 1\n",
        "#(a, b) := true ifTrue: [^#(1, 2)]\n",
    ] {
        let errors = analysis_errors(input, &[]);
        assert!(
            errors
                .iter()
                .any(|e| e.message.contains("never completes") && e.message.contains("BT-4312")),
            "REPL {input}: {errors:?}"
        );
    }
}

/// BT-4312: the one classifier of a top-level scope's `^`s, and the REPL
/// eval's share of it (every in-place `^` but the input's whole last
/// statement).
#[test]
fn bt4312_in_place_returns_classify_every_return_position() {
    use crate::semantic_analysis::block_facts::{classify_in_place_returns, repl_eval_returns};
    use crate::source_analysis::{lex_with_eof, parse};
    let classify = |src: &str| {
        let (parsed, diags) = parse(lex_with_eof(src));
        assert!(diags.is_empty(), "{src}: {diags:?}");
        let exprs: Vec<_> = parsed
            .expressions
            .into_iter()
            .map(|s| s.expression)
            .collect();
        let returns = classify_in_place_returns(exprs.iter());
        (
            returns.in_place.len(),
            returns.in_closure.len(),
            repl_eval_returns(&exprs).len(),
        )
    };
    // (source, in place, in a closure's loop, throw to the eval)
    for (src, expected) in [
        ("^7", (1, 0, 0)),
        ("x := 1\n^7", (1, 0, 0)),
        ("x := 1\n^7\nx := 2", (1, 0, 1)),
        ("true ifTrue: [^3]", (1, 0, 1)),
        ("true ifTrue: [^3]\n5", (1, 0, 1)),
        ("[^4] value", (1, 0, 1)),
        ("[^5] on: Error do: [:e | ^6]", (2, 0, 2)),
        ("[^55] ensure: [0]", (1, 0, 1)),
        ("#(1, 2) do: [:x | ^x]", (1, 0, 1)),
        ("^(#(1, 2) do: [:x | ^x])", (2, 0, 1)),
        ("b := [:x | ^x]", (0, 0, 0)),
        ("b := [true ifTrue: [^3]]", (0, 0, 0)),
        ("b := [#(1, 2) do: [:x | ^x]]", (0, 1, 0)),
        ("#(1, 2) do: [:z | b := [:y | ^y * z]]", (0, 0, 0)),
    ] {
        assert_eq!(classify(src), expected, "{src}");
    }
}

// ---------------------------------------------------------------------------
// BT-4430: an `on:do:`/`ensure:` that codegen does not inline
// ---------------------------------------------------------------------------

/// BT-7062: a two-block send with one literal block that assigns a local and
/// one block value is lowered in place, whatever expression the block value is;
/// what normalisation leaves alone (a `super` receiver) is an escape, never a
/// write that is lost.
#[test]
fn a_write_next_to_a_block_value_is_threaded_or_an_escape() {
    for body in [
        "b := [5]\nc ifTrue: [t := 9] ifFalse: b\nt",
        "b := [5]\nc ifFalse: b ifTrue: [t := 9]\nt",
        "c ifTrue: [t := 9] ifFalse: (c foo: [5])\nt",
        "b := [:v | v]\nc ifNil: [t := 9] ifNotNil: b\nt",
        "b := [5]\nc ifNotNil: [:v | t := v] ifNil: b\nt",
        "b := [5]\n#(1, 2) do: [:e | t := e] separatedBy: b\nt",
        "b := [:e | e]\n#(1, 2) do: b separatedBy: [t := 9]\nt",
        "b := [5]\nr := c ifTrue: [t := 9] ifFalse: b\nt + r",
    ] {
        let body = format!("c := 1 > 2\n{body}");
        for src in [in_class(&body), in_value(&body), in_actor(&body)] {
            let diags = adr0131_diagnostics_with(&src, &[]);
            assert!(diags.is_empty(), "{src}: {diags:?}");
        }
    }
    for body in [
        "b := [5]\nsuper ifTrue: [t := 9] ifFalse: b\nt",
        "b := [5]\nsuper ifNil: b ifNotNil: [:v | t := v]\nt",
    ] {
        for src in [in_value(body), in_actor(body)] {
            let diags = adr0131_diagnostics_with(&src, &[]);
            let s6 = of_category(&diags, DiagnosticCategory::Tier2BlockNoReturnChannel);
            assert_eq!(s6.len(), 1, "{src}: {diags:?}");
            assert!(
                s6[0]
                    .message
                    .contains("whose other block is not written in place"),
                "{src}: {}",
                s6[0].message
            );
        }
    }
}

/// A literal block that takes another number of arguments than a conditional or
/// `do:separatedBy:` passes it raises `arity_mismatch` when it runs. A write in it, or in a
/// writing block next to it, can't be threaded, so it is an escape.
#[test]
fn a_write_in_a_block_of_another_arity_is_an_escape() {
    for body in [
        "#(1, 2) do: [t := 9] separatedBy: [nil]\nt",
        "#(1, 2) do: [:e :k | t := e] separatedBy: [nil]\nt",
        "#(1, 2) do: [:e | nil] separatedBy: [:s | t := s]\nt",
        "c ifTrue: [:p | t := 9] ifFalse: [nil]\nt",
        "c ifFalse: [:p | t := 9] ifTrue: [nil]\nt",
        "c ifNil: [:p | t := 9] ifNotNil: [:v | nil]\nt",
        "b := [5]\nc ifTrue: [:p | t := 9] ifFalse: b\nt",
        "c ifNil: [nil] ifNotNil: [:v :w | t := 9]\nt",
        // BT-7068: a send with one block.
        "c ifTrue: [:p | t := 9]\nt",
        "c ifFalse: [:p | t := 9]\nt",
        "c and: [:p | t := 9. true]\nt",
        "c or: [:p | t := 9. true]\nt",
        "c ifNil: [:p | t := 9]\nt",
        "c ifNotNil: [:v :w | t := 9]\nt",
        // As a value, in a nested construct, and with a `^`.
        "r := c ifTrue: [:p | t := 9]\nr printString size + t",
        "#(1, 2) do: [:e | c ifTrue: [:p | t := e]]\nt",
        "c ifTrue: [:p | t := 9. ^t]\nt",
        "c ifTrue: [:p | #(1, 2) do: [:e | t := e]]\nt",
    ] {
        let body = format!("c := 1 > 2\n{body}");
        for src in [in_class(&body), in_value(&body), in_actor(&body)] {
            let diags = adr0131_diagnostics_with(&src, &[]);
            let s6 = of_category(&diags, DiagnosticCategory::Tier2BlockNoReturnChannel);
            assert_eq!(s6.len(), 1, "{src}: {diags:?}");
        }
    }
    // A block that takes the arguments it is passed, or that ignores the value
    // of an `ifNotNil:`, is threaded; one that writes no local is no escape.
    for body in [
        "c ifTrue: [t := 9]\nt",
        "c and: [t := 9. true]\nt",
        "c ifNil: [t := 9]\nt",
        "c ifNotNil: [t := 9]\nt",
        "c ifNotNil: [:v | t := 9]\nt",
        "c ifTrue: [:p | t]\nt",
        "c and: [:q | q foo: t]\nt",
    ] {
        let body = format!("c := 1 > 2\n{body}");
        for src in [in_class(&body), in_value(&body), in_actor(&body)] {
            let diags = adr0131_diagnostics_with(&src, &[]);
            assert!(diags.is_empty(), "{src}: {diags:?}");
        }
    }
    // Both blocks write: both are reported, the one with the right parameters too, so the
    // message must not say that the reported block is the wrong one.
    let src = in_value("c := 1 > 2\nc ifTrue: [t := 1] ifFalse: [:p | t := 2]\nt");
    let diags = adr0131_diagnostics_with(&src, &[]);
    let s6 = of_category(&diags, DiagnosticCategory::Tier2BlockNoReturnChannel);
    assert_eq!(s6.len(), 2, "{diags:?}");
    for d in s6 {
        assert!(
            d.message
                .contains("where a block has a wrong number of parameters"),
            "{}",
            d.message
        );
    }
}

/// An `on:do:`/`ensure:` whose protected body or handler is not a block
/// literal compiles its literal block as a closure, which cannot write an
/// outer local: the write used to be dropped silently (or, in a value-type
/// method, crash the unpack). It is an ADR 0133 escape in every context, the
/// REPL included. Wrapping the block value in a literal threads the write, and
/// a `^` or a read in the closure is still accepted.
#[test]
fn a_write_in_an_uninlined_exception_block_is_an_escape_in_every_context() {
    for (body, selector) in [
        ("b := [5]\nb ensure: [t := 9]\nt", "ensure:"),
        ("c := [nil]\n[t := 9] ensure: c\nt", "ensure:"),
        ("b := [1 / 0]\nb on: Error do: [:e | t := 7]\nt", "on:do:"),
        ("h := [:e | 0]\n[t := 1 / 0] on: Error do: h\nt", "on:do:"),
        ("(self foo: [5]) ensure: [t := 9]\nt", "ensure:"),
        // A write in a construct nested in the closure is the closure's.
        (
            "b := [5]\nb ensure: [#(1, 2) do: [:y | t := t + y]]\nt",
            "ensure:",
        ),
        ("b := [5]\nb ensure: [true ifTrue: [t := 9]]\nt", "ensure:"),
    ] {
        let message = format!(
            "`t` is assigned in a block of an `{selector}` whose blocks are not all written in \
             place, which the compiler runs as a closure and does not thread it through"
        );
        let mut srcs = vec![
            (in_class(body), &[][..]),
            (in_value(body), &[][..]),
            (in_actor(body), &[][..]),
            (in_testcase(body), &[][..]),
        ];
        // No `self` receiver at the REPL root.
        if !body.contains("self") {
            srcs.push((format!("{body}\n"), &["t"][..]));
        }
        for (src, known) in srcs {
            let diags = adr0131_diagnostics_with(&src, known);
            let s6 = of_category(&diags, DiagnosticCategory::Tier2BlockNoReturnChannel);
            assert_eq!(s6.len(), 1, "{src}: {diags:?}");
            assert_eq!(s6[0].message.as_str(), message, "{src}");
            let at = &src[s6[0].span.start() as usize..s6[0].span.end() as usize];
            assert!(at.starts_with("t := "), "{src}: {at}");
            let hint = s6[0].hint.as_deref().unwrap_or_default();
            assert!(hint.contains("[b value]"), "{hint}");
        }
    }
    for body in [
        "b := [5]\n[b value] ensure: [t := 9]\nt",
        "c := [nil]\n[t := 9] ensure: [c value]\nt",
        "b := [5]\nb ensure: [^t]\nt",
        "c := [nil]\n[^t] ensure: c\nt",
        "b := [5]\nb ensure: [Transcript show: t printString]\nt",
    ] {
        for src in [in_class(body), in_value(body), in_actor(body)] {
            let diags = adr0131_diagnostics(&src);
            assert!(diags.is_empty(), "{src}: {diags:?}");
        }
        let diags = adr0131_diagnostics_with(&format!("{body}\n"), &["t"]);
        assert!(diags.is_empty(), "REPL {body}: {diags:?}");
    }
    // An actor field write in such a closure goes through the actor-state cell
    // (BT-4312), so it is no escape.
    let src = in_actor("b := [5]\nb ensure: [self.n := 9]\nself.n");
    let errors = analysis_errors(&src, &[]);
    assert!(errors.is_empty(), "{src}: {errors:?}");
}

/// BT-6020: a list operation outside core's producer table, as a statement in
/// a conditional arm (nested ones included), is lowered by codegen as a producer
/// of the arm. The position check must not report it as a dropped write: its
/// conditional is no producer by the table (the check calls
/// `conditional_producer_writes`), but the check only reports an operand position, and
/// an arm statement is none. Every arm kind, in a class, a value-type and an
/// actor method.
#[test]
fn a_list_op_statement_in_a_conditional_arm_raises_no_position_diagnostic() {
    let ops = [
        "#(1, 2) flatMap: [:i | t := t + 1. #(i)]",
        "#(1, 2) takeWhile: [:i | t := t + 1. i < 2]",
        "#(1, 2) dropWhile: [:i | t := t + 1. i < 2]",
        "#(1, 2) partition: [:i | t := t + 1. i < 2]",
    ];
    for op in ops {
        for arm in [
            format!("f ifTrue: [{op}]"),
            format!("f ifFalse: [{op}]"),
            format!("f ifTrue: [{op}] ifFalse: [{op}]"),
            format!("f ifNil: [{op}]"),
            format!("f ifNotNil: [:v | {op}]"),
            format!("f ifTrue: [g ifTrue: [{op}]]"),
        ] {
            let body = format!("f := true\ng := true\nt := 0\n{arm}\nt");
            for (kind, source) in [
                ("class", in_class(&body)),
                ("value", in_value(&body)),
                ("actor", in_actor(&body)),
            ] {
                let diags = adr0131_diagnostics(&source);
                let errors = of_category(&diags, DiagnosticCategory::UnthreadedLocalWrite);
                assert!(errors.is_empty(), "{kind}: `{arm}`: {errors:?}");
            }
        }
    }
}

/// BT-6022: an `on:do:` that holds a list op writing an outer local raises no
/// position diagnostic as a statement or as an arm statement (codegen lowers it
/// as a producer), while the same `on:do:` at the receiver of a message is still
/// rejected (BT-3913, "the write is not threaded back"). Class and value-type
/// methods.
#[test]
fn a_list_op_in_an_on_do_is_accepted_as_a_statement_and_rejected_as_a_receiver() {
    let ops = [
        "#(1, 2) flatMap: [:i | t := t + 1. #(i)]",
        "#(1, 2) takeWhile: [:i | t := t + 1. i < 2]",
        "#(1, 2) dropWhile: [:i | t := t + 1. i < 2]",
        "#(1, 2) partition: [:i | t := t + 1. i < 2]",
    ];
    for op in ops {
        for stmt in [
            format!("[{op}] on: Error do: [:e | nil]"),
            format!("f ifTrue: [[{op}] on: Error do: [:e | nil]]"),
            format!("f ifTrue: [g ifTrue: [[{op}] on: Error do: [:e | nil]]]"),
        ] {
            let body = format!("f := true\ng := true\nt := 0\n{stmt}\nt");
            for (kind, source) in [("class", in_class(&body)), ("value", in_value(&body))] {
                let diags = adr0131_diagnostics(&source);
                let errors = of_category(&diags, DiagnosticCategory::UnthreadedLocalWrite);
                assert!(errors.is_empty(), "{kind}: `{stmt}`: {errors:?}");
            }
        }
        let receiver = format!("f ifTrue: [([{op}] on: Error do: [:e | #(1)]) size]");
        let body = format!("f := true\nt := 0\n{receiver}\nt");
        for (kind, source) in [("class", in_class(&body)), ("value", in_value(&body))] {
            let diags = adr0131_diagnostics(&source);
            let errors = of_category(&diags, DiagnosticCategory::UnthreadedLocalWrite);
            assert!(!errors.is_empty(), "{kind}: `{receiver}` must be rejected");
        }
    }
}

/// BT-6022: codegen's `exception_producer_locals` takes the list-op recogniser at
/// any method-root site, but Phase 0 decides the position by core's table alone
/// (`exception_producer_writes`). A list-op write inside an `on:do:` that is an
/// assignment's value, a `^` value, a message argument or a receiver is
/// therefore rejected here, in a class and in a value-type method, so codegen
/// never has to lower it. Pins that the two rules cannot drift into a silent
/// write-drop.
#[test]
fn a_list_op_in_an_on_do_is_rejected_at_every_non_statement_method_root_site() {
    let ops = [
        "#(1, 2) flatMap: [:i | t := t + 1. #(i)]",
        "#(1, 2) takeWhile: [:i | t := t + 1. i < 2]",
        "#(1, 2) dropWhile: [:i | t := t + 1. i < 2]",
        "#(1, 2) partition: [:i | t := t + 1. i < 2]",
    ];
    for op in ops {
        for stmt in [
            format!("x := [{op}] on: Error do: [:e | nil]\nt"),
            format!("^[{op}] on: Error do: [:e | nil]"),
            format!("self foo: ([{op}] on: Error do: [:e | nil])\nt"),
            format!("([{op}] on: Error do: [:e | #(1)]) size\nt"),
        ] {
            let body = format!("t := 0\n{stmt}");
            for (kind, source) in [("class", in_class(&body)), ("value", in_value(&body))] {
                let diags = adr0131_diagnostics(&source);
                let errors = of_category(&diags, DiagnosticCategory::UnthreadedLocalWrite);
                assert!(!errors.is_empty(), "{kind}: `{stmt}` must be rejected");
            }
        }
    }
}

/// BT-5980 (ADR 0156 Phase 2c): `flatMap:`, `takeWhile:`, `dropWhile:`,
/// `partition:` and `sort:` are not in the producer table, and cell mode lowers
/// them as producers at statement position only (`is_list_op_statement`).
/// The position check must therefore keep rejecting a write of theirs in every
/// other position, in a class, a value-type and an actor method, so no
/// construct tuple reaches an operand.
#[test]
fn a_list_op_writing_an_outer_local_is_rejected_outside_statement_position() {
    let ops = [
        "#(1, 2) flatMap: [:i | t := t + 1. #(i)]",
        "#(1, 2) takeWhile: [:i | t := t + 1. i < 2]",
        "#(1, 2) dropWhile: [:i | t := t + 1. i < 2]",
        "#(1, 2) partition: [:i | t := t + 1. i < 2]",
    ];
    for op in ops {
        for shape in [
            format!("x := {op}"),
            format!("^{op}"),
            format!("self foo: ({op})"),
            format!("({op}) size"),
        ] {
            for (kind, source) in [
                ("class", in_class(&format!("t := 0\n{shape}\nt"))),
                ("value", in_value(&format!("t := 0\n{shape}\nt"))),
                ("actor", in_actor(&format!("t := 0\n{shape}\nt"))),
            ] {
                let errors = of_category(
                    &adr0131_diagnostics(&source),
                    DiagnosticCategory::UnthreadedLocalWrite,
                )
                .len();
                assert_eq!(errors, 1, "{kind}: `{shape}` is rejected once");
            }
        }
    }
}

/// BT-6034 (owner-approved contract change): a `sort:` comparator may not assign
/// a captured local, in any context, at any position, however deeply the write
/// is nested. `lists:sort/2` chooses the order and number of comparisons, so the
/// write would depend on an unspecified call order; the error is reported once,
/// at the assignment (`Tier2BlockNoReturnChannel`), with a hint to compute the
/// value outside the sort. These are the shapes that used to be accepted as a
/// producer (the `sort:` entries removed from the position-check tests above).
#[test]
fn a_sort_comparator_assigning_an_outer_local_is_rejected_in_every_context_and_position() {
    let sort = "#(2, 1) sort: [:a :b | t := t + 1. a < b]";
    let nested = "#(2, 1) sort: [:a :b | #(1, 2) do: [:x | t := t + x]. a < b]";
    let returned = "#(2, 1) sort: [:a :b | ^#(1, 2) do: [:x | t := t + x]]";
    for op in [sort, nested, returned] {
        for shape in [
            op.to_string(),
            format!("x := {op}"),
            format!("^{op}"),
            format!("self foo: ({op})"),
            format!("({op}) size"),
            format!("f ifTrue: [{op}]"),
            format!("f ifTrue: [{op}] ifFalse: [{op}]"),
            format!("f ifNil: [{op}]"),
            format!("[{op}] on: Error do: [:e | nil]"),
        ] {
            let body = format!("f := true\nt := 0\n{shape}\nt");
            for (kind, source) in [
                ("class", in_class(&body)),
                ("value", in_value(&body)),
                ("actor", in_actor(&body)),
            ] {
                let diags = adr0131_diagnostics(&source);
                let errors = of_category(&diags, DiagnosticCategory::Tier2BlockNoReturnChannel);
                assert!(
                    !errors.is_empty()
                        && errors
                            .iter()
                            .all(|d| d.message.contains("`sort:`")
                                && d.message.contains("comparator")),
                    "{kind}: `{shape}` must be rejected as a sort comparator write: {diags:?}"
                );
            }
        }
    }
    // The REPL root.
    let diags = adr0131_diagnostics_with(&format!("t := 0\n{sort}"), &["t"]);
    let errors = of_category(&diags, DiagnosticCategory::Tier2BlockNoReturnChannel);
    assert_eq!(errors.len(), 1, "repl: {diags:?}");
    let hint = errors[0].hint.as_deref().unwrap_or_default();
    assert!(hint.contains("outside the sort"), "{hint}");
}

/// BT-6034: a comparator that only reads captured locals, or assigns its own
/// locals, is still accepted; and `sort:` is no longer listed among the
/// constructs that thread assignments.
#[test]
fn a_sort_comparator_that_assigns_no_outer_local_is_accepted() {
    for body in [
        "t := 3\n#(2, 1) sort: [:a :b | a < t]",
        "#(2, 1) sort: [:a :b | d := a - b. d < 0]",
        "#(2, 1) sort: [:a :b | a < b]",
    ] {
        for src in [in_class(body), in_value(body), in_actor(body)] {
            let diags = adr0131_diagnostics(&src);
            assert!(diags.is_empty(), "{src}: {diags:?}");
        }
    }
    let constructs = crate::state_threading_selectors::assignment_threading_constructs();
    assert!(!constructs.collection.contains(&"sort:"), "{constructs:?}");
}
