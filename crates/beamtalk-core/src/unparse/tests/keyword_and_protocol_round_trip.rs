// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Keyword-message block-argument formatting, 3+/4-keyword
//! always-break rules, protocol definition round-trips,
//! and type-alias round-trips (ADR 0108 Phase 1).

use super::common::*;

// --- Keyword message formatting with block arguments ---

#[test]
fn keyword_single_stmt_block_stays_inline() {
    // Single-statement block: keyword stays on the same line as receiver.
    let source = "Object subclass: A\n  m => x ifTrue: [^42]\n";
    let module = parse_source(source);
    let out = unparse_module(&module);
    assert!(
        out.contains("x ifTrue: [^42]"),
        "single-stmt block should stay inline: {out}"
    );
}

#[test]
fn keyword_multi_stmt_block_breaks_keywords() {
    // Multi-statement block: all keywords break to their own indented lines.
    let source = "Object subclass: A\n  m =>\n    flag\n      ifTrue: [\n        a showCr: \"x\"\n        b showCr: \"y\"\n      ]\n      ifFalse: [nil]\n";
    let module = parse_source(source);
    let out = unparse_module(&module);
    assert!(
        out.contains("flag\n      ifTrue: ["),
        "receiver should be on its own line before ifTrue: {out}"
    );
    assert!(
        out.contains("      ifFalse: [nil]"),
        "ifFalse: should be on its own indented line: {out}"
    );
}

#[test]
fn keyword_multi_stmt_block_idempotent() {
    assert_idempotent(
        "Object subclass: A\n  m =>\n    flag\n      ifTrue: [\n        self showCr: \"yes\"\n        self showCr: \"done\"\n      ]\n      ifFalse: [nil]\n",
    );
}

#[test]
fn keyword_single_keyword_multi_stmt_hugs() {
    // Single keyword whose only argument is a block: it always hugs the
    // receiver, even when the block holds several statements.
    let source = "Object subclass: A\n  m =>\n    coll\n      do: [\n        self showCr: \"a\"\n        self showCr: \"b\"\n      ]\n";
    let module = parse_source(source);
    let out = unparse_module(&module);
    assert!(
        out.contains("    coll do: [\n      self showCr: \"a\"\n      self showCr: \"b\"\n    ]"),
        "a lone block argument should hug the receiver: {out}"
    );
}

// --- 3+ keyword always-break, block body multiline, no ]] stacking ---

#[test]
fn three_keywords_break_one_per_line_when_they_do_not_fit() {
    // 3 keyword parts that do not fit at their column: one keyword per line.
    let source = "Object subclass: A\n  m => CandidateFilter filterEligible: candidatesFromTheTracker config: self.configuration running: self.runningEntries\n";
    let module = parse_source(source);
    let out = unparse_module(&module);
    assert!(
        out.contains("CandidateFilter\n"),
        "receiver must be on its own line when 3+ keywords do not fit: {out}"
    );
    assert!(
        out.contains("      filterEligible:"),
        "first keyword must be indented: {out}"
    );
    assert!(
        out.contains("      config:"),
        "second keyword must be indented: {out}"
    );
    assert!(
        out.contains("      running:"),
        "third keyword must be indented: {out}"
    );
}

#[test]
fn three_keywords_stay_on_one_line_when_they_fit() {
    let source = "Object subclass: A\n\n  m => CandidateFilter filterEligible: c config: self.config running: run\n";
    assert_identity(source);
}

#[test]
fn three_keywords_always_break_idempotent() {
    let source = "Object subclass: A\n  m =>\n    CandidateFilter\n      filterEligible: c\n      config: self.config\n      running: self.running\n";
    assert_idempotent(source);
}

#[test]
fn four_keywords_always_break() {
    // 4 keyword parts — real symphony pattern (orchestrator.bt:96).
    let source = "Object subclass: A\n  m => CandidateFilter terminatedEntries: self.running stateMap: stateMap activeStates: self.config trackerActiveStates terminalStates: self.config trackerTerminalStates\n";
    let module = parse_source(source);
    let out = unparse_module(&module);
    // No line should exceed 120 chars (measured by raw byte length).
    for line in out.lines() {
        assert!(
            line.len() <= 120,
            "line exceeds 120 chars after formatting: {line:?}"
        );
    }
    assert!(
        out.contains("      terminatedEntries:"),
        "first keyword must break: {out}"
    );
    assert!(
        out.contains("      terminalStates:"),
        "last keyword must break: {out}"
    );
}

#[test]
fn two_keywords_short_stays_inline() {
    // 2 keyword parts that are short → stays inline (no change to current behaviour).
    let source = "Object subclass: A\n  m => dict at: #key ifAbsent: [nil]\n";
    let module = parse_source(source);
    let out = unparse_module(&module);
    assert!(
        out.contains("dict at: #key ifAbsent: [nil]"),
        "short 2-keyword message should stay inline: {out}"
    );
}

#[test]
fn block_with_multiline_body_breaks_outer_close() {
    // Block whose body renders multiline (keyword send with multiline block args)
    // must use always-break form so `]` gets its own line (no `]]` stacking).
    let source = "Object subclass: A\n  m =>\n    resp\n      andThen: [:r |\n        r ok\n          ifTrue: [\n            x := r body\n            Result ok: x\n          ]\n          ifFalse: [Result error: #http_error]\n      ]\n";
    let module = parse_source(source);
    let out = unparse_module(&module);
    // `]]` must not appear — every `]` must be on its own line.
    assert!(!out.contains("]]"), "no `]]` stacking allowed: {out}");
    assert_idempotent(source);
}

#[test]
fn block_with_single_short_keyword_stays_inline() {
    // Single-statement block whose body is a short 1-keyword send must stay inline.
    let source = "Object subclass: A\n  m => flag ifTrue: [self showCr: \"yes\"]\n";
    let module = parse_source(source);
    let out = unparse_module(&module);
    assert!(
        out.contains("ifTrue: [self showCr: \"yes\"]"),
        "short single-keyword block body should stay inline: {out}"
    );
}

// --- Class-side method with 3+ keyword body (non-idempotency regression) ---

#[test]
fn class_side_four_keyword_body_idempotent() {
    // Actor subclass with a `class` method whose body is a 4-keyword send followed
    // by an instance method.  The formatter must not merge the broken keyword lines
    // with the next method's selector on the second pass.
    let source = concat!(
        "Actor subclass: Subprocess\n",
        "\n",
        "  class open: command args: args env: env dir: dir -> Result =>\n",
        "    (Erlang beamtalk_subprocess)\n",
        "      open: command\n",
        "      args: args\n",
        "      env: env\n",
        "      dir: dir\n",
        "\n",
        "  writeLine: data -> Nil =>\n",
        "    (Erlang beamtalk_subprocess) writeLine: self data: data\n",
    );
    assert_idempotent(source);
}

#[test]
fn class_side_four_keyword_body_identity() {
    // Same source must be already in canonical form (no change on first pass).
    let source = concat!(
        "Actor subclass: Subprocess\n",
        "\n",
        "  class open: command args: args env: env dir: dir -> Result =>\n",
        "    (Erlang beamtalk_subprocess) open: command args: args env: env dir: dir\n",
        "\n",
        "  writeLine: data -> Nil =>\n",
        "    (Erlang beamtalk_subprocess) writeLine: self data: data\n",
    );
    assert_identity(source);
}

// --- Protocol round-trip ---

#[test]
fn protocol_class_method_doc_comment_round_trip() {
    // `class` prefix must appear on the signature line, after doc comments.
    let source = concat!(
        "Protocol define: Parseable\n",
        "  /// Reconstruct from string.\n",
        "  class fromString: aString :: String -> Self\n",
    );
    assert_identity(source);
}

#[test]
fn protocol_class_method_no_doc_comment_round_trip() {
    let source = concat!("Protocol define: Creatable\n", "  class create -> Self\n",);
    assert_identity(source);
}

#[test]
fn bare_primitive_round_trips_without_selector_string() {
    // A bare `@primitive` (selector inferred from the method) must
    // not be rewritten with an explicit selector string by the formatter.
    let source = concat!("Object subclass: Foo\n", "  size => @primitive\n");
    let formatted = format_source(source).expect("format_source must succeed");
    assert!(
        formatted.contains("@primitive\n"),
        "expected bare @primitive, got:\n{formatted}"
    );
    assert!(
        !formatted.contains("@primitive \""),
        "bare @primitive should not gain a selector string:\n{formatted}"
    );
    assert_idempotent(source);
}

#[test]
fn explicit_primitive_selector_string_preserved() {
    // An explicit selector string (genuine rename) is preserved.
    let source = concat!(
        "Object subclass: Foo\n",
        "  signal => @primitive \"classSignal\"\n"
    );
    let formatted = format_source(source).expect("format_source must succeed");
    assert!(
        formatted.contains("@primitive \"classSignal\""),
        "explicit selector string should be preserved, got:\n{formatted}"
    );
}

#[test]
fn protocol_instance_method_doc_comment_round_trip() {
    let source = concat!(
        "Protocol define: Displayable\n",
        "  /// Convert to display string.\n",
        "  asString -> String\n",
    );
    assert_identity(source);
}

// --- Regression: leading `//` comments on protocol
// method signatures must survive a `beamtalk fmt` round-trip. ---

#[test]
fn protocol_instance_method_leading_comment_round_trip() {
    // An ordinary leading `//` comment (no doc
    // comment) directly above an instance-side signature must survive:
    // `unparse_protocol_method_signature` must call
    // `unparse_comment_attachment_leading`.
    let source = concat!(
        "Protocol define: Displayable\n",
        "  // A leading comment.\n",
        "  asString -> String\n",
    );
    assert_identity(source);
}

#[test]
fn protocol_instance_method_leading_comment_and_doc_comment_round_trip() {
    // Leading comments and doc comments must both render, in the right
    // order (leading comment first, then doc comment, then signature) —
    // matching every other declaration kind.
    let source = concat!(
        "Protocol define: Displayable\n",
        "  // A leading comment.\n",
        "  /// Convert to display string.\n",
        "  asString -> String\n",
    );
    assert_identity(source);
}

#[test]
fn protocol_class_method_leading_comment_round_trip() {
    let source = concat!(
        "Protocol define: Creatable\n",
        "  // A leading comment.\n",
        "  class create -> Self\n",
    );
    assert_identity(source);
}

#[test]
fn protocol_class_method_leading_comment_and_doc_comment_round_trip() {
    // Verifies interaction with the existing doc-comment-before-`class`-
    // keyword handling: leading comment, then doc comment, then `class`
    // on the signature line.
    let source = concat!(
        "Protocol define: Parseable\n",
        "  // A leading comment.\n",
        "  /// Reconstruct from string.\n",
        "  class fromString: aString :: String -> Self\n",
    );
    assert_identity(source);
}

#[test]
fn protocol_trailing_comment_round_trip() {
    // A trailing end-of-line comment on the `Protocol define:`
    // declaration line must round-trip losslessly, mirroring the
    // identical handling for `type` declarations below.
    let source = concat!(
        "Protocol define: Sortable  // comment\n",
        "  sortKey -> Object\n",
    );
    assert_identity(source);
}

// --- Regression: blank lines between protocol method
// signatures must survive a `beamtalk fmt` round-trip, without being
// force-inserted when absent (mirrors the top-level
// declarations handling). ---

#[test]
fn protocol_blank_line_between_instance_signatures_round_trip() {
    let source = concat!(
        "Protocol define: Displayable\n",
        "  asString -> String\n",
        "\n",
        "  displayString -> String\n",
    );
    assert_identity(source);
}

#[test]
fn protocol_no_blank_line_between_instance_signatures_not_inserted() {
    let source = concat!(
        "Protocol define: Displayable\n",
        "  asString -> String\n",
        "  displayString -> String\n",
    );
    assert_identity(source);
}

#[test]
fn protocol_blank_line_between_class_signatures_round_trip() {
    let source = concat!(
        "Protocol define: Creatable\n",
        "  class create -> Self\n",
        "\n",
        "  class createEmpty -> Self\n",
    );
    assert_identity(source);
}

#[test]
fn protocol_blank_line_at_instance_class_boundary_round_trip() {
    // Mix: a blank line between the last instance signature and the
    // first class signature must also be preserved.
    let source = concat!(
        "Protocol define: Creatable\n",
        "  asString -> String\n",
        "\n",
        "  class create -> Self\n",
    );
    assert_identity(source);
}

#[test]
fn protocol_no_blank_line_at_instance_class_boundary_not_inserted() {
    let source = concat!(
        "Protocol define: Creatable\n",
        "  asString -> String\n",
        "  class create -> Self\n",
    );
    assert_identity(source);
}

#[test]
fn protocol_blank_line_before_first_signature_not_preserved() {
    // A blank line between the header and the very first signature is
    // dropped, same as pre-existing behaviour for top-level
    // declarations — only inter-signature gaps are
    // preserved.
    let source = concat!(
        "Protocol define: Displayable\n",
        "\n",
        "  asString -> String\n",
    );
    let formatted = format_source(source).expect("format_source must succeed");
    assert_eq!(
        formatted,
        "Protocol define: Displayable\n  asString -> String\n"
    );
}

#[test]
fn protocol_blank_line_with_leading_comment_round_trip() {
    // A blank line before a signature that
    // also has a leading `//` comment must place the blank line before
    // the comment, not between the comment and the signature.
    let source = concat!(
        "Protocol define: Displayable\n",
        "  asString -> String\n",
        "\n",
        "  // Convert to display string.\n",
        "  displayString -> String\n",
    );
    assert_identity(source);
}

// --- Type alias round-trip (ADR 0108, Phase 1) ---

#[test]
fn type_alias_simple_round_trip() {
    let source = "type Port = Integer\n";
    assert_identity(source);
}

#[test]
fn type_alias_singleton_union_round_trip() {
    let source = "type RestartStrategy = #temporary | #transient | #permanent\n";
    assert_identity(source);
}

#[test]
fn type_alias_doc_comment_round_trip() {
    let source = concat!(
        "/// How a supervised child restarts after exit.\n",
        "type RestartStrategy = #temporary | #transient | #permanent\n",
    );
    assert_identity(source);
}

#[test]
fn type_alias_generic_round_trip() {
    let source = "type IntList = List(Integer)\n";
    assert_identity(source);
}

#[test]
fn type_alias_difference_round_trip() {
    let source = "type PublicTag = Symbol \\ (#reserved | #internal)\n";
    assert_identity(source);
}

#[test]
fn internal_type_alias_round_trip() {
    // ADR 0071, ADR 0108 Phase 5.
    let source = "internal type ParserState = Integer | String\n";
    assert_identity(source);
}

#[test]
fn type_alias_trailing_comment_round_trip() {
    // A trailing end-of-line comment on the declaration line
    // must round-trip losslessly instead of being dropped.
    let source = "type Port = Integer  // comment\n";
    assert_identity(source);
}

#[test]
fn parametric_type_alias_round_trip() {
    // ADR 0164 §1.
    let source = concat!(
        "/// A value that may be missing.\n",
        "type Option(T) = T | Nil\n",
        "\n",
        "internal type Table(K, V) = Dictionary(K, V)  // comment\n",
    );
    assert_identity(source);
}

#[test]
fn parametric_type_alias_normalises_parameter_spacing() {
    // `beamtalk fmt` writes the parameter list the way it writes a class's.
    let source = "type Reducer( A ,X ) = Block(A, X, A)\n";
    assert_eq!(
        format_source(source).expect("formats"),
        "type Reducer(A, X) = Block(A, X, A)\n"
    );
}

#[test]
fn parametric_type_alias_wrapped_union_round_trip() {
    let source = concat!(
        "type Wide(Element) =\n",
        "  | Element\n",
        "  | List(Element)\n",
        "  | Dictionary(String, Element)\n",
        "  | Set(Element)\n",
        "  | Array(Element)\n",
        "  | Nil\n",
    );
    assert_identity(source);
}

/// Builds an actor method with `depth` nested single-statement `ifTrue:`
/// blocks and `^x` innermost.
fn nested_if_true_source(depth: usize) -> String {
    let mut body = String::from("^x");
    for _ in 0..depth {
        body = format!("x ifTrue: [{body}]");
    }
    format!("Actor subclass: A\n  state: x = 0\n  m => {body}\n")
}

/// BT-4531: unparsing nested keyword-block arguments must do work linear in
/// the depth. Each block argument used to be unparsed for the multi-line
/// checks and again for output, so the call count grew about 3x per level
/// (~280k `unparse_expression` calls at d=12).
/// Counting `unparse_expression` calls makes this deterministic, not timed.
#[test]
fn nested_keyword_blocks_unparse_linear_in_depth() {
    let calls_for = |depth: usize| {
        let module = parse_source(&nested_if_true_source(depth));
        UNPARSE_EXPRESSION_CALLS.with(|n| n.set(0));
        let out = unparse_module(&module);
        let calls = UNPARSE_EXPRESSION_CALLS.with(std::cell::Cell::get);
        (out, calls)
    };
    // Every level adds the same expressions (`x ifTrue: [...]`, `x`, the
    // block), each unparsed once, so the per-level cost is constant. Checked at small depths first so a
    // regression fails here instead of running for minutes at d=20.
    let (_, base_calls) = calls_for(0);
    let (_, six_deep_calls) = calls_for(6);
    let (_, twelve_deep_calls) = calls_for(12);
    assert_eq!(
        twelve_deep_calls - six_deep_calls,
        six_deep_calls - base_calls,
        "unparse_expression calls must grow linearly with nesting depth \
         (d=0: {base_calls}, d=6: {six_deep_calls}, d=12: {twelve_deep_calls})"
    );
    let per_level = (six_deep_calls - base_calls) / 6;
    assert!(
        per_level <= 10,
        "{per_level} unparse_expression calls per level"
    );
    let (out_20, twenty_deep_calls) = calls_for(20);
    assert_eq!(twenty_deep_calls, base_calls + 20 * per_level);
    // The output is canonical and re-parses to the same text.
    assert_eq!(unparse_module(&parse_source(&out_20)), out_20);
}

// ADR 0160 section 9 (BT-6206): the method-level `@unchecked(param)` marker
// prints back where it was written, between the return type and `=>`.
#[test]
fn unchecked_marker_round_trips() {
    let source = "Object subclass: Flag\n  \
                  and: aBlock :: Block -> Boolean @unchecked(aBlock) =>\n    aBlock value\n\n  \
                  + other :: Number -> Number @unchecked(other) => @primitive\n\n  \
                  at: i put: v -> Object @unchecked(i) @unchecked(v) => v\n";
    let printed =
        crate::unparse::unparse_module(&crate::test_helpers::test_support::parse_ok(source));
    for marker in [
        "Boolean @unchecked(aBlock) =>",
        "Number @unchecked(other) => @primitive",
        "Object @unchecked(i) @unchecked(v) => v",
    ] {
        assert!(printed.contains(marker), "{marker:?} lost in:\n{printed}");
    }
    let reparsed =
        crate::unparse::unparse_module(&crate::test_helpers::test_support::parse_ok(&printed));
    assert_eq!(printed, reparsed, "unparse is idempotent over the marker");
}
