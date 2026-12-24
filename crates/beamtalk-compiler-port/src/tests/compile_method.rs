// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! `compile_method` / diagnostics-in-method-mode tests: bare method-body acceptance, source preservation, declared-signature reporting, module-name override, multi-class rejection, class-side method replacement, patched-method line annotation, and method-relative diagnostic positions.

use super::*;

const COMPILE_METHOD_CLASS: &str = "Actor subclass: EventStore\n  state: events = #{}\n\n  initialize -> Nil =>\n    self.events := #{}";

#[test]
fn diagnostics_method_mode_accepts_a_bare_method_body() {
    // The System Browser method editor sends a BARE method body. Under
    // the default (expression) grammar the `=>` body separator is not a valid
    // top-level token, so the parser reports a false
    // `Unexpected token: expected expression, found ⇒` — the bug. With
    // `mode: "method"` the body parses with `parse_method` and is clean.
    let body = "decrement => self.value := self.value - 1";

    // Default (expression) grammar: the bug — a false parse error on `=>`.
    let expr_request = Term::from(Map::from([
        (atom("command"), atom("diagnostics")),
        (atom("source"), binary(body)),
    ]));
    let expr_response = handle_request(&expr_request);
    assert_eq!(response_status(&expr_response).as_deref(), Some("ok"));
    assert!(
        !response_diagnostics(&expr_response)
            .expect("diagnostics")
            .elements
            .is_empty(),
        "expression grammar should reject a bare method body (regression guard)"
    );

    // Method grammar: the same body parses clean — no diagnostics.
    let method_request = Term::from(Map::from([
        (atom("command"), atom("diagnostics")),
        (atom("source"), binary(body)),
        (atom("mode"), binary("method")),
    ]));
    let method_response = handle_request(&method_request);
    assert_eq!(response_status(&method_response).as_deref(), Some("ok"));
    assert!(
        response_diagnostics(&method_response)
            .expect("diagnostics")
            .elements
            .is_empty(),
        "method grammar should accept a valid bare method body: {method_response:?}"
    );
}

#[test]
fn diagnostics_method_mode_still_reports_a_broken_body() {
    // The parse-only method path is not a no-op: a genuinely broken body (`:=`
    // with no right-hand side) still produces diagnostics in method mode.
    let request = Term::from(Map::from([
        (atom("command"), atom("diagnostics")),
        (atom("source"), binary("decrement => self.value :=")),
        (atom("mode"), binary("method")),
    ]));
    let response = handle_request(&request);
    assert_eq!(response_status(&response).as_deref(), Some("ok"));
    assert!(
        !response_diagnostics(&response)
            .expect("diagnostics")
            .elements
            .is_empty(),
        "a broken method body should still produce diagnostics: {response:?}"
    );
}

#[test]
fn compile_method_preserves_source_and_compiles() {
    // A `// --- … ---` banner over a `///` doc block over the header. The
    // per-method canonical `method_source` keeps the `///` doc block but drops
    // the leading `//` banner — the banner is inter-method file structure, not
    // part of the method's edit unit, and the byte span excludes it.
    // It is preserved in the file via `merged_class_source` (whole-file unparse).
    let method_source = "// --- Execution CRUD ---\n\n/// Store a new workflow execution.\n/// Raises if the workflowId already exists.\ncreateExecution: execution :: Object -> Object =>\n  execution";
    let request = Term::from(Map::from([
        (atom("command"), atom("compile_method")),
        (atom("class_source"), binary(COMPILE_METHOD_CLASS)),
        (atom("method_source"), binary(method_source)),
        (atom("is_class_method"), atom("false")),
    ]));
    let response = handle_request(&request);
    assert_eq!(
        response_status(&response).as_deref(),
        Some("ok"),
        "resp: {response:?}"
    );
    assert_eq!(
        response_field_str(&response, "selector").as_deref(),
        Some("createExecution:")
    );
    let ms = response_field_str(&response, "method_source").expect("method_source");
    assert!(
        !ms.contains("--- Execution CRUD ---"),
        "leading `//` banner should be dropped from per-method source: {ms}"
    );
    assert!(
        ms.contains("/// Store a new workflow execution."),
        "first doc line lost: {ms}"
    );
    assert!(
        ms.contains("/// Raises if the workflowId already exists."),
        "doc line lost: {ms}"
    );
    assert!(
        response_field_str(&response, "core_erlang").is_some_and(|c| !c.is_empty()),
        "no core erlang emitted"
    );
    // The merged class source (stored for the next patch) is a clean inline
    // class that now contains the new method — no `>>` accumulation.
    let merged = response_field_str(&response, "merged_class_source").expect("merged");
    assert!(
        merged.contains("createExecution:"),
        "merged class missing the new method:\n{merged}"
    );
    assert!(
        merged.contains("Actor subclass: EventStore"),
        "merged class lost its header:\n{merged}"
    );
    assert!(
        !merged.contains(">>"),
        "merged class should be inline, not `>>` extensions:\n{merged}"
    );
}

#[test]
fn compile_method_response_carries_declared_signature() {
    // ADR 0105 Phase 1: the compile_method response must carry the
    // patched method's declared return/param types so the workspace can
    // capture them into the signature-generation store before install.
    let request = Term::from(Map::from([
        (atom("command"), atom("compile_method")),
        (atom("class_source"), binary(COMPILE_METHOD_CLASS)),
        (
            atom("method_source"),
            binary("touch: n :: Integer -> Object =>\n  self"),
        ),
        (atom("is_class_method"), atom("false")),
    ]));
    let response = handle_request(&request);
    assert_eq!(
        response_status(&response).as_deref(),
        Some("ok"),
        "resp: {response:?}"
    );
    assert_eq!(
        response_field_str(&response, "return_type").as_deref(),
        Some("Object")
    );
    assert_eq!(
        response_field_str_list(&response, "param_types").as_deref(),
        Some(&["Integer".to_string()][..])
    );
}

#[test]
fn compile_method_response_reports_dynamic_for_unannotated_signature() {
    // No return/param annotations on the patched method → both fields report
    // the "Dynamic" sentinel (never omitted, so the diff always compares two
    // values).
    let request = Term::from(Map::from([
        (atom("command"), atom("compile_method")),
        (atom("class_source"), binary(COMPILE_METHOD_CLASS)),
        (atom("method_source"), binary("touch: n =>\n  self")),
        (atom("is_class_method"), atom("false")),
    ]));
    let response = handle_request(&request);
    assert_eq!(response_status(&response).as_deref(), Some("ok"));
    assert_eq!(
        response_field_str(&response, "return_type").as_deref(),
        Some("Dynamic")
    );
    assert_eq!(
        response_field_str_list(&response, "param_types").as_deref(),
        Some(&["Dynamic".to_string()][..])
    );
}

#[test]
fn compile_method_honors_module_name_override() {
    // Package-qualified override must flow into the compiled module name
    // (this is what keeps EventStore as bt@exdura@event_store on a patch).
    let request = Term::from(Map::from([
        (atom("command"), atom("compile_method")),
        (atom("class_source"), binary(COMPILE_METHOD_CLASS)),
        (atom("method_source"), binary("touch => self.events")),
        (atom("is_class_method"), atom("false")),
        (atom("module_name"), binary("bt@exdura@event_store")),
    ]));
    let response = handle_request(&request);
    assert_eq!(response_status(&response).as_deref(), Some("ok"));
    assert_eq!(
        response_field_str(&response, "module_name").as_deref(),
        Some("bt@exdura@event_store")
    );
}

#[test]
fn compile_method_rejects_multi_class_source_cleanly() {
    // One-class-per-file (ADR 0040) is enforced by semantic analysis, so a
    // multi-class `class_source` can never load/compile through any path.
    // compile_method must surface that as a clean error (not silently drop a
    // sibling class from the merged source) — the caller then leaves the
    // stored source untouched, so there is no corruption.
    let two = "Actor subclass: Alpha\n  state: a = 1\n\n  va => self.a\n\n\
                   Actor subclass: Beta\n  state: b = 2\n\n  vb => self.b";
    let request = Term::from(Map::from([
        (atom("command"), atom("compile_method")),
        (atom("class_source"), binary(two)),
        (atom("class_name"), binary("Alpha")),
        (atom("method_source"), binary("bumped => self.a + 1")),
        (atom("is_class_method"), atom("false")),
    ]));
    let response = handle_request(&request);
    assert_eq!(response_status(&response).as_deref(), Some("error"));
}

#[test]
fn compile_method_replaces_class_side_method_without_duplicating() {
    // The instance/class side is chosen by which method list the
    // backend merges into (driven by `is_class_method`).
    // A class-side patch must REPLACE the existing class method, never push a
    // duplicate alongside it.
    let class_source = "Actor subclass: Counter\n  state: count = 0\n\n  class create -> Nil =>\n    Counter new\n\n  increment => count := count + 1";
    let request = Term::from(Map::from([
        (atom("command"), atom("compile_method")),
        (atom("class_source"), binary(class_source)),
        (atom("method_source"), binary("create -> Nil =>\n  42")),
        (atom("is_class_method"), atom("true")),
    ]));
    let response = handle_request(&request);
    assert_eq!(
        response_status(&response).as_deref(),
        Some("ok"),
        "resp: {response:?}"
    );
    assert_eq!(
        response_field_str(&response, "selector").as_deref(),
        Some("create")
    );
    let merged = response_field_str(&response, "merged_class_source").expect("merged");
    // Exactly one class-side `create` — replaced in place, not duplicated.
    assert_eq!(
        merged.matches("class create").count(),
        1,
        "class-side method duplicated instead of replaced:\n{merged}"
    );
    assert!(
        merged.contains("42"),
        "class-side method body not updated:\n{merged}"
    );
    // The instance method is untouched.
    assert!(
        merged.contains("increment"),
        "instance method dropped:\n{merged}"
    );
}

#[test]
fn compile_method_annotates_patched_method_at_its_merged_line() {
    // The patched method is parsed standalone, so its raw span
    // indexes into the bare snippet (line 1). Codegen must annotate the
    // method's message sends with the line they occupy in the MERGED class
    // source (the send carries the BEAM stacktrace line), not line 1.
    let request = Term::from(Map::from([
        (atom("command"), atom("compile_method")),
        (atom("class_source"), binary(COMPILE_METHOD_CLASS)),
        (
            atom("method_source"),
            binary("touch => self.events isEmpty"),
        ),
        (atom("is_class_method"), atom("false")),
    ]));
    let response = handle_request(&request);
    assert_eq!(
        response_status(&response).as_deref(),
        Some("ok"),
        "resp: {response:?}"
    );
    let merged = response_field_str(&response, "merged_class_source").expect("merged");
    let touch_line = merged
        .lines()
        .position(|l| l.contains("touch"))
        .map(|i| i + 1)
        .expect("touch present in merged source");
    assert!(
        touch_line > 1,
        "expected the patched method below line 1 in the merged source:\n{merged}"
    );
    let core = response_field_str(&response, "core_erlang").expect("core erlang");
    // Bare line annotation (no source_path in this request): `-| [<line>]`.
    assert!(
        core.contains(&format!(" -| [{touch_line}]")),
        "patched method not annotated at its merged line {touch_line}:\n{core}"
    );
}

#[test]
fn compile_method_class_context_diagnostic_resolves_against_merged_source() {
    // A post-merge semantic diagnostic whose span lands in the
    // CLASS (not the patched method body) must resolve against the merged
    // class source, not the short `method_source`. The one-class-per-file
    // error points at the second class declaration, several lines into the
    // merged source; the buggy path rendered it against the 1-line method
    // body and clamped it to line 1.
    let two = "Actor subclass: Alpha\n  state: a = 1\n\n  va => self.a\n\n\
                   Actor subclass: Beta\n  state: b = 2\n\n  vb => self.b";
    let request = Term::from(Map::from([
        (atom("command"), atom("compile_method")),
        (atom("class_source"), binary(two)),
        (atom("class_name"), binary("Alpha")),
        (atom("method_source"), binary("bumped => self.a + 1")),
        (atom("is_class_method"), atom("false")),
    ]));
    let response = handle_request(&request);
    assert_eq!(response_status(&response).as_deref(), Some("error"));
    let list = response_diagnostics(&response).expect("diagnostics");
    let line = list.elements.iter().find_map(|d| {
        if let Term::Map(m) = d
            && let Some(Term::FixInteger(i)) = map_get(m, "line")
        {
            return Some(i.value);
        }
        None
    });
    // The second class declaration sits several lines into the merged source
    // (`Beta` is below all of `Alpha` plus the patched method), so a correctly
    // resolved span lands well past the 1-line method body. The buggy path
    // clamped this class-context span into the method body (line 1); requiring
    // it to be clearly past the method body — without hardcoding the exact line,
    // which depends on the unparser's blank-line output — guards the regression.
    assert!(
        line.is_some_and(|l| l >= 5),
        "class-context diagnostic clamped into the method body instead of \
             resolving against the merged source: {response:?}"
    );
}

#[test]
fn compile_method_body_diagnostic_is_method_relative() {
    // A semantic error INSIDE the patched method body must report a
    // line relative to the method snippet the user is editing — not its absolute
    // line in the merged class. `probe` is appended below the multi-line
    // `initialize` method, so its absolute merged line is well past 2; the
    // undefined-variable error on the method's second line must still report
    // line 2 (`beamtalk_repl_compiler:format_diagnostic_text/1` renders it as
    // "Line 2: ...", matching the method editor's view).
    let request = Term::from(Map::from([
        (atom("command"), atom("compile_method")),
        (atom("class_source"), binary(COMPILE_METHOD_CLASS)),
        (
            atom("method_source"),
            binary("probe =>\n    undefinedLocal\n    self.events"),
        ),
        (atom("is_class_method"), atom("false")),
    ]));
    let response = handle_request(&request);
    assert_eq!(
        response_status(&response).as_deref(),
        Some("error"),
        "resp: {response:?}"
    );
    let list = response_diagnostics(&response).expect("diagnostics");
    let (msg, line) = list
        .elements
        .iter()
        .find_map(|d| {
            if let Term::Map(m) = d {
                let msg = match map_get(m, "message") {
                    Some(Term::Binary(b)) => String::from_utf8_lossy(&b.bytes).into_owned(),
                    _ => return None,
                };
                let line = match map_get(m, "line") {
                    Some(Term::FixInteger(i)) => i.value,
                    _ => return None,
                };
                Some((msg, line))
            } else {
                None
            }
        })
        .expect("a structured diagnostic with message + line");
    assert!(
        msg.contains("undefinedLocal"),
        "expected the undefined-variable diagnostic, got: {msg}"
    );
    // Method-relative: the error is on the method's second line. The absolute
    // line in the merged class is larger (the method is appended below
    // `initialize`); reporting 2 proves the span was rebased into method space.
    assert_eq!(
        line, 2,
        "method-body diagnostic not reported method-relative: {response:?}"
    );
}

#[test]
fn compile_method_records_source_with_operand_parens_as_written() {
    // BT-4059: the recorded method source goes to the `ChangeLog` and is
    // written back on flush, so it keeps the operand parentheses the user
    // wrote (readability parens included), exactly as reflected
    // `methodSource`, emitted by codegen, does.
    for (method_source, expected) in [
        (
            "bumped => (self) printString",
            "bumped => (self) printString",
        ),
        ("scaled: a => a * ((a) + 1)", "scaled: a => a * ((a) + 1)"),
        ("summed: a => (a * 2) + 1", "summed: a => (a * 2) + 1"),
    ] {
        let request = Term::from(Map::from([
            (atom("command"), atom("compile_method")),
            (atom("class_source"), binary(COMPILE_METHOD_CLASS)),
            (atom("method_source"), binary(method_source)),
            (atom("is_class_method"), atom("false")),
        ]));
        let response = handle_request(&request);
        assert_eq!(
            response_status(&response).as_deref(),
            Some("ok"),
            "resp: {response:?}"
        );
        let ms = response_field_str(&response, "method_source").expect("method_source");
        assert_eq!(ms.trim(), expected, "{method_source}");
    }
}

#[test]
fn compile_method_rejects_non_method_source() {
    let request = Term::from(Map::from([
        (atom("command"), atom("compile_method")),
        (atom("class_source"), binary(COMPILE_METHOD_CLASS)),
        (atom("method_source"), binary("1 + 1")),
        (atom("is_class_method"), atom("false")),
    ]));
    let response = handle_request(&request);
    assert_eq!(response_status(&response).as_deref(), Some("error"));
}

/// BT-5421: a full definition whose header says `class` is class-side. Asked
/// to compile it onto the instance side, the port used to drop the modifier
/// and install an instance method, leaving the class-side method unchanged.
/// It now refuses; on the class side it compiles.
#[test]
fn compile_method_refuses_class_header_on_instance_side() {
    let source = "class motto -> String => \"after\"";
    let request = |is_class: &str| {
        Term::from(Map::from([
            (atom("command"), atom("compile_method")),
            (atom("class_source"), binary(COMPILE_METHOD_CLASS)),
            (atom("method_source"), binary(source)),
            (atom("is_class_method"), atom(is_class)),
        ]))
    };

    let refused = handle_request(&request("false"));
    assert_eq!(
        response_status(&refused).as_deref(),
        Some("error"),
        "a `class` header must not compile onto the instance side: {refused:?}"
    );

    let accepted = handle_request(&request("true"));
    assert_eq!(
        response_status(&accepted).as_deref(),
        Some("ok"),
        "resp: {accepted:?}"
    );
    let merged = response_field_str(&accepted, "merged_class_source").expect("merged");
    assert!(
        merged.contains("class motto"),
        "the method should land on the class side:\n{merged}"
    );
}

/// The message of the first diagnostic in an error response, `None` for `ok`.
fn first_diagnostic(request: Map) -> Option<String> {
    let response = handle_request(&Term::from(request));
    if response_status(&response).as_deref() == Some("ok") {
        return None;
    }
    let first = response_diagnostics(&response)
        .and_then(|list| list.elements.first())
        .unwrap_or_else(|| panic!("error without diagnostics: {response:?}"));
    match first {
        Term::Map(map) => map_get(map, "message").and_then(term_to_string),
        other => term_to_string(other),
    }
}

/// BT-6839: a live patch reports what the whole-file compile reports for the
/// same method text. Every body here used to reach codegen (a raw
/// `core_parse_error`) or panic on the merged source's re-parse.
#[test]
fn compile_method_reports_the_whole_file_diagnostic_for_a_misused_expect() {
    for method in [
        "probe => @expect type nil",
        "probe => @expect type",
        "probe => @expect nil",
        "probe => @expect type \"why\" nil",
        "probe =>\n    @expect type nil",
        "probe =>\n    @expect type, dnu self foo",
        "probe =>\n    x := @expect type\n    x",
        "probe => 1 + @expect type",
        "probe => ^@expect type",
        "probe =>\n    (@expect type) nil",
        "probe =>\n    [@expect type nil] value",
        "probe =>\n    self foo: @expect type",
    ] {
        let whole_file = first_diagnostic(Map::from([
            (atom("command"), atom("compile")),
            (
                atom("source"),
                binary(&format!("Object subclass: Probe\n  {method}\n")),
            ),
        ]));
        let live = first_diagnostic(Map::from([
            (atom("command"), atom("compile_method")),
            (atom("class_source"), binary("Object subclass: Probe\n")),
            (atom("method_source"), binary(method)),
            (atom("is_class_method"), atom("false")),
        ]));
        assert!(whole_file.is_some(), "{method:?} must be rejected");
        assert_eq!(live, whole_file, "{method:?}");
    }
}

#[test]
fn compile_method_accepts_a_bare_body_that_opens_with_expect() {
    let request = Term::from(Map::from([
        (atom("command"), atom("compile_method")),
        (atom("class_source"), binary(COMPILE_METHOD_CLASS)),
        (atom("method_source"), binary("@expect dnu\n  self missing")),
        (atom("selector"), binary("probe")),
        (atom("is_class_method"), atom("false")),
    ]));
    let response = handle_request(&request);
    assert_eq!(
        response_status(&response).as_deref(),
        Some("ok"),
        "{response:?}"
    );
}

#[test]
fn compile_method_records_the_side_the_caller_named() {
    // The recorded `method_source` is what a flush writes, so it says `class`
    // for a class-side save whether or not the submitted text did.
    for source in ["3", "make => 3", "class make => 3"] {
        let request = Term::from(Map::from([
            (atom("command"), atom("compile_method")),
            (atom("class_source"), binary(COMPILE_METHOD_CLASS)),
            (atom("method_source"), binary(source)),
            (atom("selector"), binary("make")),
            (atom("is_class_method"), atom("true")),
        ]));
        let response = handle_request(&request);
        assert_eq!(
            response_status(&response).as_deref(),
            Some("ok"),
            "resp: {response:?}"
        );
        assert_eq!(
            response_field_str(&response, "method_source").as_deref(),
            Some("class make => 3"),
            "submitted as {source:?}"
        );
    }
}

/// The recorded text and the merged class for `method_source` as a new text of `one`.
fn compile_one(standing: &str, method_source: &str, whole: Option<&str>) -> (String, String) {
    let class = format!("Object subclass: Doc\n\n{standing}\n\n  /// Two.\n  two => 2\n");
    let mut request = Map::from([
        (atom("command"), atom("compile_method")),
        (atom("class_source"), binary(&class)),
        (atom("method_source"), binary(method_source)),
        (atom("selector"), binary("one")),
        (atom("is_class_method"), atom("false")),
    ]);
    if let Some(whole) = whole {
        request.map.insert(atom("whole_method"), atom(whole));
    }
    let response = handle_request(&Term::from(request));
    assert_eq!(
        response_status(&response).as_deref(),
        Some("ok"),
        "{response:?}"
    );
    (
        response_field_str(&response, "method_source").unwrap(),
        response_field_str(&response, "merged_class_source").unwrap(),
    )
}

#[test]
fn compile_method_keeps_what_the_new_text_does_not_mention() {
    let standing = "  /// One.\n  @expect unused\n  sealed one -> Integer => 1";
    for (new, whole, recorded) in [
        ("one => 3", None, "/// One.\n@expect unused\none => 3"),
        (
            "one => 3",
            Some("false"),
            "/// One.\n@expect unused\none => 3",
        ),
        ("one => 3", Some("true"), "one => 3"),
        (
            "/// New.\none => 3",
            None,
            "/// New.\n@expect unused\none => 3",
        ),
        (
            "@expect dnu\none => 3",
            None,
            "/// One.\n@expect dnu\none => 3",
        ),
        // A bare body has no header to leave a type or a modifier out of.
        (
            "3",
            None,
            "/// One.\n@expect unused\nsealed one -> Integer => 3",
        ),
        (
            "/// New.\n3",
            None,
            "/// New.\n@expect unused\nsealed one -> Integer => 3",
        ),
    ] {
        let (source, merged) = compile_one(standing, new, whole);
        assert_eq!(source, recorded, "{new:?} {whole:?}");
        let indented = recorded.replace('\n', "\n  ");
        assert!(
            merged.contains(&format!("Doc\n\n  {indented}\n\n  /// Two.\n  two => 2")),
            "{new:?} {whole:?}:\n{merged}"
        );
    }
}

#[test]
fn complete_method_source_keeps_what_the_new_text_does_not_mention() {
    let complete = |source: &str, whole: &str| {
        let response = handle_request(&Term::from(Map::from([
            (atom("command"), atom("complete_method_source")),
            (atom("source"), binary(source)),
            (atom("selector"), binary("one")),
            (atom("standing"), binary("/// One.\none -> Integer => 1")),
            (atom("whole_method"), atom(whole)),
        ])));
        response_field_str(&response, "source").unwrap_or_else(|| panic!("{response:?}"))
    };
    assert_eq!(complete("one => 3", "false"), "/// One.\none => 3");
    assert_eq!(complete("one => 3", "true"), "one => 3");
    assert_eq!(complete("3", "false"), "/// One.\none -> Integer => 3");
    // Text that is complete stays byte for byte as written.
    assert_eq!(
        complete("/// New.\none =>  3", "false"),
        "/// New.\none =>  3"
    );
}
