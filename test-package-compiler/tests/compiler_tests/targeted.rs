// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Targeted codegen assertions that replace whole-file Core Erlang snapshots
//! (BT-6050).
//!
//! A whole-module snapshot is 20-170 KB of Core Erlang, almost all of it
//! runtime boilerplate that every module shares, so nobody can review its
//! diff and an unrelated codegen change rewrites dozens of them. A case that
//! has been converted is listed in [`check`]: it asserts the one function or
//! clause whose shape the case exists to pin, and the existing
//! `test_<case>_compiles` test still proves the whole module goes through
//! `erlc`. Whole-output regression is `just core-diff`'s job
//! (`docs/development/testing-strategy.md` § Corpus `.core` diff harness).
//!
//! A converted case must not keep its `_codegen.snap`: [`super::test_codegen_snapshot`]
//! fails if one is left behind.

use super::{generate_from_source, snapshot_function};
use std::fmt::Write as _;

/// A generated Core Erlang module, viewed as top-level functions and (for
/// actors) `dispatch/4` clauses.
pub struct Core<'a> {
    text: &'a str,
}

impl<'a> Core<'a> {
    pub fn new(text: &'a str) -> Self {
        Self { text }
    }

    /// Is `line` the first line of a top-level definition (`'name'/N = ...`)
    /// or the module's closing `end`?
    fn is_boundary(line: &str) -> bool {
        line == "end"
            || (line.starts_with('\'')
                && line
                    .split_once(" = ")
                    .is_some_and(|(head, _)| head.contains("'/")))
    }

    /// Names of every top-level function, for failure messages.
    fn function_heads(&self) -> Vec<&'a str> {
        self.text
            .lines()
            .filter(|l| Self::is_boundary(l) && *l != "end")
            .filter_map(|l| l.split_once(" = ").map(|(h, _)| h))
            .collect()
    }

    /// The full text of top-level function `head` (e.g. `"'bar'/1"`), from its
    /// `'name'/N = ` line up to the next top-level definition.
    pub fn function(&self, head: &str) -> &'a str {
        let prefix = format!("{head} = ");
        let mut start = None;
        let mut offset = 0;
        for line in self.text.split_inclusive('\n') {
            let bare = line.trim_end_matches('\n');
            match start {
                None if bare.starts_with(&prefix) => start = Some(offset),
                Some(s) if Self::is_boundary(bare) => return &self.text[s..offset],
                _ => {}
            }
            offset += line.len();
        }
        match start {
            Some(s) => &self.text[s..],
            None => panic!(
                "no function {head} in generated module; functions: {:?}",
                self.function_heads()
            ),
        }
    }

    /// The function of the actor method `selector`, which its clause of
    /// `dispatch/4` calls.
    pub fn actor_method(&self, selector: &str) -> &'a str {
        let prefix = format!("'__method_{selector}'/");
        let head = self
            .function_heads()
            .into_iter()
            .find(|head| head.starts_with(&prefix))
            .unwrap_or_else(|| panic!("no function for the actor method '{selector}'"));
        self.function(head).trim_end()
    }
}

/// Fails unless `haystack` contains `needle`; `what` names the behaviour.
#[track_caller]
fn assert_has(haystack: &str, needle: &str, what: &str) {
    assert!(
        haystack.contains(needle),
        "{what}: expected `{needle}` in:\n{haystack}"
    );
}

/// Fails if `haystack` contains `needle`; `what` names the behaviour.
#[track_caller]
fn assert_lacks(haystack: &str, needle: &str, what: &str) {
    assert!(
        !haystack.contains(needle),
        "{what}: did not expect `{needle}` in:\n{haystack}"
    );
}

/// Asserts that `needles` occur in `haystack` in the given order.
#[track_caller]
fn assert_in_order(haystack: &str, needles: &[&str], what: &str) {
    let mut from = 0;
    for needle in needles {
        match haystack[from..].find(needle) {
            Some(i) => from += i + needle.len(),
            None => panic!("{what}: `{needle}` missing or out of order in:\n{haystack}"),
        }
    }
}

/// Drops the `@N` counter suffix from generated variable names, so two
/// lowerings can be compared for shape.
fn without_var_counters(text: &str) -> String {
    let mut out = String::with_capacity(text.len());
    let mut chars = text.chars().peekable();
    while let Some(c) = chars.next() {
        if c == '@' && chars.peek().is_some_and(char::is_ascii_digit) {
            while chars.peek().is_some_and(char::is_ascii_digit) {
                chars.next();
            }
        } else {
            out.push(c);
        }
    }
    out
}

/// A function's body: everything after its `name/N = fun (...) ->` line.
fn body(function: &str) -> &str {
    function.split_once('\n').map_or("", |(_, rest)| rest)
}

/// Names bound by `let X = ` in `text`, in order.
fn let_binders(text: &str) -> Vec<&str> {
    text.match_indices("let ")
        .filter_map(|(i, _)| {
            let rest = &text[i + 4..];
            let (name, after) = rest.split_once(' ')?;
            after.starts_with('=').then_some(name)
        })
        .collect()
}

/// Cases whose codegen has nothing of its own to pin: the behaviour under
/// test is parse or analysis level, and `pin` (a snapshot kept in
/// `tests/snapshots/`, named `compiler_tests__{case}_{pin}.snap`) is its guard.
/// Their generated module is still proved by `test_{case}_compiles` (erlc).
/// `None` means the parser round trip in `test_{case}_parser` is the pin and
/// the case has no snapshot at all.
const ERLC_ONLY: &[(&str, Option<&str>)] = &[
    ("abstract_class_spawn", Some("semantic")),
    ("class_state_removed", Some("parser_diagnostics")),
    ("empty_method_body", Some("semantic")),
    ("match_exhaustiveness_missing_arm", Some("semantic")),
    ("sealed_class_violation", Some("semantic")),
    ("sealed_method_override", Some("semantic")),
    ("typed_class_warnings", Some("warnings")),
    ("set_theoretic_operators", Some("warnings")),
    ("control_flow_mutations_errors", Some("semantic")),
    // The module's default state has no field at all: every top-level map
    // literal is dead-eliminated, so the old snapshot pinned only boilerplate.
    ("map_literals", None),
];

/// For an [`ERLC_ONLY`] case: checks that its named pin snapshot still exists
/// (so the claim "the pin lives elsewhere" is enforced) and returns `true`.
fn erlc_only(case: &str) -> bool {
    let Some((_, pin)) = ERLC_ONLY.iter().find(|(name, _)| *name == case) else {
        return false;
    };
    if let Some(pin) = pin {
        let path = camino::Utf8PathBuf::from(env!("CARGO_MANIFEST_DIR"))
            .join("tests")
            .join("snapshots")
            .join(format!("compiler_tests__{case}_{pin}.snap"));
        assert!(
            path.exists(),
            "'{case}' relies on {path} as its pin; restore it or add targeted assertions"
        );
    }
    true
}

/// Cases whose whole generated module is boilerplate: no top-level binding
/// became a field or a method (every one is a send, an operator expression or
/// a parse error, all dropped), so the shape is empty. Their real pin is the
/// kept `_parser` / `_semantic` snapshot or the parser round trip.
const EMPTY_MODULE_CASES: &[&str] = &[
    "boundary_mixed_errors",
    "boundary_unicode_identifiers",
    "error_recovery_invalid_syntax",
    "error_recovery_malformed_message",
    "error_recovery_unterminated_string",
    "future_pattern_matching",
    "hello_world",
    "cascade_complex",
    "multi_keyword_complex_args",
    "nested_keyword_messages",
    "ws_stdlib_array",
    "ws_stdlib_boolean",
    "ws_stdlib_dictionary",
    "ws_stdlib_nil",
    "ws_stdlib_set",
];

/// Runs the targeted assertions for `case`, returning `false` when the case
/// is still covered by a whole-file snapshot.
pub fn check(case: &str, core_text: &str) -> bool {
    let core = Core::new(core_text);
    if EMPTY_MODULE_CASES.contains(&case) {
        module_shape(&core, &[], "~{}~");
        return true;
    }
    check_clauses(case, &core) || check_shapes(case, &core) || erlc_only(case)
}

/// Cases that assert a function or clause, not just the module shape.
fn check_clauses(case: &str, core: &Core) -> bool {
    match case {
        "method_lookup" => method_lookup(case, core),
        "self_send_open_actor" => self_send_open_actor(core),
        "self_send_sealed_class" => self_send_sealed_class(case, core),
        "value_type_param_collision" => value_type_param_collision(case, core),
        "value_type_multi_expr_method" => value_type_multi_expr_method(core),
        "intrinsic_keyword" => intrinsic_keyword(case, core),
        "if_false_if_true_inline" => if_false_if_true_inline(case, core),
        "error_message" => error_message(core),
        "nlr_matching_token_value_type" => nlr_value_type(core),
        "nlr_matching_token_class_method" => nlr_class_method(core),
        "nlr_matching_token_actor" => nlr_actor(core),
        "workspace_binding_send" => workspace_binding_send(core),
        "workspace_binding_cascade" => workspace_binding_cascade(core),
        "initializing_counter" => initializing_counter(core),
        "logging_counter" => logging_counter(core),
        "logging_init_counter" => logging_init_counter(core),
        "self_version_branch_context_regression" => self_version_branch_context(core),
        "trait_flattened_value_user" => trait_flattened_value_user(core),
        "trait_flattened_actor_user" => trait_flattened_actor_user(core),
        "native_actor_facade" => native_actor_facade(core),
        // Batch 2 (BT-6050).
        "nlr_foreign_relay_actor" => nlr_foreign_relay_actor(core),
        "state_and_self_sequential_mutations" => state_and_self_sequential_mutations(core),
        "class_methods" => class_methods(core),
        "typed_methods" => typed_methods(core),
        "typed_value_type" => typed_value_type(core),
        "value_enumeration_ops" => value_enumeration_ops(core),
        "actor_enumeration_ops" => actor_enumeration_ops(core),
        "foldl_value_type_and_class_method" => foldl_value_type_and_class_method(case, core),
        "foldl_class_method" => foldl_class_method(case, core),
        "character_literals" => character_literals(core),
        "unicode_string_literals" => unicode_string_literals(core),
        // Batch 3 (BT-6050).
        "async_keyword_message" => send_in_actor_method(
            core,
            ("update", "object", "'foo:bar:', [1, {'beamtalk_string'"),
        ),
        "async_unary_message" => {
            send_in_actor_method(core, ("run", "counter", "'increment', [])"));
        }
        "async_with_await" => send_in_actor_method(core, ("waitFor", "future", "'await', [])")),
        "cascades" => cascades(core),
        "actor_spawn" | "actor_spawn_with_args" => actor_spawn(core),
        "actor_state_mutation" => actor_state_mutation(core),
        "class_definition" => class_definition(core),
        "empty_blocks" => empty_blocks(core),
        // Batch 4 (BT-6050).
        "ws_list_ops_mutations" => numbers_method(
            core,
            &[
                "'seenCount'=0",
                "'flatSeen'=0",
                "'takeSeen'=0",
                "'dropSeen'=0",
                "'partSeen'=0",
                "'groupSeen'=0",
            ],
        ),
        "ws_list_ops_simple" => numbers_method(core, &[]),
        "ws_stdlib_list" => {
            module_shape(core, &[], "~{'numbers' => 0, 'empty' => 0}~");
            numbers_reply(core);
        }
        "ws_list_ops_search" => numbers_method(
            core,
            &[
                "'anySeen'=0",
                "'allSeen'=0",
                "'detectSeen'=0",
                "'detectNoneSeen'=0",
            ],
        ),
        "nested_blocks" => nested_blocks(core),
        "blocks_no_args" => blocks_no_args(core),
        "binary_operators" => binary_operators(core),
        "unary_operators" => unary_operators(core),
        "ws_stdlib_block" => ws_stdlib_block(core),
        // Batch 5 (BT-6050).
        "legacy_block_self_send" => legacy_self_send(core),
        "legacy_block_self_cascade" => legacy_self_cascade(core),
        "legacy_block_self_error" => legacy_self_error(core),
        "legacy_block_super_send" => legacy_super_send(core),
        "legacy_block_cf_field_write" => legacy_cf_field_write(core),
        "legacy_block_tier2_call" => legacy_tier2_call(core),
        "legacy_block_tier2_literal" => legacy_tier2_literal(core),
        "annotated_local_vars" => annotated_local_vars(core),
        "stdlib_class_dictionary" => stdlib_dictionary(core),
        "stdlib_class_list" => stdlib_list(case, core),
        "stdlib_class_set" => stdlib_set(core),
        "stdlib_class_tuple" => stdlib_tuple(case, core),
        _ if threading_parts(case).is_some() => {
            threading(case, core, threading_parts(case).unwrap_or(&[]));
        }
        _ => return false,
    }
    true
}

/// Cases whose pin is the module shape alone: which top-level bindings became
/// fields (with their literal values) and which became methods.
fn check_shapes(case: &str, core: &Core) -> bool {
    match case {
        "boundary_deeply_nested" => module_shape(core, &[], "~{'result4' => 0, 'result5' => 0}~"),
        "boundary_long_identifiers" => module_shape(
            core,
            &[
                "'thisIsAVeryLongIdentifierNameThatTestsTheParserAbilityToHandleExtremelyLongVariableNamesWithoutIssues'=42",
                "'longString'=str(213)",
            ],
            "~{}~",
        ),
        "comment_handling" => module_shape(
            core,
            &["'x'=5", "'y'=10", "'a'=1", "'b'=2"],
            "~{'block' => 0}~",
        ),
        "expect_directive" => module_shape(core, &["'tempVar'=99"], "~{}~"),
        "whitespace_handling" => {
            module_shape(core, &["'z'=100", "'leadingSpace'=42"], "~{}~");
        }
        "control_flow_mutations" => module_shape(
            core,
            &[
                "'count'=0",
                "'count2'=10",
                "'sum'=0",
                "'product'=1",
                "'i'=1",
                "'counter'=0",
                "'total'=0",
                "'arraySum'=0",
                "'evenCount'=0",
                "'matchCount'=0",
                "'maxSeen'=0",
                "'outerSum'=0",
                "'innerSum'=0",
                "'x'=1",
            ],
            "~{}~",
        ),
        "future_string_interpolation" => module_shape(
            core,
            &[
                "'name'=str(5)",
                "'age'=25",
                "'firstName'=str(3)",
                "'lastName'=str(5)",
                "'emojiVar'=str(4)",
                "'count'=10",
                "'plain'=str(13)",
            ],
            "~{}~",
        ),
        "string_operations" => module_shape(
            core,
            &[
                "'greeting'=str(5)",
                "'name'=str(5)",
                "'padded'=str(9)",
                "'empty'=str(0)",
                "'csv'=str(7)",
            ],
            "~{}~",
        ),
        "ws_stdlib_integer" => module_shape(core, &["'intDiv'=17", "'isEqual'=7"], "~{}~"),
        "ws_stdlib_nil_object" => module_shape(
            core,
            &[
                "'value'=42",
                "'value2'=10",
                "'userName'=str(5)",
                "'userInput'=42",
                "'maybeNumber'=7",
            ],
            "~{}~",
        ),
        "ws_stdlib_string" => {
            module_shape(core, &["'greeting'=str(5)", "'name'=str(5)"], "~{}~");
        }
        _ => return false,
    }
    true
}

/// `>>` on a class literal resolves at compile time to an atom; on a variable
/// receiver it is a message send (BT-6946).
fn method_lookup(case: &str, core: &Core) {
    let literal = core.function("'__method_lookupLiteral'/1");
    assert_has(
        literal,
        "call 'beamtalk_method_resolver':'resolve'('Counter', 'increment')",
        "`Counter >> #increment` passes the class atom straight to the resolver",
    );
    let variable = core.function("'__method_lookupVariable:'/2");
    assert_has(
        variable,
        "call 'beamtalk_message_dispatch':'send'(_cls@1, '>>', ['getValue'])",
        "`cls >> #getValue` is sent to the evaluated receiver variable",
    );
    assert_lacks(
        variable,
        "'Counter'",
        "variable path never names a class atom",
    );
    snapshot_function(case, "lookup_literal", literal);
    snapshot_function(case, "lookup_variable", variable);
}

/// BT-3666: a self-send in an open (non-sealed) actor class is routed through
/// the instance's own dispatch, never a direct call to this module's `foo`,
/// because a subclass may override it.
fn self_send_open_actor(core: &Core) {
    let bar = core.actor_method("bar");
    assert_has(
        bar,
        "call 'beamtalk_actor_send':'self_dispatch_cell'(Self, 'foo', [])",
        "open-actor self-send goes through self_dispatch_cell",
    );
    assert_lacks(
        bar,
        "call 'self_send_open_actor':'__method_foo'",
        "open-actor self-send is never a direct module call (subclass may override)",
    );
    assert_has(
        bar,
        "apply '$self_send_failed'/2('foo', ",
        "a failed self-send goes to the module's error path",
    );
}

/// BT-3666: a self-send in a sealed class's class method stays a direct call,
/// guarded by `class_self_direct_ok` and falling back to `class_self_send`.
fn self_send_sealed_class(case: &str, core: &Core) {
    let bar = core.function("'class_bar'/1");
    assert_in_order(
        bar,
        &[
            "call 'beamtalk_class_dispatch':'class_self_direct_ok'(",
            "call 'self_send_sealed_class':'class_foo'(ClassSelf)",
            "call 'beamtalk_class_dispatch':'class_self_send'(ClassSelf, 'foo', [])",
        ],
        "sealed self-send: guard, then direct call, then runtime fallback",
    );
    snapshot_function(case, "class_bar", bar);
}

/// BT-369: a parameter named `_seq0` must not collide with the temporaries the
/// value-type method sequencing introduces.
fn value_type_param_collision(case: &str, core: &Core) {
    let compute = core.function("'__method_compute:'/2");
    assert_has(
        compute.lines().next().unwrap_or(""),
        "fun (Self, _seq0@1)",
        "the `_seq0` parameter keeps a counter-suffixed Core name",
    );
    let binders = let_binders(body(compute));
    assert!(
        !binders.contains(&"_seq0@1"),
        "a sequencing temporary rebinds the `_seq0` parameter: {binders:?}"
    );
    let mut unique = binders.clone();
    unique.sort_unstable();
    unique.dedup();
    assert_eq!(
        unique.len(),
        binders.len(),
        "a `let` binder is bound twice in one method: {binders:?}"
    );
    assert_has(
        compute,
        "let _seq@",
        "the first expression is sequenced through `_seq@N`",
    );
    snapshot_function(case, "compute", compute);
}

/// BT-367: in a value-type method every non-last expression is sequenced with
/// `let _seq@N = ... in`; only the last expression is returned directly.
fn value_type_multi_expr_method(core: &Core) {
    for (head, expressions) in [
        ("'__method_addAndDouble:'/2", 2),
        ("'__method_tripleStep:with:'/3", 3),
    ] {
        let method = core.function(head);
        let lines: Vec<&str> = body(method)
            .lines()
            .filter(|l| !l.trim().is_empty())
            .collect();
        assert_eq!(
            lines.len(),
            expressions,
            "{head}: one Core line per source expression:\n{method}"
        );
        let (last, sequenced) = lines.split_last().expect("non-empty");
        for line in sequenced {
            assert!(
                line.trim_start().starts_with("let _seq@") && line.ends_with(" in"),
                "{head}: a non-last expression is not sequenced with `let _seq@N = .. in`: {line}"
            );
        }
        assert!(
            !last.trim_start().starts_with("let _seq@"),
            "{head}: the last expression is returned directly, not sequenced: {last}"
        );
    }
}

/// BT-484: `@intrinsic` produces byte-identical Core Erlang to `@primitive`.
fn intrinsic_keyword(case: &str, core: &Core) {
    let source = super::read_test_case(case);
    assert_has(&source, "@intrinsic", "the case still spells `@intrinsic`");
    let as_primitive_text = generate_from_source(case, &source.replace("@intrinsic", "@primitive"));
    let as_primitive = Core::new(&as_primitive_text);
    // Whole-module text differs only in the embedded method source, which
    // quotes the keyword the author wrote; the lowered functions must match.
    for head in [
        "'__method_blockValue'/1",
        "'__method_size'/1",
        "'dispatch'/3",
        "'dispatch'/4",
    ] {
        assert_eq!(
            core.function(head),
            as_primitive.function(head),
            "`@intrinsic` must lower exactly like `@primitive` ({head})"
        );
    }
    // And what that lowering is: a block-valued primitive applies the
    // receiver, a named primitive delegates to the stdlib dispatch.
    assert_has(
        core.function("'__method_blockValue'/1"),
        "call 'erlang':'apply'(Self, [])",
        "`@intrinsic blockValue` applies a 0-arity block receiver",
    );
    assert_has(
        core.function("'__method_size'/1"),
        "call 'bt@stdlib@foo':'dispatch'('size', [], Self)",
        "`@intrinsic \"size\"` delegates to the class's stdlib dispatch",
    );
}

/// BT-4991: `ifFalse:ifTrue:` with two literal blocks lowers exactly as
/// `ifTrue:ifFalse:` with the blocks swapped; non-literal blocks keep the send.
fn if_false_if_true_inline(case: &str, core: &Core) {
    let pick = core.function("'__method_pick:'/2");
    assert_has(
        pick,
        "<'true'> when 'true' -> 1 <'false'> when 'true' -> 2",
        "`flag ifFalse: [2] ifTrue: [1]` is an inline case: true -> 1, false -> 2",
    );
    let typed = core.function("'__method_typed:'/2");
    assert_has(
        typed,
        "<'true'> when 'true' -> 10 <'false'> when 'true' -> 20",
        "a typed Boolean receiver lowers the same way",
    );
    let blocks = core.function("'__method_blocks:false:true:'/4");
    assert_has(
        blocks,
        "call 'beamtalk_message_dispatch':'send'(_flag@",
        "non-literal blocks keep the ordinary send",
    );
    assert_has(
        blocks,
        "'ifFalse:ifTrue:'",
        "the send keeps the original selector",
    );
    assert_lacks(blocks, "case _Cond", "non-literal blocks are not inlined");

    // `^` handling: the `ifFalse:ifTrue:` spelling lowers like the canonical
    // `ifTrue:ifFalse:` spelling up to the (swapped) runtime fallback send.
    for (swapped, canonical) in [
        ("'__method_early:'/2", "'__method_earlyCanonical:'/2"),
        ("'__method_tail:'/2", "'__method_tailCanonical:'/2"),
    ] {
        let shape = |head: &str| {
            let function = core.function(head);
            let normal = without_var_counters(body(function));
            normal
                .split("<_CondNoMatch>")
                .next()
                .unwrap_or_default()
                .to_string()
        };
        assert_eq!(
            shape(swapped),
            shape(canonical),
            "{swapped} must lower like {canonical} (inline arms and NLR throw)"
        );
        assert_has(
            core.function(swapped),
            "call 'erlang':'throw'({'$bt_nlr', _NlrToken@",
            "a `^` in a block arm is a non-local-return throw",
        );
    }
    snapshot_function(case, "pick", pick);
}

/// `self error:` raises a `user_error` `#beamtalk_error{}` carrying the message.
fn error_message(core: &Core) {
    for selector in ["doError", "errorWithVariable"] {
        let clause = core.actor_method(selector);
        assert_in_order(
            clause,
            &[
                "call 'beamtalk_primitive':'class_of'(_Obj@",
                "call 'beamtalk_error':'new'('user_error', _Class@",
                "call 'beamtalk_error':'with_message'(_Err@",
                "call 'beamtalk_error':'raise'(_Err@",
            ],
            "`self error:` builds a user_error with the message, then raises it",
        );
    }
}

/// The non-local-return frame shape shared by every context: a fresh token, a
/// `try` whose catch matches only this token, and a re-raise of anything else.
#[track_caller]
fn assert_nlr_frame(function: &str, what: &str) {
    assert_in_order(
        function,
        &[
            "let _NlrToken@",
            "call 'erlang':'make_ref'()",
            "try",
            "call 'erlang':'throw'({'$bt_nlr', _NlrToken@",
            "catch <_NlrCls@",
            "<{'throw', {'$bt_nlr', _CatchTok@",
            "call 'erlang':'=:='(_CatchTok@",
            "primop 'raw_raise'(_NlrCls@",
        ],
        what,
    );
}

/// ADR 0111 A3: value-type NLR throws `Self` as the state slot.
fn nlr_value_type(core: &Core) {
    let method = core.function("'__method_findFirstOver:in:'/3");
    assert_nlr_frame(
        method,
        "value-type NLR: token, throw, token-matched catch, re-raise",
    );
    assert_in_order(
        method,
        &["call 'erlang':'throw'({'$bt_nlr', _NlrToken@", ", Self})"],
        "a value-type NLR carries `Self` as its state",
    );
    assert_in_order(
        method,
        &["'=:='(_CatchTok@", ") -> _NlrVal@"],
        "the matching catch returns the thrown value as the method result",
    );
}

/// ADR 0111 A3: class-method NLR throws `'nil'` as the state slot (no state).
fn nlr_class_method(core: &Core) {
    let method = core.function("'class_findFirstOver:in:'/3");
    assert_nlr_frame(
        method,
        "class-method NLR: token, throw, token-matched catch, re-raise",
    );
    assert_in_order(
        method,
        &["call 'erlang':'throw'({'$bt_nlr', _NlrToken@", ", 'nil'})"],
        "a class-method NLR carries `'nil'` as its state",
    );
}

/// ADR 0111 A3: actor NLR commits the thrown state and replies with the value.
fn nlr_actor(core: &Core) {
    let clause = core.actor_method("findFirstOver:in:");
    assert_nlr_frame(
        clause,
        "actor NLR: token, throw, token-matched catch, re-raise",
    );
    assert_has(
        clause,
        "{'reply', _NlrVal@",
        "the matching catch replies with the thrown value",
    );
    assert_has(
        clause,
        "call 'beamtalk_actor_state':'commit'(Self, _NlrState@",
        "the matching catch commits the state carried by the throw",
    );
}

/// ADR 0129: `Transcript` is a stateless class-side facade, so a send is a
/// guarded static call with a `class_send` fallback, never a `persistent_term`
/// binding lookup (BT-374 / BT-490 / BT-491).
fn workspace_binding_send(core: &Core) {
    let greet = core.actor_method("greet");
    assert_in_order(
        greet,
        &[
            "call 'persistent_term':'get'('Transcript class static calls'",
            "call 'beamtalk_class_shadow_flags':'static_call_target'({'bt@stdlib@transcript', 'class_show:', 'Transcript class'}, 'Transcript', 'show:', 2)",
            "call 'beamtalk_object_class':'class_send'(",
            "call 'bt@stdlib@transcript':'class_show:'(",
        ],
        "Transcript show: is a guarded static call with a class_send fallback",
    );
    assert_lacks(
        greet,
        "'transcript_binding'",
        "no workspace-binding lookup remains (BT-491)",
    );
}

/// A cascade to `Transcript` binds the class literal once and sends every
/// message to that one receiver; nothing is looked up (ADR 0167 §2).
fn workspace_binding_cascade(core: &Core) {
    let run = core.actor_method("run");
    assert_eq!(
        run.matches("{'$beamtalk_class', 'Transcript'}").count(),
        1,
        "the cascade receiver is the class literal, bound once, not per message"
    );
    for lookup in ["'whereis'", "'persistent_term'", "'class_not_found'"] {
        assert_lacks(run, lookup, "the receiver is not looked up");
    }
    for selector in ["show:", "cr"] {
        assert_has(
            run,
            &format!("'{selector}'"),
            "each cascaded message is sent to the shared receiver",
        );
    }
}

/// BT-7119: what the superclass chain decides (which `initialize` methods run) is read from the
/// class table when the actor starts. So the generated callbacks are the same whether or not the
/// class or a superclass has an `initialize`, and name no other class's one.
#[track_caller]
fn assert_initialize_from_chain(core: &Core, class: &str) {
    let init = core.function("'init'/1");
    assert_in_order(
        init,
        &[
            &format!("call 'beamtalk_actor_chain':'enter'('{class}')"),
            "{'ok', CleanState}",
            &format!(
                "call 'beamtalk_actor_chain':'init_result'('{class}', FinalState, _ChainFacts)"
            ),
        ],
        "init/1 reads the chain first; a parent-helper init (`__skip_initialize__`) returns \
         only the state, and the actor's own asks the runtime what to do next",
    );
    assert_lacks(
        init,
        "{'continue', 'initialize'}",
        "init/1 does not decide whether an `initialize` runs",
    );
    let cont = core.function("'handle_continue'/2");
    assert_in_order(
        cont,
        &[
            "<'initialize'> when 'true' ->",
            &format!("call 'beamtalk_actor_chain':'run_initialize'('{class}', State)"),
            "{'noreply', InitCleanState}",
            "<InitStop> when 'true' -> InitStop",
        ],
        "handle_continue runs the chain's current `initialize` methods, keeps their state, and \
         stops the actor on failure",
    );
    assert_lacks(
        cont,
        "'safe_dispatch'('initialize'",
        "handle_continue names no `initialize` found at compile time",
    );
}

/// An actor that is a direct `Actor subclass:` with its own `initialize`.
fn initializing_counter(core: &Core) {
    assert_initialize_from_chain(core, "InitializingCounter");
    let init = core.function("'init'/1");
    assert_has(
        init,
        "'value' => 0",
        "declared fields seed the default state",
    );
    assert_has(
        init,
        "'initialized' => 'false'",
        "every declared field is seeded",
    );
    assert_lacks(
        init,
        "call 'bt@counter':'init'",
        "a direct Actor subclass has no parent init to merge",
    );
}

/// An actor under a non-Actor parent merges the parent's `init/1` state and
/// has no `initialize` of its own; its callbacks still ask the chain, which may gain one.
fn logging_counter(core: &Core) {
    let init = core.function("'init'/1");
    assert_in_order(
        init,
        &[
            "let _ParentArgs = call 'maps':'put'('__skip_initialize__', 'true', InitArgs)",
            "call 'bt@counter':'init'(_ParentArgs)",
            "let ChildFields = ~{",
            "call 'maps':'merge'(ParentState, ChildFields)",
            "<{'error', Reason}> when 'true' ->",
        ],
        "parent init: call it with __skip_initialize__, merge child fields over it, propagate its error",
    );
    assert_has(
        init,
        "'logCount' => 0",
        "the child's own field is in ChildFields",
    );
    assert_initialize_from_chain(core, "LoggingCounter");
}

/// BT-1417: parent-init merge combined with the class's own `initialize`.
fn logging_init_counter(core: &Core) {
    let init = core.function("'init'/1");
    assert_in_order(
        init,
        &[
            "call 'bt@counter':'init'(_ParentArgs)",
            "call 'maps':'merge'(ParentState, ChildFields)",
            "call 'beamtalk_actor_chain':'init_result'(",
            "{'error', Reason}",
        ],
        "the child's fields are merged before the chain decides about `initialize`",
    );
    assert_initialize_from_chain(core, "LoggingInitCounter");
}

/// BT-3131: after `self.total := 1`, a read of `self.total` inside a later
/// loop/conditional body reads the *updated* `Self1`, not the pre-mutation
/// `Self`.
fn self_version_branch_context(core: &Core) {
    let test = core.function("'__method_testSelfFieldReadInsideLoopAfterPriorMutation'/1");
    assert_has(
        test,
        "let Self1 = call 'maps':'put'('total', _Val@1, Self)",
        "the field write rebinds Self1",
    );
    assert_has(
        test,
        "call 'maps':'get'('total', Self1)",
        "the in-branch read sees the post-mutation Self1",
    );
    assert_lacks(
        test,
        "call 'maps':'get'('total', Self)",
        "BT-3131: a branch must not read the pre-mutation (version-0) Self",
    );
}

/// BT-3625 / ADR 0127: a flattened provision's BEAM line annotation names the
/// *protocol's* file and line, not `main.bt`'s.
fn trait_flattened_value_user(core: &Core) {
    let describe = core.function("'__method_describe'/1");
    assert_has(
        describe,
        "-| [9, {'file', \"describable.bt\"}]",
        "the provided `describe` is annotated with describable.bt line 9",
    );
    assert_lacks(
        describe,
        "main.bt",
        "the provision is not attributed to main.bt",
    );
    let title = core.function("'__method_title'/1");
    assert_has(
        title,
        "{'file', \"main.bt\"}",
        "the class's own method keeps the main.bt annotation",
    );
    assert_lacks(
        title,
        "describable.bt",
        "an own method is not attributed to the protocol file",
    );
}

/// BT-3625 / ADR 0127: the same for an Actor, including a provision that
/// self-sends the class's own method across the actor state boundary.
fn trait_flattened_actor_user(core: &Core) {
    let width = core.actor_method("greetingWidth");
    assert_has(
        width,
        "{'file', \"greetable.bt\"}",
        "the provision `greetingWidth` is annotated with greetable.bt",
    );
    assert_lacks(
        width,
        "main.bt",
        "the provision is not attributed to main.bt",
    );
    let greet = core.actor_method("greet");
    assert_has(
        greet,
        "call 'beamtalk_actor_send':'self_dispatch_cell'(Self, 'greeting', [])",
        "a provision self-sends the class's own `greeting` through the actor dispatch",
    );
    assert_has(
        greet,
        "{'file', \"greetable.bt\"}",
        "the self-send keeps the protocol file annotation",
    );
    let bump = core.actor_method("bump");
    assert_has(bump, "{'file', \"main.bt\"}", "an own method keeps main.bt");
    assert_lacks(
        bump,
        "greetable.bt",
        "an own method is not attributed to the protocol",
    );
}

/// ADR 0056: a `native:` actor facade forwards each declared method to the
/// backing process with `sync_send_known`, and has no `gen_server` of its own.
fn native_actor_facade(core: &Core) {
    for (head, selector, args) in [
        ("'dispatch_doWork'/1", "doWork", "[]"),
        ("'dispatch_compute:'/2", "compute:", "[Value@]"),
        ("'dispatch_ping:'/2", "ping:", "[Msg@]"),
    ] {
        let method = core.function(head);
        assert_has(
            method,
            "let Pid = call 'erlang':'element'(4, Self)",
            "the facade takes the pid from the object tuple",
        );
        assert_has(
            method,
            &format!(
                "call 'beamtalk_actor':'sync_send_known'(Pid, 'NativeWorker', '{selector}', {args})"
            ),
            "each facade method is a sync_send_known to the native process",
        );
    }
    assert_has(
        core.function("'spawn'/0"),
        "call 'beamtalk_actor_start':'spawn_instance'('NativeWorker', 'native_actor_facade', ~{}~, 'spawn')",
        "spawn/0 starts the backing module with an empty config",
    );
    assert_lacks(
        core.text,
        "'handle_call'/3",
        "a facade is not a gen_server (the native module is)",
    );
}

// ---- Batch 2 ----------------------------------------------------------------

/// ADR 0111 A3 "foreign relay": a `^` block handed to *another* method
/// (`applyBlock:`) throws the owning frame's token, and only the owning
/// `findOver:in:` frame catches it; the callee has no catch of its own.
fn nlr_foreign_relay_actor(core: &Core) {
    let owner = core.actor_method("findOver:in:");
    assert_nlr_frame(
        owner,
        "relay NLR: the owning method makes the token and catches it",
    );
    assert_in_order(
        owner,
        &[
            "call 'beamtalk_actor_send':'self_dispatch_cell'(Self, 'applyBlock:', [",
            "call 'erlang':'throw'({'$bt_nlr', _NlrToken@",
        ],
        "the throw sits inside the block passed to the foreign `applyBlock:`",
    );
    assert_has(
        owner,
        "call 'beamtalk_actor_state':'view'(Self, _ASCapture@",
        "the relayed throw carries a view of the captured actor state",
    );
    assert_has(
        owner,
        "call 'beamtalk_actor_state':'commit'(Self, _NlrState@",
        "the catch commits the state the throw carried",
    );
    let callee = core.actor_method("applyBlock:");
    assert_lacks(
        callee,
        "'$bt_nlr'",
        "the callee neither throws nor catches the relayed token",
    );
}

/// With actor fields in the process-dictionary cell (ADR 0156), sequential
/// field writes are in-order read-modify-writes of `$bt_actor_state`, with no
/// versioned `State1`/`State2` rebinding.
fn state_and_self_sequential_mutations(core: &Core) {
    let twice = core.actor_method("incrementTwice");
    assert_eq!(
        twice
            .matches("call 'erlang':'put'('$bt_actor_state'")
            .count(),
        2,
        "two `self.n :=` writes are two cell puts:\n{twice}"
    );
    assert_lacks(twice, "State1", "no versioned state rebinding");
    assert_in_order(
        twice,
        &[
            "call 'maps':'put'('n', _ASVal@",
            "call 'maps':'put'('n', _ASVal@",
            "call 'maps':'get'('n', call 'erlang':'element'(2, call 'erlang':'get'('$bt_actor_state')))",
        ],
        "both writes land before the final read of `self.n`",
    );
    let reset = core.actor_method("resetAndBump");
    assert_in_order(
        reset,
        &[
            "call 'maps':'put'('n', _ASVal@",
            "call 'maps':'put'('label', _ASVal@",
            "call 'maps':'put'('n', _ASVal@",
        ],
        "writes to different fields keep source order: n, label, n",
    );
}

/// Class-side methods are `class_*` functions taking `ClassSelf`; instance
/// methods stay in `dispatch/4`.
fn class_methods(core: &Core) {
    assert_has(
        core.function("'class_create'/1"),
        "call 'beamtalk_class_instantiation':'class_self_spawn'(",
        "`class create => self spawn` spawns through the instantiation helper",
    );
    let label = core.function("'class_label'/1");
    assert_has(
        label.lines().next().unwrap_or(""),
        "fun (ClassSelf)",
        "a class method takes `ClassSelf`",
    );
    assert_has(
        label,
        "{'beamtalk_string',",
        "`class label` returns its string literal",
    );
    for instance in ["increment", "getCount"] {
        core.actor_method(instance);
        assert_lacks(
            core.text,
            &format!("'class_{instance}'/"),
            "an instance method is not also emitted as a class function",
        );
    }
}

/// The attribute block, before the first function.
fn attributes<'a>(core: &Core<'a>) -> &'a str {
    core.text
        .split("\n'")
        .next()
        .expect("split always yields one part")
}

/// Actors emit no `spec` attribute, typed or not.
fn typed_methods(core: &Core) {
    assert_lacks(
        attributes(core),
        "'spec'",
        "an actor's typed methods produce no `spec` attribute",
    );
    assert_has(
        attributes(core),
        "'beamtalk_class' = [{'TypedCounter', 'Actor'}]",
        "the module still declares its class",
    );
}

/// A value type emits `spec` for exactly its typed methods, plus the `t()` type.
fn typed_value_type(core: &Core) {
    let attrs = attributes(core);
    assert_eq!(
        attrs.matches("'spec' =").count(),
        3,
        "exactly the three typed methods get a spec:\n{attrs}"
    );
    for (selector, arity, ret) in [
        ("getX", 1, "{'type', 0, 'integer', []}"),
        ("getY", 1, "{'type', 0, 'integer', []}"),
        ("distanceTo:", 2, "{'type', 0, 'float', []}"),
    ] {
        assert_has(
            attrs,
            &format!("[{{{{'__method_{selector}', {arity}}}, [{{'type', 0, 'fun',"),
            "a typed method has a spec keyed by selector/arity",
        );
        assert_has(attrs, ret, "the spec carries the declared return type");
    }
    assert_lacks(
        attrs,
        "{{'__method_printString', 1}",
        "an untyped method has no spec",
    );
    assert_has(
        attrs,
        "'export_type' = [{'t', 0}]",
        "the value type exports `t/0`",
    );
}

/// BT-2703, value type: `eachWithIndex:` over a captured-local mutation
/// desugars to a `lists:foldl` whose accumulator is `{Index, Local}`, and the
/// fold result is read back without an actor-state wrapper.
fn value_enumeration_ops(core: &Core) {
    let method = core.function("'__method_sumWithIndex:'/2");
    assert_in_order(
        method,
        &[
            "call 'beamtalk_collection':'to_list_for_threading'(",
            "'eachWithIndex:'",
            "fun (_Item@",
            "_AccSt@",
            "call 'lists':'foldl'(",
        ],
        "the block is folded over the list with an item and an accumulator",
    );
    assert_has(
        method,
        "call 'erlang':'element'(2, _FoldlListOpResult@",
        "the mutated local is read back from the fold result",
    );
    assert_lacks(
        method,
        "'beamtalk_actor_state'",
        "a value-type method has no actor state to re-project",
    );
}

/// BT-2703, actor: a field-mutating block stays an ordinary send (fields live
/// in the actor cell), while a local-mutating separator block desugars to a
/// fold that re-projects `{'nil', element(2, EnumFold)}`.
fn actor_enumeration_ops(core: &Core) {
    for (selector, send) in [
        ("sumWithIndex:", "'eachWithIndex:'"),
        ("joinSum:", "'do:separatedBy:'"),
    ] {
        let clause = core.actor_method(selector);
        assert_has(clause, send, "a field-writing block is sent, not folded");
        assert_lacks(
            clause,
            "call 'lists':'foldl'",
            "no fold desugar when only fields are mutated",
        );
    }
    let gaps = core.actor_method("gapCount:");
    assert_in_order(
        gaps,
        &[
            "call 'lists':'foldl'(",
            "{'nil', ( call 'erlang':'element'(2, _EnumFold@",
        ],
        "a local-mutating `do:separatedBy:` folds and re-projects the fold result",
    );
}

/// ADR 0111 A3, byte-level shape of the `ValueType` fold cell: a `do:` over one
/// local folds a bare accumulator (no tuple, no map); `inject:into:` threads
/// its own accumulator. The `ClassMethod` cell is `foldl_class_method`: only
/// the first class in a `main.bt` is generated, so it needs its own case.
fn foldl_value_type_and_class_method(case: &str, core: &Core) {
    for (head, label) in [
        ("'__method_sumDo:'/2", "sum_do"),
        ("'__method_totalInject:'/2", "total_inject"),
    ] {
        let method = core.function(head);
        assert_lacks(
            method,
            "call 'maps':'put'('__local__",
            "the fold takes the bare/tuple convention, never the map-shaped StateAcc",
        );
        snapshot_function(case, label, method);
    }
    assert_in_order(
        core.function("'__method_sumDo:'/2"),
        &[
            "fun (Each@, _AccSt@",
            "let Sum@ = _AccSt@",
            "call 'lists':'foldl'(_temp@",
            ", Sum@, _temp@",
        ],
        "`do:` over one captured local folds that local as a bare accumulator",
    );
}

/// ADR 0111 A3, byte-level shape of the `ClassMethod` fold cell (BT-6138: split
/// out of `foldl_value_type_and_class_method`, whose second class was never
/// generated). Same convention as the value type: a bare accumulator for `do:`.
fn foldl_class_method(case: &str, core: &Core) {
    for (head, label) in [
        ("'class_sumDo:'/2", "sum_do"),
        ("'class_totalInject:'/2", "total_inject"),
    ] {
        let method = core.function(head);
        assert_lacks(
            method,
            "call 'maps':'put'('__local__",
            "the fold takes the bare/tuple convention, never the map-shaped StateAcc",
        );
        snapshot_function(case, label, method);
    }
    assert_in_order(
        core.function("'class_sumDo:'/2"),
        &[
            "fun (Each@, _AccSt@",
            "let Sum@ = _AccSt@",
            "call 'lists':'foldl'(_temp@",
            ", Sum@, _temp@",
        ],
        "`do:` over one captured local folds that local as a bare accumulator",
    );
}

/// `$A`, `$z`, `$0` compile to their codepoints in the actor's default state.
fn character_literals(core: &Core) {
    let init = core.function("'init'/1");
    for (field, codepoint) in [("letterA", 65), ("letterZ", 122), ("digit", 48)] {
        assert_has(
            init,
            &format!("'{field}' => {codepoint}\n"),
            "a character literal is its integer codepoint",
        );
    }
    // BT-6138: `isEqual := $A = $A` is malformed (bare `=` is not an operator,
    // see `character_literals_bare_equals_is_a_parse_error`), so only the
    // `isEqual := $A` half reaches codegen and the field defaults to 65.
    assert_has(
        init,
        "'isEqual' => 65\n",
        "`isEqual := $A = $A` keeps only the assignment `isEqual := $A`",
    );
}

/// Non-ASCII string literals are UTF-8 byte sequences in a `beamtalk_string`.
fn unicode_string_literals(core: &Core) {
    let init = core.function("'init'/1");
    for (field, bytes) in [
        ("cafe", &[99u8, 97, 102, 195, 169][..]),
        (
            "japanese",
            &[230, 151, 165, 230, 156, 172, 232, 170, 158][..],
        ),
        ("emoji", &[240, 159, 142, 137][..]),
    ] {
        let expected = format!(
            "'{field}' => {{'beamtalk_string', call 'erlang':'list_to_binary'(\"{}\")}}",
            bytes
                .iter()
                .map(|b| if b.is_ascii() {
                    char::from(*b).to_string()
                } else {
                    format!("\\{b:03o}")
                })
                .collect::<String>()
        );
        assert_has(
            init,
            &expected,
            "a non-ASCII literal is its exact UTF-8 byte sequence",
        );
    }
}

// ---- Batch 3 ----------------------------------------------------------------

/// The number of bytes of a string literal, `{'beamtalk_string',
/// call 'erlang':'list_to_binary'("...")}` (`#{}#` when it is empty): an octal
/// escape or a backslash and its character is one byte.
fn string_bytes(value: &str) -> usize {
    let Some((_, text)) = value.split_once("'list_to_binary'(\"") else {
        assert!(value.contains("#{}#"), "a string literal: {value}");
        return 0;
    };
    let text = &text.as_bytes()[..text.rfind("\")").expect("the end of the text")];
    let (mut at, mut bytes) = (0, 0);
    while at < text.len() {
        at += match (text[at], text.get(at + 1)) {
            (b'\\', Some(b'0'..=b'7')) => 4,
            (b'\\', _) => 2,
            _ => 1,
        };
        bytes += 1;
    }
    bytes
}

/// The module's *shape*: which top-level bindings became actor fields (with
/// their literal default values) and which became methods. A top-level
/// `name := <literal>` is a field, `name := [ ... ]` is a method, and anything
/// else (a send, an operator expression) is dropped. These cases exist to pin
/// exactly that classification, not the boilerplate around it.
///
/// Fields are rendered `'name'=value`, with a string literal as `str(N)` for
/// its N bytes; `methods` is the `method_table/0` body.
#[track_caller]
fn module_shape(core: &Core, fields: &[&str], methods: &str) {
    let init = core.function("'init'/1");
    let state = init
        .split_once("let DefaultState = ~{")
        .and_then(|(_, rest)| rest.split_once("}~"))
        .map_or_else(|| panic!("no DefaultState in init/1:\n{init}"), |(s, _)| s);
    let actual: Vec<String> = state
        .lines()
        .map(|l| l.trim().trim_start_matches(", "))
        .filter(|l| !l.is_empty() && !l.starts_with("'__"))
        .map(|l| {
            let (key, value) = l.split_once(" => ").expect("`key => value` state line");
            if value.starts_with("{'beamtalk_string'") {
                format!("{key}=str({})", string_bytes(value))
            } else {
                format!("{key}={value}")
            }
        })
        .collect();
    assert_eq!(actual, fields, "top-level bindings that became fields");
    let table = core
        .function("'method_table'/0")
        .lines()
        .nth(1)
        .unwrap_or("")
        .trim();
    assert_eq!(
        table, methods,
        "top-level block bindings that became methods"
    );
}

/// A send in an actor method is the ordinary `beamtalk_message_dispatch:send`
/// on the receiver read from the actor state cell.
fn send_in_actor_method(core: &Core, (selector, field, send): (&str, &str, &str)) {
    let clause = core.actor_method(selector);
    assert_in_order(
        clause,
        &[
            &format!(
                "call 'beamtalk_message_dispatch':'send'(call 'maps':'get'('{field}', call 'erlang':'element'(2, call 'erlang':'get'('$bt_actor_state')))"
            ),
            send,
            "{'reply', _CellReply, call 'beamtalk_actor_state':'take'()}",
        ],
        "a send reads its receiver from the state cell and replies with the result",
    );
}

/// A cascade evaluates its receiver once and sends every message to it; the
/// cascade's value is the last message's result.
fn cascades(core: &Core) {
    let clause = core.actor_method("runCascade");
    assert_eq!(
        clause.matches("call 'maps':'get'('counter'").count(),
        1,
        "the cascade receiver is read once:\n{clause}"
    );
    assert_in_order(
        clause,
        &[
            "let _Receiver@",
            "let _ = call 'beamtalk_message_dispatch':'send'(_Receiver@",
            "'increment', [])",
            "let _ = call 'beamtalk_message_dispatch':'send'(_Receiver@",
            "'increment', [])",
            " in call 'beamtalk_message_dispatch':'send'(_Receiver@",
            "'getValue', [])",
        ],
        "increment, increment, then getValue as the cascade's value",
    );
}

/// `value := 0` is a field with its default and `increment := [...]` a method;
/// `counter := Counter spawn` is a send, so it is dropped.
fn actor_spawn(core: &Core) {
    module_shape(core, &["'value'=0"], "~{'increment' => 0}~");
    assert_in_order(
        core.actor_method("increment"),
        &[
            "call 'maps':'put'('value', _ASVal@",
            "{'reply', _CellReply, call 'beamtalk_actor_state':'take'()}",
        ],
        "the field write goes through the actor cell",
    );
}

/// An assigning method writes the cell once and replies with the value read
/// after the write; a reading method never writes it.
fn actor_state_mutation(core: &Core) {
    module_shape(
        core,
        &["'value'=0"],
        "~{'increment' => 0, 'getValue' => 0}~",
    );
    let increment = core.actor_method("increment");
    assert_eq!(
        increment
            .matches("call 'erlang':'put'('$bt_actor_state'")
            .count(),
        1,
        "one field write is one cell put:\n{increment}"
    );
    assert_in_order(
        increment,
        &[
            "call 'erlang':'put'('$bt_actor_state'",
            "let _CellReply = call 'maps':'get'('value'",
            "{'reply', _CellReply, call 'beamtalk_actor_state':'take'()}",
        ],
        "`^self.value` after the write reads the updated field and replies",
    );
    assert_lacks(
        core.actor_method("getValue"),
        "call 'erlang':'put'('$bt_actor_state'",
        "a pure read never writes the cell",
    );
}

/// An actor class with state and two methods: fields, methods, and the
/// assignment's value as the reply.
fn class_definition(core: &Core) {
    module_shape(
        core,
        &["'value'=0"],
        "~{'increment' => 0, 'getValue' => 0}~",
    );
    assert_in_order(
        core.actor_method("increment"),
        &[
            "let _CellReply = let _ASVal@",
            "call 'erlang':'put'('$bt_actor_state'",
            "in _ASVal@",
            "{'reply', _CellReply, call 'beamtalk_actor_state':'take'()}",
        ],
        "an assignment as the last expression replies with the assigned value",
    );
    assert_has(
        core.actor_method("getValue"),
        "let _CellReply = call 'maps':'get'('value'",
        "`^self.value` replies with the field",
    );
}

/// A block-valued binding with an empty body (`[]`, with or without
/// whitespace/newlines) is a method that replies with `Self`.
fn empty_blocks(core: &Core) {
    module_shape(
        core,
        &[],
        "~{'empty' => 0, 'emptyWithSpace' => 0, 'emptyWithNewlines' => 0}~",
    );
    for selector in ["empty", "emptyWithSpace", "emptyWithNewlines"] {
        assert_has(
            core.actor_method(selector),
            "let _CellReply = Self in",
            "an empty block body replies with `Self`",
        );
    }
}

// ---- Batch 4 ----------------------------------------------------------------

/// `numbers := [1, 2, 3, 4, 5]` is a block binding, so it is the method
/// `numbers`; its body is the comma-separated expression sequence, replying
/// with `1`. The list operations that follow in these sources are dropped
/// (their receivers and results are not literals or blocks), so the module is
/// just this method and any literal fields.
fn numbers_method(core: &Core, fields: &[&str]) {
    module_shape(core, fields, "~{'numbers' => 0}~");
    numbers_reply(core);
}

fn numbers_reply(core: &Core) {
    assert_has(
        core.actor_method("numbers"),
        "let _CellReply = 1 in {'reply', _CellReply, call 'beamtalk_actor_state':'take'()}",
        "`numbers` replies with its first element and does not touch the state",
    );
}

/// Blocks bound at the top level lose their outer brackets: a block with
/// parameters is a method of that arity, a block without is a unary method,
/// and a nested block is a closure in the reply.
fn nested_blocks(core: &Core) {
    module_shape(
        core,
        &[],
        "~{'outerBlock' => 0, 'deeplyNested' => 0, 'blockWithNested' => 1}~",
    );
    let outer = core.actor_method("outerBlock");
    assert_has(
        outer,
        "let _CellReply = fun (_x@",
        "`[[:x | x + 1]]` replies with the inner one-argument closure",
    );
    assert_has(
        core.actor_method("deeplyNested"),
        "let _CellReply = fun () -> fun () -> 42 in",
        "`[[[42]]]` replies with two nested zero-argument closures",
    );
    let with_nested = core.actor_method("blockWithNested");
    assert_in_order(
        with_nested,
        &[
            "fun (_x@",
            "let Inner@ = fun (_y@",
            "call 'erlang':'is_function'(_ValRecv@",
            "apply _ValRecv@",
        ],
        "an inner block is bound to a local and applied",
    );
    assert_in_order(
        core.function("'dispatch'/4"),
        &[
            "<'blockWithNested'> when 'true' ->",
            "apply '__method_blockWithNested'/3(",
            "<_> when 'true' -> {'reply', {'error', 'bad_arity'}, State}",
        ],
        "a call with a wrong arity replies bad_arity",
    );
}

/// Zero-argument blocks: a constant, a read of a captured field, a condition,
/// all as unary methods replying with the block body.
fn blocks_no_args(core: &Core) {
    module_shape(
        core,
        &["'outer'=10"],
        "~{'noArgs' => 0, 'captureBlock' => 0, 'condition' => 0, 'block1' => 0, 'block2' => 0, 'block3' => 0}~",
    );
    assert_has(
        core.actor_method("noArgs"),
        "let _CellReply = 42 in",
        "`[42]` replies with 42",
    );
    assert_in_order(
        core.actor_method("captureBlock"),
        &[
            "call 'maps':'get'('outer', call 'erlang':'element'(2, call 'erlang':'get'('$bt_actor_state')))",
            "call 'erlang':'+'(_BinLeft@",
        ],
        "`[outer + 5]` reads the captured field from the actor cell, then adds",
    );
    assert_in_order(
        core.actor_method("condition"),
        &[
            "call 'maps':'get'('counter', call 'erlang':'element'(2, call 'erlang':'get'('$bt_actor_state')))",
            "call 'erlang':'>'(_BinLeft@",
        ],
        "`[counter > 0]` compares the field read",
    );
    assert_has(
        core.actor_method("block1"),
        "let _CellReply = 1 in",
        "`[1]` replies with 1",
    );
}

/// `x + y * 2` parses with `*` binding tighter than `+`: the product is the
/// right operand of the sum. The sum is wrapped in a coercion `try`; the
/// product (its operand check is `is_number`) is the inner computation.
fn binary_operators(core: &Core) {
    module_shape(core, &["'x'=10", "'y'=3"], "~{'blockWithOp' => 2}~");
    assert_in_order(
        core.actor_method("blockWithOp"),
        &[
            "fun (_x@",
            "let _BinLeft@",
            "= _y@",
            "= 2 in case call 'erlang':'is_number'(_BinLeft@",
            "call 'erlang':'*'(_BinLeft@",
            "try call 'erlang':'+'(_BinLeft@",
            "'plusFromNumber:'",
        ],
        "`x + y * 2` multiplies y by 2 first, then adds it to x with number coercion",
    );
}

/// A unary message on a block parameter is an ordinary send (no inline
/// arithmetic for `negated`), in a one-argument method.
fn unary_operators(core: &Core) {
    module_shape(core, &["'counter'=0"], "~{'blockUnary' => 1}~");
    assert_in_order(
        core.actor_method("blockUnary"),
        &[
            "fun (_x@",
            "call 'beamtalk_message_dispatch':'send'(_x@",
            "'negated', [])",
        ],
        "`[:x | x negated]` sends `negated` to its parameter",
    );
}

/// Block bindings with 0, 1 and 2 parameters become methods of that arity
/// whose body is the block body; a captured field is read from the cell.
fn ws_stdlib_block(core: &Core) {
    module_shape(
        core,
        &["'counter'=0", "'outer'=10"],
        "~{'block' => 0, 'increment' => 1, 'add' => 2, 'captureBlock' => 0}~",
    );
    assert_has(
        core.actor_method("block"),
        "let _CellReply = 42 in",
        "`[42]` replies with 42",
    );
    assert_in_order(
        core.actor_method("increment"),
        &["fun (_x@", "call 'erlang':'+'(_BinLeft@"],
        "`[:x | x + 1]` is a one-argument method adding 1",
    );
    assert_in_order(
        core.actor_method("add"),
        &[
            "fun (_x@",
            ", _y@",
            ", Self, State) ->",
            "'plusFromNumber:'",
        ],
        "`[:x :y | x + y]` is a two-argument method with number coercion",
    );
    assert_in_order(
        core.actor_method("captureBlock"),
        &["call 'maps':'get'('outer', ", "call 'erlang':'+'(_BinLeft@"],
        "`[outer + 5]` reads the captured field, then adds",
    );
}

// ---- Batch 5 ----------------------------------------------------------------

/// Which top-level construct a [`Part`] names.
#[derive(Clone, Copy)]
enum Kind {
    /// A `<'selector'> when 'true' ->` clause of the actor `dispatch/4`.
    Clause,
    /// A top-level function, by its `'name'/N` head.
    Function,
}

/// A user-written method of a case: how to find it, its selector or head, and
/// the threading features its lowering must have.
type Part = (Kind, &'static str, &'static [&'static str]);

/// The threading features a lowered method can show, in the order they are
/// listed. Together they identify the threading mode a method took
/// (ADR 0111 A3): a fold or loop, a bare `_AccSt` accumulator, the map-shaped
/// `StateAcc` (`'__local__` keys), an actor cell write, or an NLR throw.
const FEATURES: &[(&str, &str)] = &[
    ("cellput", "call 'erlang':'put'('$bt_actor_state'"),
    ("foldl", "call 'lists':'foldl'"),
    ("letrec", "letrec "),
    ("localmap", "'__local__"),
    ("accst", "_AccSt"),
    ("nlr", "'$bt_nlr'"),
    ("view", "'beamtalk_actor_state':'view'"),
    ("apstate", "'beamtalk_actor_state':'put'(Self"),
];

/// Names of the [`FEATURES`] present in `text`.
fn present_features(text: &str) -> Vec<&'static str> {
    FEATURES
        .iter()
        .filter(|(_, needle)| text.contains(needle))
        .map(|(name, _)| *name)
        .collect()
}

/// For a threading-matrix case, asserts each user method's feature set by
/// name, then snapshots just those methods (option (b) of BT-6050) as
/// `{case}_codegen_methods`, so the exact lowering is still reviewable without
/// the 35-80 KB of module boilerplate around it.
fn threading(case: &str, core: &Core, parts: &[Part]) {
    let mut methods = String::new();
    for (kind, name, expected) in parts {
        let text = match kind {
            Kind::Clause => core.actor_method(name),
            Kind::Function => core.function(name),
        };
        assert_eq!(
            present_features(text),
            *expected,
            "{case}: threading features of `{name}`:\n{text}"
        );
        writeln!(methods, "== {name}\n{text}\n").expect("write to String");
    }
    snapshot_function(case, "methods", &methods);
}

const ACTOR_CONDITIONAL_FIELD_MUTATIONS_PARTS: &[Part] = &[
    (Kind::Clause, "incrementIf:", &["cellput", "apstate"]),
    (Kind::Clause, "decrementIfNot:", &["cellput", "apstate"]),
    (Kind::Clause, "setByFlag:", &["cellput", "apstate"]),
    (Kind::Clause, "setTagIfPresent:", &["apstate"]),
    (Kind::Clause, "localConditional:", &["localmap"]),
];

/// The threading case table: per case, each user method and its features.
fn threading_parts(case: &str) -> Option<&'static [Part]> {
    Some(match case {
        "actor_conditional_field_mutations" => ACTOR_CONDITIONAL_FIELD_MUTATIONS_PARTS,
        "actor_list_ops_no_mutation" => ACTOR_LIST_OPS_NO_MUTATION_PARTS,
        "foldl_bare_accumulator" => FOLDL_BARE_ACCUMULATOR_PARTS,
        "foldl_bare_accumulator_actor" => FOLDL_BARE_ACCUMULATOR_ACTOR_PARTS,
        "foldl_bare_accumulator_value" => FOLDL_BARE_ACCUMULATOR_VALUE_PARTS,
        "foldl_stateacc_fallbacks" => FOLDL_STATEACC_FALLBACKS_PARTS,
        "foldl_tuple_acc_actor" => FOLDL_TUPLE_ACC_ACTOR_PARTS,
        "letrec_direct_params_value_and_class" => LETREC_DIRECT_PARAMS_VALUE_AND_CLASS_PARTS,
        "letrec_field_write_actor" => LETREC_FIELD_WRITE_ACTOR_PARTS,
        "letrec_stateacc_fallbacks" => LETREC_STATEACC_FALLBACKS_PARTS,
        "while_true_simple" => WHILE_TRUE_SIMPLE_PARTS,
        _ => return None,
    })
}

const ACTOR_LIST_OPS_NO_MUTATION_PARTS: &[Part] = &[
    (Kind::Clause, "checkAny", &[]),
    (Kind::Clause, "checkAll", &[]),
    (Kind::Clause, "findFirst", &[]),
    (Kind::Clause, "findOrFall", &[]),
    (Kind::Clause, "countEvens", &[]),
    (Kind::Clause, "doubled", &[]),
    (Kind::Clause, "smallOnes", &[]),
    (Kind::Clause, "bigOnes", &[]),
    (Kind::Clause, "split", &[]),
    (Kind::Clause, "grouped", &[]),
    (Kind::Clause, "sumAll", &["foldl"]),
    (Kind::Clause, "selected", &[]),
    (Kind::Clause, "rejected", &[]),
    (Kind::Clause, "iterated", &[]),
    (Kind::Clause, "collected", &[]),
];
const FOLDL_BARE_ACCUMULATOR_PARTS: &[Part] = &[
    (
        Kind::Function,
        "'__method_oneLocal:'/2",
        &["foldl", "accst"],
    ),
    (
        Kind::Function,
        "'__method_twoLocals:'/2",
        &["foldl", "accst"],
    ),
    (
        Kind::Function,
        "'__method_keyed:'/2",
        &["foldl", "localmap", "accst"],
    ),
    (
        Kind::Function,
        "'__method_collecting:'/2",
        &["foldl", "localmap", "accst"],
    ),
];
const FOLDL_BARE_ACCUMULATOR_ACTOR_PARTS: &[Part] = &[
    (Kind::Clause, "oneLocal:", &["foldl", "localmap", "accst"]),
    (Kind::Clause, "closure:", &["foldl", "localmap", "accst"]),
    (Kind::Function, "'class_oneLocal:'/2", &["foldl", "accst"]),
    (Kind::Function, "'class_twoLocals:'/2", &["foldl", "accst"]),
];
const FOLDL_BARE_ACCUMULATOR_VALUE_PARTS: &[Part] = &[
    (
        Kind::Function,
        "'__method_oneLocal:'/2",
        &["foldl", "accst"],
    ),
    (
        Kind::Function,
        "'__method_readsField:'/2",
        &["foldl", "accst"],
    ),
    (
        Kind::Function,
        "'__method_twoLocals:'/2",
        &["foldl", "accst"],
    ),
    (Kind::Function, "'__method_base'/1", &[]),
    (Kind::Function, "'__method_withBase:'/2", &[]),
];
const FOLDL_STATEACC_FALLBACKS_PARTS: &[Part] = &[
    (
        Kind::Clause,
        "controlFlowMutationFallback:",
        &["cellput", "foldl", "localmap", "accst", "apstate"],
    ),
    (
        Kind::Clause,
        "destructureLastExprFallback:",
        &["foldl", "localmap", "accst"],
    ),
    (
        Kind::Clause,
        "nestedListOpInConditional:with:",
        &["foldl", "localmap", "accst"],
    ),
];
const FOLDL_TUPLE_ACC_ACTOR_PARTS: &[Part] = &[
    (Kind::Clause, "sumDo:", &["foldl", "localmap", "accst"]),
    (
        Kind::Clause,
        "countedCollect:",
        &["foldl", "localmap", "accst"],
    ),
    (
        Kind::Clause,
        "countedSelect:",
        &["foldl", "localmap", "accst"],
    ),
    (
        Kind::Clause,
        "countedReject:",
        &["foldl", "localmap", "accst"],
    ),
    (Kind::Clause, "totalInject:", &["foldl"]),
    (
        Kind::Clause,
        "firstOver:in:",
        &["foldl", "localmap", "accst"],
    ),
    (Kind::Clause, "anyOver:in:", &["foldl", "localmap", "accst"]),
    (
        Kind::Clause,
        "takeUnder:in:",
        &["foldl", "localmap", "accst"],
    ),
];
const LETREC_DIRECT_PARAMS_VALUE_AND_CLASS_PARTS: &[Part] = &[
    (
        Kind::Function,
        "'__method_countUpTo:'/2",
        &["letrec", "localmap"],
    ),
    (
        Kind::Function,
        "'__method_sumTo:'/2",
        &["letrec", "localmap"],
    ),
];
const LETREC_FIELD_WRITE_ACTOR_PARTS: &[Part] = &[
    (Kind::Clause, "sumTo:", &["cellput", "letrec", "localmap"]),
    (
        Kind::Clause,
        "countWhile:",
        &["cellput", "letrec", "localmap"],
    ),
    (
        Kind::Clause,
        "accumulateBy:",
        &["cellput", "letrec", "localmap"],
    ),
    (
        Kind::Clause,
        "sumToAdding:",
        &["cellput", "letrec", "localmap"],
    ),
    (
        Kind::Clause,
        "countWhileAdding:",
        &["cellput", "letrec", "localmap"],
    ),
    (
        Kind::Clause,
        "accumulateByAdding:",
        &["cellput", "letrec", "localmap"],
    ),
];
const LETREC_STATEACC_FALLBACKS_PARTS: &[Part] = &[
    (Kind::Clause, "bump", &["cellput"]),
    (Kind::Clause, "shouldContinue", &[]),
    (Kind::Clause, "selfSendFallback", &["letrec", "localmap"]),
    (
        Kind::Clause,
        "conditionStateEffectsFallback",
        &["cellput", "letrec", "localmap"],
    ),
    (
        Kind::Clause,
        "controlFlowMutationsFallback:",
        &["cellput", "letrec", "localmap", "apstate"],
    ),
    (
        Kind::Clause,
        "nestedListOpCrossScopeFallback:",
        &["cellput", "foldl", "letrec", "localmap", "accst"],
    ),
];
const WHILE_TRUE_SIMPLE_PARTS: &[Part] = &[
    (Kind::Clause, "test", &["letrec", "localmap"]),
    (Kind::Clause, "testLocal", &["letrec", "localmap"]),
    (Kind::Clause, "testBlockParam", &["letrec", "localmap"]),
    (
        Kind::Clause,
        "testBlockParamWhileFalse",
        &["letrec", "localmap"],
    ),
    (Kind::Clause, "testTimesRepeat", &["letrec", "localmap"]),
    (
        Kind::Clause,
        "testTimesRepeatBlockParam",
        &["letrec", "localmap"],
    ),
    (Kind::Clause, "testToDo", &["letrec", "localmap"]),
    (Kind::Clause, "testToDoBlockParam", &["letrec", "localmap"]),
];

/// BT-6011/6023: a legacy top-level block lowers in cell mode, as a method of
/// the module's actor. `self ping`-style sends and the rest below are the
/// shapes it must keep lowering to.
fn legacy_self_send(core: &Core) {
    module_shape(core, &[], "~{'ping' => 0}~");
    assert_in_order(
        core.actor_method("ping"),
        &[
            "call 'beamtalk_actor_send':'self_dispatch_cell'(Self, 'pong', [])",
            "apply '$self_send_failed'/2('pong', ",
            "{'reply', _CellReply, call 'beamtalk_actor_state':'take'()}",
        ],
        "a `self` send in a legacy block goes through the actor's own dispatch and re-raises failures",
    );
}

/// A `self` cascade sends both messages to `Self`, in order.
fn legacy_self_cascade(core: &Core) {
    module_shape(core, &[], "~{'both' => 0}~");
    assert_in_order(
        core.actor_method("both"),
        &[
            "let _Receiver@",
            "= Self in",
            "'record:', [1])",
            "'record:', [2])",
        ],
        "a legacy-block `self` cascade sends record: 1 then record: 2 to Self",
    );
}

/// `self error:` raises a `user_error` on `Self`'s class.
fn legacy_self_error(core: &Core) {
    module_shape(core, &[], "~{'fail' => 0}~");
    assert_in_order(
        core.actor_method("fail"),
        &[
            "let _Obj@",
            "= Self in",
            "call 'beamtalk_primitive':'class_of'(_Obj@",
            "call 'beamtalk_error':'new'('user_error', _Class@",
            "call 'beamtalk_error':'with_message'(",
            "call 'beamtalk_error':'raise'(",
        ],
        "a legacy-block `self error:` raises a user_error carrying the message",
    );
}

/// A `super` send resolves against the module's own class via the actor-state
/// helper.
fn legacy_super_send(core: &Core) {
    module_shape(core, &[], "~{'parent' => 0}~");
    assert_has(
        core.actor_method("parent"),
        "call 'beamtalk_actor_state':'super_send'(Self, State, 'LegacyBlockSuperSend', 'foo', [])",
        "a legacy-block `super foo` is a super_send naming the module's class",
    );
}

/// A field write whose value is control flow that itself writes a field: the
/// inner write (`b`) happens in the taken arm, then the outer (`a`) with the
/// branch's value; the non-inline fallback writes through `put(Self, ..)`.
fn legacy_cf_field_write(core: &Core) {
    module_shape(core, &[], "~{'bump' => 0}~");
    let bump = core.actor_method("bump");
    assert_in_order(
        bump,
        &[
            "let _Cond@",
            "call 'maps':'put'('b', _ASVal@",
            "<'false'> when 'true' -> 3",
            "call 'maps':'put'('a', _ASVal@",
        ],
        "the nested field write (b) lands in the true arm before the outer write (a)",
    );
    assert_has(
        bump,
        "call 'beamtalk_actor_state':'put'(Self, 'b', _ASVal@",
        "the closure fallback writes b through `put(Self, ..)`",
    );
}

/// A stored block that writes a field is a method writing the cell; calling it
/// with `value` applies it when its arity is 0 and rejects arity 1.
fn legacy_tier2_call(core: &Core) {
    module_shape(core, &[], "~{'inc' => 0, 'run' => 0}~");
    assert_in_order(
        core.actor_method("inc"),
        &[
            "call 'maps':'get'('n', ",
            "call 'erlang':'put'('$bt_actor_state'",
            "call 'maps':'put'('n', _ASVal@",
        ],
        "`inc` reads n, then writes n back through the actor cell",
    );
    assert_in_order(
        core.actor_method("run"),
        &[
            "call 'maps':'get'('inc', ",
            "call 'erlang':'is_function'(_ValRecv@",
            "apply _ValRecv@",
            "call 'beamtalk_error':'new'('stateful_block_dispatch', 'Block')",
        ],
        "`inc value` applies a 0-arity block and rejects a 1-arity block with stateful_block_dispatch",
    );
}

/// An evaluated literal block that writes a field captures the state, reads and
/// writes through `get/put(Self, ..)`, and is applied immediately.
fn legacy_tier2_literal(core: &Core) {
    module_shape(core, &[], "~{'run' => 0}~");
    assert_in_order(
        core.actor_method("run"),
        &[
            "let _ASCapture@",
            "call 'beamtalk_actor_state':'take'()",
            "call 'beamtalk_actor_state':'get'(Self, 'n', _ASCapture@",
            "call 'beamtalk_actor_state':'put'(Self, 'n', _ASVal@",
            "apply _Fun@",
        ],
        "a literal block capturing state reads and writes n via get/put and is applied at once",
    );
}

/// Only the first class in `main.bt` (`Snapshot`) is generated as functions,
/// though both classes are declared in the module attributes: the
/// `AnnotatedLocalVarDemo` methods with local type annotations never reach
/// codegen, so what this pins is the typed value class.
fn annotated_local_vars(core: &Core) {
    let attrs = attributes(core);
    assert_has(
        attrs,
        "'beamtalk_class' = [{'Snapshot', 'Value'}, {'AnnotatedLocalVarDemo', 'Value'}]",
        "both classes are declared",
    );
    assert_has(
        attrs,
        "[{{'__method_eventId', 1}, [{'type', 0, 'fun', [{'type', 0, 'product', [{'type', 0, 'map', 'any'}]}, {'type', 0, 'integer', []}]}]}]",
        "the typed `eventId -> Integer` accessor has an integer-returning spec",
    );
    assert_has(
        core.function("'new'/0"),
        "~{'$beamtalk_class' => 'Snapshot', 'eventId' => 0}~",
        "`field: eventId :: Integer = 0` is the default state",
    );
    assert_lacks(
        core.text,
        "'simpleAnnotation'/",
        "the annotated-local methods are not generated (see PR notes)",
    );
}

/// The module's exported non-boilerplate functions, in order.
fn user_exports(core: &Core) -> Vec<String> {
    let header = core
        .text
        .lines()
        .next()
        .and_then(|l| l.split_once(" ["))
        .map_or("", |(_, list)| list);
    header
        .trim_end_matches(']')
        .split(", ")
        .filter(|e| {
            ![
                "'dispatch'",
                "'has_method'",
                "'has_method_local'",
                "'superclass'",
            ]
            .iter()
            .any(|b| e.starts_with(b))
                && ![
                    "'register_class'",
                    "'__beamtalk_meta'",
                    "'module_info'",
                    "'__is_slot'",
                    // ADR 0166 §6a: every class module has it.
                    "'$handle_undefined_function'",
                ]
                .iter()
                .any(|b| e.starts_with(b))
        })
        .map(str::to_string)
        .collect()
}

/// The exports of a stdlib value-type fixture are exactly its declared
/// methods, in declaration order, and the module is a value type, not a
/// `gen_server`.
#[track_caller]
fn assert_value_type_exports(core: &Core, expected: &[&str]) {
    assert_eq!(
        user_exports(core),
        expected,
        "exported methods of the value-type module"
    );
    assert_lacks(
        core.text,
        "'behaviour' = ['gen_server']",
        "a stdlib class compiles as a value type, not a gen_server",
    );
    assert_lacks(core.text, "'init'/1 =", "no gen_server init/1");
}

/// Dictionary is a sealed `Object` value type backed by Erlang maps: `new/0`
/// is the empty map, `new/1` returns its argument, and every `@primitive`
/// method is a direct call to the module function from `dispatch/3`.
fn stdlib_dictionary(core: &Core) {
    assert_value_type_exports(
        core,
        &[
            "'new'/0",
            "'new'/1",
            "'__method_size'/1",
            "'__method_keys'/1",
            "'__method_values'/1",
            "'__method_at:'/2",
            "'__method_at:ifAbsent:'/3",
            "'__method_at:put:'/3",
            "'__method_includesKey:'/2",
            "'__method_removeKey:'/2",
            "'__method_merge:'/2",
            "'__method_keysAndValuesDo:'/2",
        ],
    );
    assert_has(
        core.function("'new'/0"),
        "~{}~",
        "`Dictionary new` is the empty map",
    );
    assert_has(
        core.function("'new'/1"),
        "InitArgs",
        "`Dictionary new:` returns its argument",
    );
    let dispatch = core.function("'dispatch'/3");
    assert_in_order(
        dispatch,
        &[
            "<'size'> when 'true' ->",
            "call 'stdlib_class_dictionary':'__method_size'(Self)",
            "<'at:'> when 'true' ->",
            "call 'stdlib_class_dictionary':'__method_at:'(Self, DispArg0)",
        ],
        "dispatch/3 maps each primitive selector to a direct module call",
    );
}

/// List is a sealed `Object` value type backed by Erlang lists: `new/0` is
/// `[]`. `indexOf:` is plain Beamtalk with a non-local return from inside a
/// fold, and it and `eachWithIndex:` carry a `nil` return spec.
fn stdlib_list(case: &str, core: &Core) {
    assert_has(
        core.function("'new'/0"),
        "[]",
        "`List new` is the empty list",
    );
    let exports = user_exports(core);
    assert_eq!(
        exports.len(),
        38,
        "List fixture exports 38 methods: {exports:?}"
    );
    for method in [
        "'__method_size'/1",
        "'__method_do:'/2",
        "'__method_collect:'/2",
        "'__method_inject:into:'/3",
        "'__method_indexOf:'/2",
    ] {
        assert!(exports.iter().any(|e| e == method), "{method} exported");
    }
    assert_value_type_exports(
        core,
        &exports.iter().map(String::as_str).collect::<Vec<_>>(),
    );
    let index_of = core.function("'__method_indexOf:'/2");
    assert_nlr_frame(
        index_of,
        "indexOf: returns from inside the fold with a non-local return",
    );
    assert_has(
        index_of,
        "call 'lists':'foldl'",
        "indexOf: folds over the list",
    );
    let attrs = attributes(core);
    assert_has(
        attrs,
        "[{{'__method_eachWithIndex:', 2}, [{'type', 0, 'fun', [{'type', 0, 'product', [{'type', 0, 'map', 'any'}, {'type', 0, 'any', []}]}, {'atom', 0, 'nil'}]}]}]",
        "a method returning nil by fallthrough has a nil spec",
    );
    // BT-7404: its `^newI` answers an index, so a `nil` spec would be wrong.
    assert_lacks(
        attrs,
        "{'__method_indexOf:', 2}",
        "a method with an early `^` has no spec for its last expression alone",
    );
    snapshot_function(
        case,
        "methods",
        &format!(
            "{}\n{}",
            index_of,
            core.function("'__method_eachWithIndex:'/2")
        ),
    );
}

/// Set is a sealed `Value` value type: `new/0` is the map with its default
/// `elements` list, and the module exports its declared methods.
fn stdlib_set(core: &Core) {
    assert_value_type_exports(
        core,
        &[
            "'new'/0",
            "'new'/1",
            // BT-6058: the unvalidated twin of `new/1`.
            "'__new_unchecked'/1",
            "'__method_size'/1",
            "'__method_isEmpty'/1",
            "'__method_includes:'/2",
            "'__method_add:'/2",
            "'__method_remove:'/2",
            "'__method_union:'/2",
            "'__method_intersection:'/2",
            "'__method_difference:'/2",
            "'__method_isSubsetOf:'/2",
            "'__method_asList'/1",
            "'__method_fromList:'/2",
            "'__method_do:'/2",
            "'__method_elements'/1",
            "'__method_withElements:'/2",
            "'class_elements:'/2",
        ],
    );
    assert_has(
        core.function("'new'/0"),
        "~{'$beamtalk_class' => 'Set', 'elements' => []}~",
        "`Set new` is the map with an empty `elements` list",
    );
    assert_has(
        attributes(core),
        "'beamtalk_class' = [{'Set', 'Value'}]",
        "Set is declared a Value class",
    );
}

/// Replaces every run of `#<N>(8,1,'integer',['unsigned'|['big']])` byte
/// segments with `<BYTES>`, so a method that builds error strings can be read
/// and snapshotted without pages of byte lists.
fn collapse_byte_lists(text: &str) -> String {
    let segment = "(8,1,'integer',['unsigned'|['big']])";
    let mut out = String::with_capacity(text.len() / 4);
    let mut rest = text;
    while let Some(i) = rest.find("#<") {
        let tail = &rest[i..];
        let digits = tail[2..].chars().take_while(char::is_ascii_digit).count();
        let after_digits = &tail[2 + digits..];
        if digits > 0 && after_digits.starts_with(&format!(">{segment}")) {
            out.push_str(&rest[..i]);
            out.push_str("<BYTES>");
            let mut run = tail;
            while let Some(r) = run.strip_prefix("#<").and_then(|r| {
                let d = r.chars().take_while(char::is_ascii_digit).count();
                r[d..]
                    .strip_prefix(&format!(">{segment}"))
                    .map(|r| r.strip_prefix(',').unwrap_or(r))
            }) {
                run = r;
            }
            rest = run;
        } else {
            out.push_str(&rest[..i + 2]);
            rest = &rest[i + 2..];
        }
    }
    out.push_str(rest);
    out
}

/// Tuple is a sealed `Object` value type backed by Erlang tuples: `new/0` is
/// `{}`, `new/1` refuses with an `instantiation_error`, and `unwrap`,
/// `unwrapOr:`, `unwrapOrElse:` are plain Beamtalk branching on `isOk`.
fn stdlib_tuple(case: &str, core: &Core) {
    assert_value_type_exports(
        core,
        &[
            "'new'/0",
            "'new'/1",
            "'__method_size'/1",
            "'__method_at:'/2",
            "'__method_isOk'/1",
            "'__method_isError'/1",
            "'__method_unwrap'/1",
            "'__method_unwrapOr:'/2",
            "'__method_unwrapOrElse:'/2",
            "'__method_asString'/1",
        ],
    );
    assert_has(
        core.function("'new'/0"),
        "{}",
        "`Tuple new` is the empty tuple",
    );
    assert_in_order(
        core.function("'new'/1"),
        &[
            "call 'beamtalk_error':'new'('instantiation_error', 'Tuple')",
            "call 'beamtalk_error':'with_selector'(Error0, 'new:')",
            "call 'beamtalk_error':'raise'(",
        ],
        "`Tuple new:` raises an instantiation_error for selector new:",
    );
    let mut methods = String::new();
    for head in [
        "'__method_unwrap'/1",
        "'__method_unwrapOr:'/2",
        "'__method_unwrapOrElse:'/2",
    ] {
        let function = core.function(head);
        assert_in_order(
            function,
            &[
                "call 'bt@stdlib@tuple':'dispatch'('isOk', [], _TTaggedRecv@",
                "case _Cond@",
                "<'true'> when 'true' ->",
            ],
            "branches on `isOk` through a tagged-receiver dispatch",
        );
        writeln!(methods, "== {head}\n{}\n", collapse_byte_lists(function))
            .expect("write to String");
    }
    assert_has(
        core.function("'__method_unwrapOrElse:'/2"),
        "'value'",
        "the fallback block is evaluated with value",
    );
    snapshot_function(case, "methods", &methods);
}
