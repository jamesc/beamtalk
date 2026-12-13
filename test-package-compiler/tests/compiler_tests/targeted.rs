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

    /// The `<'selector'> when 'true' ->` clause of the actor `dispatch/4`
    /// function: the clause line through the line before the next clause.
    pub fn dispatch_clause(&self, selector: &str) -> &'a str {
        let dispatch = self.function("'dispatch'/4");
        let marker = format!("        <'{selector}'> when 'true' ->");
        let mut start = None;
        let mut offset = 0;
        for line in dispatch.split_inclusive('\n') {
            let bare = line.trim_end_matches('\n');
            match start {
                None if bare == marker => start = Some(offset),
                Some(s) if bare.starts_with("        <") => return &dispatch[s..offset],
                _ => {}
            }
            offset += line.len();
        }
        start.map_or_else(
            || panic!("no dispatch/4 clause for '{selector}'"),
            |s| &dispatch[s..],
        )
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

/// Runs the targeted assertions for `case`, returning `false` when the case
/// is still covered by a whole-file snapshot.
pub fn check(case: &str, core_text: &str) -> bool {
    let core = Core::new(core_text);
    match case {
        "method_lookup" => method_lookup(case, &core),
        "self_send_open_actor" => self_send_open_actor(&core),
        "self_send_sealed_class" => self_send_sealed_class(case, &core),
        "value_type_param_collision" => value_type_param_collision(case, &core),
        "value_type_multi_expr_method" => value_type_multi_expr_method(&core),
        "intrinsic_keyword" => intrinsic_keyword(case, &core),
        "if_false_if_true_inline" => if_false_if_true_inline(case, &core),
        "error_message" => error_message(&core),
        "nlr_matching_token_value_type" => nlr_value_type(&core),
        "nlr_matching_token_class_method" => nlr_class_method(&core),
        "nlr_matching_token_actor" => nlr_actor(&core),
        "workspace_binding_send" => workspace_binding_send(&core),
        "workspace_binding_cascade" => workspace_binding_cascade(&core),
        "initializing_counter" => initializing_counter(&core),
        "logging_counter" => logging_counter(&core),
        "logging_init_counter" => logging_init_counter(&core),
        "self_version_branch_context_regression" => self_version_branch_context(&core),
        "trait_flattened_value_user" => trait_flattened_value_user(&core),
        "trait_flattened_actor_user" => trait_flattened_actor_user(&core),
        "native_actor_facade" => native_actor_facade(&core),
        _ => return false,
    }
    true
}

/// `>>` on a class literal resolves at compile time to an atom; on a variable
/// receiver it resolves the evaluated receiver at run time.
fn method_lookup(case: &str, core: &Core) {
    let literal = core.function("'lookupLiteral'/1");
    assert_has(
        literal,
        "call 'beamtalk_method_resolver':'resolve'('Counter', 'increment')",
        "`Counter >> #increment` passes the class atom straight to the resolver",
    );
    let variable = core.function("'lookupVariable:'/2");
    assert_has(
        variable,
        "call 'beamtalk_method_resolver':'resolve'(_cls@",
        "`cls >> #getValue` passes the evaluated receiver variable",
    );
    assert_has(
        variable,
        ", 'getValue')",
        "the selector is the second argument",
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
    let bar = core.dispatch_clause("bar");
    assert_has(
        bar,
        "call 'beamtalk_actor_send':'self_dispatch_cell'(Self, 'foo', [])",
        "open-actor self-send goes through self_dispatch_cell",
    );
    assert_lacks(
        bar,
        "call 'self_send_open_actor':'foo'",
        "open-actor self-send is never a direct module call (subclass may override)",
    );
    assert_has(
        bar,
        "call 'beamtalk_exception_handler':'reraise'(",
        "a failed self-send re-raises with the original stacktrace",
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
    let compute = core.function("'compute:'/2");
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
    for (head, expressions) in [("'addAndDouble:'/2", 2), ("'tripleStep:with:'/3", 3)] {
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
    for head in ["'blockValue'/1", "'size'/1", "'dispatch'/3", "'dispatch'/4"] {
        assert_eq!(
            core.function(head),
            as_primitive.function(head),
            "`@intrinsic` must lower exactly like `@primitive` ({head})"
        );
    }
    // And what that lowering is: a block-valued primitive applies the
    // receiver, a named primitive delegates to the stdlib dispatch.
    assert_has(
        core.function("'blockValue'/1"),
        "call 'erlang':'apply'(Self, [])",
        "`@intrinsic blockValue` applies a 0-arity block receiver",
    );
    assert_has(
        core.function("'size'/1"),
        "call 'bt@stdlib@foo':'dispatch'('size', [], Self)",
        "`@intrinsic \"size\"` delegates to the class's stdlib dispatch",
    );
}

/// BT-4991: `ifFalse:ifTrue:` with two literal blocks lowers exactly as
/// `ifTrue:ifFalse:` with the blocks swapped; non-literal blocks keep the send.
fn if_false_if_true_inline(case: &str, core: &Core) {
    let pick = core.function("'pick:'/2");
    assert_has(
        pick,
        "<'true'> when 'true' -> 1 <'false'> when 'true' -> 2",
        "`flag ifFalse: [2] ifTrue: [1]` is an inline case: true -> 1, false -> 2",
    );
    let typed = core.function("'typed:'/2");
    assert_has(
        typed,
        "<'true'> when 'true' -> 10 <'false'> when 'true' -> 20",
        "a typed Boolean receiver lowers the same way",
    );
    let blocks = core.function("'blocks:false:true:'/4");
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
        ("'early:'/2", "'earlyCanonical:'/2"),
        ("'tail:'/2", "'tailCanonical:'/2"),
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
        let clause = core.dispatch_clause(selector);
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
    let method = core.function("'findFirstOver:in:'/3");
    assert_nlr_frame(
        method,
        "value-type NLR: token, throw, token-matched catch, re-raise",
    );
    assert_has(
        method,
        "{'$bt_nlr', _NlrToken@3, _each@7, Self}",
        "a value-type NLR carries `Self` as its state",
    );
    assert_has(
        method,
        "-> _NlrVal@17",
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
    assert_has(
        method,
        "_each@10, 'nil'})",
        "a class-method NLR carries `'nil'` as its state",
    );
}

/// ADR 0111 A3: actor NLR commits the thrown state and replies with the value.
fn nlr_actor(core: &Core) {
    let clause = core.dispatch_clause("findFirstOver:in:");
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
    let greet = core.dispatch_clause("greet");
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

/// A cascade to `Transcript` resolves the class once and sends every message
/// to that one receiver.
fn workspace_binding_cascade(core: &Core) {
    let run = core.dispatch_clause("run");
    assert_has(
        run,
        "call 'persistent_term':'get'('Transcript class static calls', ~{}~) of <~{{'class_ref', 'Transcript class'} := _ClassRef@",
        "the cascade receiver is the cached class reference",
    );
    assert_has(
        run,
        "call 'beamtalk_error':'new'('class_not_found', 'Transcript')",
        "an unresolvable class raises class_not_found",
    );
    assert_eq!(
        run.matches("'class_ref'('Transcript')").count(),
        1,
        "the cascade resolves its receiver once, not per message"
    );
    for selector in ["show:", "cr"] {
        assert_has(
            run,
            &format!("'{selector}'"),
            "each cascaded message is sent to the shared receiver",
        );
    }
}

/// BT-1417 / BT-1541: an actor with `initialize` defers it to
/// `handle_continue`; `init/1` returns `{ok, State, {continue, initialize}}`.
#[track_caller]
fn assert_initialize_deferred(core: &Core, module: &str) {
    let init = core.function("'init'/1");
    assert_has(
        init,
        "{'ok', AckState, {'continue', 'initialize'}}",
        "init/1 defers `initialize` to handle_continue",
    );
    assert_has(
        init,
        "{'ok', CleanState}",
        "a parent-helper init (`__skip_initialize__`) returns without deferring",
    );
    let cont = core.function("'handle_continue'/2");
    assert_in_order(
        cont,
        &[
            "<'initialize'> when 'true' ->",
            &format!("call 'bt@{module}':'safe_dispatch'('initialize', [], State)"),
            "{'noreply', InitCleanState}",
            "{'stop', {_InitType0, _InitReason0, _InitStack0}, _InitErrState0}",
        ],
        "handle_continue runs `initialize`, keeps its state, and stops the actor on failure",
    );
}

/// An actor that is a direct `Actor subclass:` with its own `initialize`.
fn initializing_counter(core: &Core) {
    assert_initialize_deferred(core, "initializing_counter");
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
/// has no `initialize` of its own, so `init/1` returns directly.
fn logging_counter(core: &Core) {
    let init = core.function("'init'/1");
    assert_in_order(
        init,
        &[
            "let _ParentArgs = call 'maps':'put'('__skip_initialize__', 'true', InitArgs)",
            "case call 'bt@counter':'init'(_ParentArgs) of",
            "let ChildFields = ~{",
            "call 'maps':'merge'(ParentState, ChildFields)",
            "{'ok', AckState}",
            "<{'error', Reason}> when 'true' ->",
        ],
        "parent init: call it with __skip_initialize__, merge child fields over it, propagate its error",
    );
    assert_has(
        init,
        "'logCount' => 0",
        "the child's own field is in ChildFields",
    );
    assert_lacks(
        init,
        "{'continue', 'initialize'}",
        "no own `initialize`, so nothing is deferred to handle_continue",
    );
}

/// BT-1417: parent-init merge combined with the class's own `initialize`.
fn logging_init_counter(core: &Core) {
    let init = core.function("'init'/1");
    assert_in_order(
        init,
        &[
            "case call 'bt@counter':'init'(_ParentArgs) of",
            "call 'maps':'merge'(ParentState, ChildFields)",
            "{'ok', AckState, {'continue', 'initialize'}}",
            "{'error', Reason}",
        ],
        "parent-init merge still defers the child's `initialize`",
    );
    assert_initialize_deferred(core, "logging_init_counter");
}

/// BT-3131: after `self.total := 1`, a read of `self.total` inside a later
/// loop/conditional body reads the *updated* `Self1`, not the pre-mutation
/// `Self`.
fn self_version_branch_context(core: &Core) {
    let test = core.function("'testSelfFieldReadInsideLoopAfterPriorMutation'/1");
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
    let describe = core.function("'describe'/1");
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
    let title = core.function("'title'/1");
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
    let width = core.dispatch_clause("greetingWidth");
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
    let greet = core.dispatch_clause("greet");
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
    let bump = core.dispatch_clause("bump");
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
        "call 'native_actor_facade':'spawn'(~{}~)",
        "spawn/0 delegates to spawn/1 with an empty config",
    );
    assert_lacks(
        core.text,
        "'handle_call'/3",
        "a facade is not a gen_server (the native module is)",
    );
}
