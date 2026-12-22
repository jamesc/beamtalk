%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_message_dispatch_tests).

-moduledoc """
EUnit tests for beamtalk_message_dispatch module.

Tests unified dispatch routing for actors, class objects, and primitives.
Note: Compiled stdlib modules (bt@stdlib@integer etc.) require `just build-stdlib`.
These tests focus on routing logic that works without compiled stdlib.
""".
-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").
-include("beamtalk.hrl").
-export([init/1]).

%% ============================================================================
%% Actor dispatch tests (need bootstrap)
%% ============================================================================

actor_setup() ->
    beamtalk_test_boot:registry(),
    beamtalk_class_shadow_flags:mark_ready(),
    {ok, _} = beamtalk_bootstrap:start_link(),
    %% Bootstrap only starts pg; classes are registered by the compiled stdlib.
    beamtalk_test_boot:boot_real_stdlib('Integer'),
    ok.

actor_teardown(_) ->
    ok.

actor_test_() ->
    {setup, fun actor_setup/0, fun actor_teardown/1, [
        %% ADR 0043: sync-by-default — actor dispatch returns value directly, not a future
        {"actor dispatch returns value directly (sync)", fun actor_returns_value_directly/0},
        {"actor dispatch dead actor raises error", fun actor_dead_raises_error/0},
        {"class object dispatch returns value", fun class_object_returns_value/0}
    ]}.

actor_returns_value_directly() ->
    %% Actor sends use gen_server:call and return values directly.
    %% Use a real gen_server (test_counter) since dummy procs don't handle gen_server calls.
    {ok, Counter} = test_counter:start_link(0),
    Obj = #beamtalk_object{class = 'Counter', class_mod = test_counter, pid = Counter},
    %% Send returns the direct value, not a future
    Result = beamtalk_message_dispatch:send(Obj, 'getValue', []),
    ?assertNot(beamtalk_future:is_future(Result)),
    gen_server:stop(Counter).

actor_dead_raises_error() ->
    %% Sending to a dead actor raises an actor_dead exception.
    {ok, Counter} = test_counter:start_link(0),
    gen_server:stop(Counter),
    beamtalk_test_wait:dead(Counter),
    Obj = #beamtalk_object{class = 'Counter', class_mod = test_counter, pid = Counter},
    ?assertBtError(actor_dead, beamtalk_message_dispatch:send(Obj, 'getValue', [])).

class_object_returns_value() ->
    ClassPid = beamtalk_class_registry:whereis_class('Object'),
    ?assert(is_pid(ClassPid)),
    ClassTag = beamtalk_class_registry:class_object_tag('Object'),
    ClassMod = beamtalk_object_class:module_name(ClassPid),
    ClassObj = beamtalk_class_object:new('Object', ClassPid),
    Result = beamtalk_message_dispatch:send(ClassObj, name, []),
    ?assertEqual('Object', Result).

%% ============================================================================
%% send/4 (explicit timeout) dispatch tests
%% ============================================================================

send4_actor_succeeds_with_timeout() ->
    {ok, Counter} = test_counter:start_link(42),
    Obj = #beamtalk_object{class = 'Counter', class_mod = test_counter, pid = Counter},
    %% slowGet: sleeps 50ms; 2000ms timeout is plenty
    Result = beamtalk_message_dispatch:send(Obj, 'slowGet:', [50], 2000),
    ?assertEqual(42, Result),
    gen_server:stop(Counter).

send4_actor_timeout_raises_error() ->
    {ok, Counter} = test_counter:start_link(42),
    Obj = #beamtalk_object{class = 'Counter', class_mod = test_counter, pid = Counter},
    %% slowGet: sleeps 500ms; 50ms timeout should fail
    ?assertBtError(timeout, beamtalk_message_dispatch:send(Obj, 'slowGet:', [500], 50)),
    gen_server:stop(Counter).

send4_value_type_ignores_timeout() ->
    %% Value types have no timeout semantics — just dispatches normally
    Result = beamtalk_message_dispatch:send(2, '+', [3], 30000),
    ?assertEqual(5, Result).

perform_with_timeout_intercept_succeeds() ->
    %% perform:withArguments:timeout: is intercepted in send/3 and rewrites to send/4
    {ok, Counter} = test_counter:start_link(42),
    Obj = #beamtalk_object{class = 'Counter', class_mod = test_counter, pid = Counter},
    Result = beamtalk_message_dispatch:send(
        Obj, 'perform:withArguments:timeout:', [getValue, [], 2000]
    ),
    ?assertEqual(42, Result),
    gen_server:stop(Counter).

perform_with_timeout_intercept_times_out() ->
    {ok, Counter} = test_counter:start_link(42),
    Obj = #beamtalk_object{class = 'Counter', class_mod = test_counter, pid = Counter},
    ?assertBtError(
        timeout,
        beamtalk_message_dispatch:send(
            Obj, 'perform:withArguments:timeout:', ['slowGet:', [500], 50]
        )
    ),
    gen_server:stop(Counter).

send4_test_() ->
    {setup, fun actor_setup/0, fun actor_teardown/1, [
        {"send/4 actor succeeds with timeout", fun send4_actor_succeeds_with_timeout/0},
        {"send/4 actor timeout raises error", fun send4_actor_timeout_raises_error/0},
        {"send/4 value type ignores timeout", fun send4_value_type_ignores_timeout/0},
        {"perform:withArguments:timeout: intercept succeeds",
            fun perform_with_timeout_intercept_succeeds/0},
        {"perform:withArguments:timeout: intercept times out",
            fun perform_with_timeout_intercept_times_out/0}
    ]}.

%% ============================================================================
%% Primitive dispatch tests (no bootstrap needed)
%% ============================================================================

primitive_test_() ->
    {setup, fun actor_setup/0, fun actor_teardown/1, [
        {"primitive integer dispatch", fun primitive_integer_dispatch/0},
        {"primitive list dispatch", fun primitive_list_dispatch/0}
    ]}.

primitive_integer_dispatch() ->
    %% Integer addition via primitive dispatch path
    Result = beamtalk_message_dispatch:send(2, '+', [3]),
    ?assertEqual(5, Result).

primitive_list_dispatch() ->
    %% List size via primitive dispatch path
    Result = beamtalk_message_dispatch:send([1, 2, 3], size, []),
    ?assertEqual(3, Result).

%% ============================================================================
%% Supervisor dispatch tests (ADR 0059)
%% ============================================================================

-doc "Minimal OTP supervisor callback for dispatch tests.".
init({SupFlags, ChildSpecs}) ->
    {ok, {SupFlags, ChildSpecs}}.

-doc "Start an anonymous OTP supervisor with no children.".
anon_sup() ->
    SupFlags = #{strategy => one_for_one, intensity => 1, period => 5},
    {ok, Pid} = supervisor:start_link(?MODULE, {SupFlags, []}),
    Pid.

supervisor_is_alive_true_test() ->
    %% isAlive returns true for a running supervisor.
    SupPid = anon_sup(),
    Sup = {beamtalk_supervisor, 'TestSup', test_mod, SupPid},
    ?assertEqual(true, beamtalk_message_dispatch:send(Sup, isAlive, [])),
    gen_server:stop(SupPid).

supervisor_is_alive_false_test() ->
    %% isAlive returns false after the supervisor is stopped.
    SupPid = anon_sup(),
    gen_server:stop(SupPid),
    beamtalk_test_wait:dead(SupPid),
    Sup = {beamtalk_supervisor, 'TestSup', test_mod, SupPid},
    ?assertEqual(false, beamtalk_message_dispatch:send(Sup, isAlive, [])).

supervisor_stop_returns_nil_test() ->
    %% stop returns nil and terminates the supervisor process.
    SupPid = anon_sup(),
    Sup = {beamtalk_supervisor, 'TestSup', test_mod, SupPid},
    Result = beamtalk_message_dispatch:send(Sup, stop, []),
    ?assertEqual(nil, Result),
    beamtalk_test_wait:dead(SupPid),
    ?assertEqual(false, is_process_alive(SupPid)).

supervisor_stop_stale_handle_test() ->
    %% stop on a dead supervisor raises a structured stale_handle error (not a
    %% raw OTP exit), as the stdlib `stop` does (BT-3984).
    SupPid = anon_sup(),
    gen_server:stop(SupPid),
    beamtalk_test_wait:dead(SupPid),
    Sup = {beamtalk_supervisor, 'TestSup', test_mod, SupPid},
    ?assertBtError(stale_handle, beamtalk_message_dispatch:send(Sup, stop, [])).

supervisor_unreachable_node_test() ->
    %% BT-3984: a handle to a supervisor on a node this VM cannot reach.
    %% isAlive asks the node and raises node_down when it cannot (BT-5192; no
    %% badarg from is_process_alive/1 on a remote pid); stop raises a
    %% structured node_down, not a raw nodedown exit.
    RemotePid = beamtalk_dist_test_helper:unreachable_pid(bt3984_ghost),
    Sup = {beamtalk_supervisor, 'TestSup', test_mod, RemotePid},
    ?assertBtError(node_down, beamtalk_message_dispatch:send(Sup, isAlive, [])),
    ?assertBtError(node_down, beamtalk_message_dispatch:send(Sup, stop, [])).

%% ============================================================================
%% cast/3 dispatch tests
%% ============================================================================

cast_test_() ->
    {setup, fun actor_setup/0, fun actor_teardown/1, [
        {"cast to actor sends message", fun cast_actor_sends_message/0},
        {"cast to metaclass returns ok", fun cast_metaclass_returns_ok/0},
        {"cast to class object returns ok", fun cast_class_object_returns_ok/0},
        {"cast to dead actor returns ok", fun cast_dead_actor_returns_ok/0},
        {"cast to primitive returns ok", fun cast_primitive_returns_ok/0}
    ]}.

cast_actor_sends_message() ->
    %% Cast to a live actor should return ok (fire-and-forget)
    {ok, Counter} = test_counter:start_link(0),
    Obj = #beamtalk_object{class = 'Counter', class_mod = test_counter, pid = Counter},
    Result = beamtalk_message_dispatch:cast(Obj, increment, []),
    ?assertEqual(ok, Result),
    gen_server:stop(Counter).

cast_metaclass_returns_ok() ->
    %% Cast to a Metaclass object is silently ignored
    MetaObj = beamtalk_class_object:new_meta('Object', self()),
    ?assertEqual(ok, beamtalk_message_dispatch:cast(MetaObj, anySelector, [])).

cast_class_object_returns_ok() ->
    %% Cast to a class object is silently ignored
    ClassPid = beamtalk_class_registry:whereis_class('Object'),
    ?assert(is_pid(ClassPid)),
    ClassTag = beamtalk_class_registry:class_object_tag('Object'),
    ClassMod = beamtalk_object_class:module_name(ClassPid),
    ClassObj = beamtalk_class_object:new('Object', ClassPid),
    ?assertEqual(ok, beamtalk_message_dispatch:cast(ClassObj, name, [])).

cast_dead_actor_returns_ok() ->
    %% Cast to an actor with invalid pid is silently ignored (fire-and-forget)
    Obj = #beamtalk_object{class = 'Counter', class_mod = test_counter, pid = undefined},
    ?assertEqual(ok, beamtalk_message_dispatch:cast(Obj, increment, [])).

cast_primitive_returns_ok() ->
    %% Cast to a primitive value is silently ignored
    ?assertEqual(ok, beamtalk_message_dispatch:cast(42, '+', [1])),
    ?assertEqual(ok, beamtalk_message_dispatch:cast("hello", size, [])),
    ?assertEqual(ok, beamtalk_message_dispatch:cast([1, 2], size, [])).

%% ============================================================================
%% is_actor/1 edge cases (tested indirectly via send/cast routing)
%% ============================================================================

is_actor_edge_cases_test_() ->
    {setup, fun actor_setup/0, fun actor_teardown/1, [
        {"non-tuple receiver dispatches as primitive", fun non_tuple_as_primitive/0},
        {"wrong-size tuple dispatches as primitive", fun wrong_size_tuple_as_primitive/0},
        {"wrong-tag tuple dispatches as primitive", fun wrong_tag_tuple_as_primitive/0}
    ]}.

non_tuple_as_primitive() ->
    %% Atoms, binaries, pids — all non-tuple values route to primitive dispatch.
    %% Test with an integer (known to work via beamtalk_primitive).
    ?assertEqual(5, beamtalk_message_dispatch:send(2, '+', [3])).

wrong_size_tuple_as_primitive() ->
    %% A 3-element tuple (not 4) should NOT be treated as an actor.
    %% This goes to beamtalk_primitive:send which handles tuples.
    Result = beamtalk_message_dispatch:send({a, b, c}, size, []),
    ?assertEqual(3, Result).

wrong_tag_tuple_as_primitive() ->
    %% A 4-element tuple with wrong first element is not an actor.
    Result = beamtalk_message_dispatch:send({not_beamtalk, a, b, c}, size, []),
    ?assertEqual(4, Result).

%% ============================================================================
%% send/3 actor with invalid PID
%% ============================================================================

invalid_pid_test_() ->
    {setup, fun actor_setup/0, fun actor_teardown/1, [
        {"actor with undefined pid raises actor_dead", fun actor_undefined_pid_raises_error/0}
    ]}.

actor_undefined_pid_raises_error() ->
    %% When an actor record has a non-pid value (e.g. undefined), send/3 raises actor_dead.
    Obj = #beamtalk_object{class = 'Counter', class_mod = test_counter, pid = undefined},
    ?assertBtError(actor_dead, beamtalk_message_dispatch:send(Obj, increment, [])).

%% ============================================================================
%% send/4 supervisor timeout delegation
%% ============================================================================

send4_supervisor_test_() ->
    {setup, fun actor_setup/0, fun actor_teardown/1, [
        {"send/4 supervisor ignores timeout and delegates to send/3",
            fun send4_supervisor_delegates/0}
    ]}.

send4_supervisor_delegates() ->
    %% Supervisors dispatch via hierarchy walk (in-process); timeout is ignored.
    %% isAlive is handled directly by send/3 before hierarchy walk.
    SupPid = anon_sup(),
    Sup = {beamtalk_supervisor, 'TestSup', test_mod, SupPid},
    Result = beamtalk_message_dispatch:send(Sup, isAlive, [], 5000),
    ?assertEqual(true, Result),
    gen_server:stop(SupPid).

%% ============================================================================
%% Metaclass dispatch path
%% ============================================================================

metaclass_dispatch_test_() ->
    {setup, fun actor_setup/0, fun actor_teardown/1, [
        {"metaclass dispatches via primitive send", fun metaclass_dispatch_via_primitive/0},
        {"send/4 metaclass ignores timeout", fun send4_metaclass_ignores_timeout/0}
    ]}.

metaclass_dispatch_via_primitive() ->
    %% ADR 0036: Metaclass objects dispatch synchronously via beamtalk_primitive:send.
    %% Metaclass is a special class tag that bypasses actor gen_server dispatch.
    %% Use the real Object class pid, tagged as Metaclass so dispatch routes correctly.
    ClassPid = beamtalk_class_registry:whereis_class('Object'),
    ?assert(is_pid(ClassPid)),
    MetaObj = beamtalk_class_object:new_meta(
        beamtalk_object_class_read:class_name_safe(ClassPid), ClassPid
    ),
    %% Sending 'name' to a Metaclass-tagged object goes through primitive dispatch
    %% which calls metaclass_send_dispatch and returns the metaclass name.
    %% name is a Symbol across the whole tower, so the metaclass name is the atom
    %% 'Object class' (printString carries the "Object class" String).
    Result = beamtalk_message_dispatch:send(MetaObj, name, []),
    ?assertEqual('Object class', Result).

send4_metaclass_ignores_timeout() ->
    %% send/4 with Metaclass receiver falls through to beamtalk_primitive:send
    ClassPid = beamtalk_class_registry:whereis_class('Object'),
    ?assert(is_pid(ClassPid)),
    MetaObj = beamtalk_class_object:new_meta(
        beamtalk_object_class_read:class_name_safe(ClassPid), ClassPid
    ),
    Result = beamtalk_message_dispatch:send(MetaObj, name, [], 5000),
    ?assertEqual('Object class', Result).

%% ============================================================================
%% send/4 class object dispatch path
%% ============================================================================

send4_class_object_test_() ->
    {setup, fun actor_setup/0, fun actor_teardown/1, [
        {"send/4 class object delegates to class_send/4", fun send4_class_object_delegates/0},
        {"send/4 with undefined pid actor raises actor_dead", fun send4_invalid_pid_raises/0}
    ]}.

send4_class_object_delegates() ->
    %% send/4 on a class object delegates to beamtalk_object_class:class_send/4
    %% (`name` answers from the Class chain in the caller, so the timeout,
    %% which bounds only a class-process wait, never applies; BT-4556).
    ClassPid = beamtalk_class_registry:whereis_class('Object'),
    ?assert(is_pid(ClassPid)),
    ClassTag = beamtalk_class_registry:class_object_tag('Object'),
    ClassMod = beamtalk_object_class:module_name(ClassPid),
    ClassObj = beamtalk_class_object:new('Object', ClassPid),
    Result = beamtalk_message_dispatch:send(ClassObj, name, [], 5000),
    ?assertEqual('Object', Result).

send4_invalid_pid_raises() ->
    %% send/4 with invalid pid raises the same structured actor_dead error as send/3.
    Obj = #beamtalk_object{class = 'Counter', class_mod = test_counter, pid = undefined},
    ?assertBtError(actor_dead, beamtalk_message_dispatch:send(Obj, increment, [], 5000)).

%% ============================================================================
%% Supervisor generic method dispatch (not isAlive/stop)
%% ============================================================================

supervisor_generic_dispatch_test() ->
    %% Supervisor methods other than isAlive/stop route via hierarchy walk.
    %% Sending a selector that isn't in any ancestor class returns a DNU
    %% structured error from beamtalk_dispatch:lookup/5.
    SupPid = anon_sup(),
    Sup = {beamtalk_supervisor, 'TestSup', test_mod, SupPid},
    try
        ?assertBtError(_, beamtalk_message_dispatch:send(Sup, noSuchMethod, []))
    after
        gen_server:stop(SupPid)
    end.

%% ============================================================================
%% ADR 0116: send_number_coercion/4 — DNU hint on missing reflected
%% method for number-on-the-left arithmetic coercion.
%% ============================================================================

number_coercion_test_() ->
    {setup, fun actor_setup/0, fun actor_teardown/1, [
        {"hint added when the reflected method is genuinely absent",
            fun number_coercion_hints_missing_method/0},
        {"DNU inside a present reflected method (unrelated selector) is not rewritten",
            fun number_coercion_does_not_rewrite_inner_dnu/0},
        {"a non-DNU exception from inside send/3 passes through unchanged",
            fun number_coercion_passes_through_non_dnu/0},
        {"success case: send/3's result is returned unchanged",
            fun number_coercion_returns_result_on_success/0},
        {"3 + nil: arithmetic hint names the operator and the hook",
            fun number_coercion_hints_nil/0}
    ]}.

number_coercion_hints_missing_method() ->
    %% CoercionActor has no 'timesFromNumber:' method at all — this is the
    %% genuine "hook missing" case: does_not_understand for the exact
    %% class+selector send_number_coercion/4 was asked to send, so it gets
    %% the operator-naming hint attached.
    {ok, Pid} = test_number_coercion_actor:start_link(),
    Obj = #beamtalk_object{
        class = 'CoercionActor', class_mod = test_number_coercion_actor, pid = Pid
    },
    try
        ?assertBtErrorHint(
            does_not_understand,
            'CoercionActor',
            'timesFromNumber:',
            {beamtalk_string,
                <<"'*' cannot combine a number with CoercionActor — the right operand must be a number, or a value whose class implements 'timesFromNumber:'"/utf8>>},
            beamtalk_message_dispatch:send_number_coercion(
                Obj, 'timesFromNumber:', [5], '*'
            )
        )
    after
        gen_server:stop(Pid)
    end.

number_coercion_does_not_rewrite_inner_dnu() ->
    %% CoercionActor DOES implement 'plusFromNumber:', but its body sends an
    %% unrelated selector that itself DNUs. The selector on the propagated
    %% error ('unrelatedSelector') doesn't match the Selector argument
    %% ('plusFromNumber:'), so send_number_coercion/4 must not add a hint —
    %% confirms the class+selector match isn't over-catching.
    {ok, Pid} = test_number_coercion_actor:start_link(),
    Obj = #beamtalk_object{
        class = 'CoercionActor', class_mod = test_number_coercion_actor, pid = Pid
    },
    try
        ?assertBtErrorHint(
            does_not_understand,
            'CoercionActor',
            unrelatedSelector,
            undefined,
            beamtalk_message_dispatch:send_number_coercion(
                Obj, 'plusFromNumber:', [5], '+'
            )
        )
    after
        gen_server:stop(Pid)
    end.

number_coercion_passes_through_non_dnu() ->
    %% CoercionActor's 'divFromNumber:' is present and raises a non-DNU
    %% error (instantiation_error). send_number_coercion/4 only catches
    %% does_not_understand, so this must propagate unchanged.
    {ok, Pid} = test_number_coercion_actor:start_link(),
    Obj = #beamtalk_object{
        class = 'CoercionActor', class_mod = test_number_coercion_actor, pid = Pid
    },
    try
        ?assertBtError(
            instantiation_error,
            beamtalk_message_dispatch:send_number_coercion(
                Obj, 'divFromNumber:', [5], '/'
            )
        )
    after
        gen_server:stop(Pid)
    end.

number_coercion_returns_result_on_success() ->
    %% On success, send_number_coercion/4 returns send/3's result unchanged.
    Result = beamtalk_message_dispatch:send_number_coercion(2, '+', [3], '+'),
    ?assertEqual(5, Result).

number_coercion_hints_nil() ->
    %% `3 + nil` sends `nil plusFromNumber: 3`; UndefinedObject has no such
    %% hook, so the reworded arithmetic hint is attached (ADR 0116 addendum,
    %% decision 4).
    ?assertBtErrorHint(
        does_not_understand,
        'UndefinedObject',
        'plusFromNumber:',
        {beamtalk_string,
            <<"'+' cannot combine a number with UndefinedObject — the right operand must be a number, or a value whose class implements 'plusFromNumber:'"/utf8>>},
        beamtalk_message_dispatch:send_number_coercion(nil, 'plusFromNumber:', [3], '+')
    ).

%% ============================================================================
%% ADR 0116 addendum: send_number_comparison/4 — the comparison entry point
%% shares send_number_coercion/4's body; only the hint wording differs.
%% ============================================================================

number_comparison_test_() ->
    {setup, fun actor_setup/0, fun actor_teardown/1, [
        {"3 <= nil: comparison hint names the operator and the hook",
            fun number_comparison_hints_nil/0},
        {"hint added when the reflected comparison hook is genuinely absent",
            fun number_comparison_hints_missing_method/0},
        {"DNU inside a present comparison hook (unrelated selector) is not rewritten",
            fun number_comparison_does_not_rewrite_inner_dnu/0},
        {"a non-DNU exception from a present comparison hook passes through unchanged",
            fun number_comparison_passes_through_non_dnu/0},
        {"success case: send/3's result is returned unchanged",
            fun number_comparison_returns_result_on_success/0}
    ]}.

number_comparison_hints_nil() ->
    ?assertBtErrorHint(
        does_not_understand,
        'UndefinedObject',
        'lessOrEqualFromNumber:',
        {beamtalk_string,
            <<"'<=' cannot order a number against UndefinedObject — the right operand must be a number, or a value whose class implements 'lessOrEqualFromNumber:'"/utf8>>},
        beamtalk_message_dispatch:send_number_comparison(
            nil, 'lessOrEqualFromNumber:', [3], '<='
        )
    ).

number_comparison_hints_missing_method() ->
    %% CoercionActor has no 'lessOrEqualFromNumber:' at all.
    {ok, Pid} = test_number_coercion_actor:start_link(),
    Obj = #beamtalk_object{
        class = 'CoercionActor', class_mod = test_number_coercion_actor, pid = Pid
    },
    try
        ?assertBtErrorHint(
            does_not_understand,
            'CoercionActor',
            'lessOrEqualFromNumber:',
            {beamtalk_string,
                <<"'<=' cannot order a number against CoercionActor — the right operand must be a number, or a value whose class implements 'lessOrEqualFromNumber:'"/utf8>>},
            beamtalk_message_dispatch:send_number_comparison(
                Obj, 'lessOrEqualFromNumber:', [5], '<='
            )
        )
    after
        gen_server:stop(Pid)
    end.

number_comparison_does_not_rewrite_inner_dnu() ->
    %% 'lessThanFromNumber:' is present; its body DNUs on 'unrelatedSelector'.
    %% That DNU is not for the hook selector, so it carries no hint.
    {ok, Pid} = test_number_coercion_actor:start_link(),
    Obj = #beamtalk_object{
        class = 'CoercionActor', class_mod = test_number_coercion_actor, pid = Pid
    },
    try
        ?assertBtErrorHint(
            does_not_understand,
            'CoercionActor',
            unrelatedSelector,
            undefined,
            beamtalk_message_dispatch:send_number_comparison(
                Obj, 'lessThanFromNumber:', [5], '<'
            )
        )
    after
        gen_server:stop(Pid)
    end.

number_comparison_passes_through_non_dnu() ->
    %% 'greaterThanFromNumber:' is present and raises instantiation_error.
    {ok, Pid} = test_number_coercion_actor:start_link(),
    Obj = #beamtalk_object{
        class = 'CoercionActor', class_mod = test_number_coercion_actor, pid = Pid
    },
    try
        ?assertBtErrorHint(
            instantiation_error,
            'CoercionActor',
            'greaterThanFromNumber:',
            undefined,
            beamtalk_message_dispatch:send_number_comparison(
                Obj, 'greaterThanFromNumber:', [5], '>'
            )
        )
    after
        gen_server:stop(Pid)
    end.

number_comparison_returns_result_on_success() ->
    ?assertEqual(
        true, beamtalk_message_dispatch:send_number_comparison(2, '<', [3], '<')
    ).

%%% `perform:` answers from the caller's reference wherever a direct send is
%%% inlined by the compiler, so a remote or unreachable actor is never asked
%%% (BT-6774).

perform_inlined_selector_asks_no_actor_test() ->
    Ref = #beamtalk_object{
        class = 'Counter',
        class_mod = test_counter,
        pid = beamtalk_dist_test_helper:unreachable_pid(bt6774_ghost)
    },
    Perform = fun(Selector, Args) ->
        beamtalk_message_dispatch:send(Ref, 'perform:withArguments:', [Selector, Args])
    end,
    ?assertEqual(Ref, Perform(yourself, [])),
    ?assertEqual(beamtalk_primitive:class_of_object(Ref), Perform(class, [])),
    ?assertEqual(erlang:phash2(Ref), Perform(hash, [])),
    ?assertEqual(false, Perform(isNil, [])),
    ?assertEqual(true, Perform(notNil, [])),
    ?assertEqual(true, Perform('=:=', [Ref])),
    ?assertEqual(false, Perform('=/=', [Ref])),
    ?assertEqual(true, Perform('==', [Ref])),
    ?assertEqual(false, Perform('/=', [Ref])),
    ?assertEqual(Ref, beamtalk_message_dispatch:send(Ref, 'perform:', [yourself], 100)).

%% The Rust half, `actor_reference_selectors_drift.rs`, checks the same fixture
%% against what the compiler inlines.
every_answered_selector_in_the_fixture_asks_no_actor_test() ->
    #{<<"answered">> := Rows} = beamtalk_test_corpus:load_json_fixture([
        "runtime",
        "apps",
        "beamtalk_runtime",
        "test",
        "fixtures",
        "actor_reference_selectors_conformance.json"
    ]),
    Ref = #beamtalk_object{
        class = 'Counter',
        class_mod = test_counter,
        pid = beamtalk_dist_test_helper:unreachable_pid(bt6774_fixture)
    },
    lists:foreach(
        fun(#{<<"selector">> := Name, <<"argument">> := Kind}) ->
            Args =
                case Kind of
                    <<"none">> -> [];
                    <<"receiver">> -> [Ref];
                    <<"symbol">> -> [increment];
                    <<"block">> -> [fun() -> nil end]
                end,
            %% Asking the unreachable actor would raise.
            beamtalk_message_dispatch:send(Ref, binary_to_atom(Name), Args)
        end,
        Rows
    ).
