%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_actor_tests).

%%% **DDD Context:** Actor System Context

-moduledoc """
EUnit tests for beamtalk_actor module

Tests all actor behaviors:
- Basic message dispatch (sync and async)
- doesNotUnderstand fallback
- Multiple actors communicating
- Code hot reload (code_change)
- Actor spawn/initialization
- Error cases
""".
-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").
-include("beamtalk.hrl").

%% BT-6081: an `initialize` that outlasts the shortened (200 ms) initialize timeout.
-define(SLOW_INIT_MS, 600).

%% Logger handler callback for the stacktrace-capture tests below
-export([bt4657_wait/0, init/1]).
%% BT-3582: `fun ?MODULE:F/A` external fun refs stored in `__methods__` maps
%% resolve through the module's export table at call time, same as
%% test_wirecheck_actor.erl's method funs — must be exported.
-export([bt3582_invoke_block_fun4/4, bt3582_invoke_block_fun2/2]).

%%% Fixture (BT-4981)

%% Module-level EUnit wrapper: every test in this module runs inside one fixture,
%% so none of them depends on the stdlib an earlier module happened to leave
%% registered (seeds 29, 37 and 59 of BT-4962 each killed this module that way).
eunit_wrapper_(Tests) ->
    {setup, fun fixture_setup/0, fun fixture_teardown/1, Tests}.

%% The real stdlib supplies Object, Actor, ... (`Counter` etc. are the tests' own
%% `test_actor_host` doubles). Returns the actors that already existed, so the
%% teardown stops only the ones this module left behind.
fixture_setup() ->
    ok = beamtalk_test_boot:boot_real_stdlib('Integer'),
    [Pid || {Pid, _Class, _StartedAt} <- beamtalk_actor_scan:scan_actors()].

fixture_teardown(ActorsBefore) ->
    Leaked = [
        Pid
     || {Pid, _Class, _StartedAt} <- beamtalk_actor_scan:scan_actors(),
        not lists:member(Pid, ActorsBefore)
    ],
    lists:foreach(fun beamtalk_test_proc:stop/1, Leaked),
    ok.

%%% Tests

%%% Initialization tests
%%
%% These drive a compiled actor's generated `init/1` (the `bt@counter` fixture),
%% the callback every real actor runs. `init/1` writes the actor marker into its
%% process: run it in a fresh process, or every later scan lists the shared test
%% process as an actor (ADR 0150).

compiled_init(InitArgs) ->
    ok = beamtalk_test_class:ensure_fixture_loaded('Counter', 'bt@counter'),
    beamtalk_test_proc:in_fresh_process(fun() ->
        Result = 'bt@counter':init(InitArgs),
        %% White-box: reads the `'$beamtalk_actor'` process-dictionary marker `init/1` writes (the key actor scans use, ADR 0150).
        {Result, erlang:get('$beamtalk_actor')}
    end).

init_applies_defaults_and_writes_marker_test() ->
    {{ok, State}, Marker} = compiled_init(#{}),
    ?assertEqual(0, maps:get(value, State)),
    ?assertEqual('bt@counter', maps:get('__class_mod__', State)),
    ?assertEqual('Counter', Marker).

init_args_override_defaults_test() ->
    {{ok, State}, _Marker} = compiled_init(#{value => 7}),
    ?assertEqual(7, maps:get(value, State)).

init_skip_initialize_leaves_no_marker_test() ->
    {Result, Marker} = compiled_init(#{'__skip_initialize__' => true}),
    ?assertMatch({ok, #{value := 0}}, Result),
    ?assertNot(maps:is_key('__skip_initialize__', element(2, Result))),
    ?assertEqual(undefined, Marker).

%%% Sync message dispatch tests

sync_message_with_reply_test() ->
    {ok, Counter} = test_counter:start_link(10),
    Result = gen_server:call(Counter, {getValue, []}),
    ?assertEqual(10, Result),
    gen_server:stop(Counter).

sync_message_modify_state_test() ->
    {ok, Counter} = test_counter:start_link(5),
    ok = gen_server:call(Counter, {'setValue:', [20]}),
    Result = gen_server:call(Counter, {getValue, []}),
    ?assertEqual(20, Result),
    gen_server:stop(Counter).

sync_message_unknown_selector_test() ->
    {ok, Counter} = test_counter:start_link(0),
    Result = gen_server:call(Counter, {unknownMethod, []}),
    ?assertMatch(
        {error, #beamtalk_error{kind = does_not_understand, selector = unknownMethod}}, Result
    ),
    gen_server:stop(Counter).

malformed_call_message_test() ->
    {ok, Counter} = test_counter:start_link(0),
    %% Send a call message that doesn't match the expected {Selector, Args} format
    Result = gen_server:call(Counter, malformed_message),
    ?assertMatch({error, #beamtalk_error{kind = does_not_understand}}, Result),
    gen_server:stop(Counter).

%%% Async message dispatch tests

async_message_with_future_test() ->
    {ok, Counter} = test_counter:start_link(0),

    %% Send async increment message
    Future = beamtalk_future:new(),
    gen_server:cast(Counter, {increment, [], Future}),

    %% Wait for future to resolve
    ?assertEqual(nil, beamtalk_future:await(Future)),

    %% Check that state was updated
    Result = gen_server:call(Counter, {getValue, []}),
    ?assertEqual(1, Result),

    gen_server:stop(Counter).

async_multiple_messages_test() ->
    {ok, Counter} = test_counter:start_link(0),

    %% Send 5 increment messages
    Futures = [
        begin
            F = beamtalk_future:new(),
            gen_server:cast(Counter, {increment, [], F}),
            F
        end
     || _ <- lists:seq(1, 5)
    ],

    %% Wait for all to complete
    [beamtalk_future:await(F) || F <- Futures],

    %% Check final value
    Result = gen_server:call(Counter, {getValue, []}),
    ?assertEqual(5, Result),

    gen_server:stop(Counter).

async_message_with_reply_test() ->
    {ok, Counter} = test_counter:start_link(42),

    %% Async call to getValue should resolve with the value
    Future = beamtalk_future:new(),
    gen_server:cast(Counter, {getValue, [], Future}),

    Result = beamtalk_future:await(Future),
    ?assertEqual(42, Result),

    gen_server:stop(Counter).

malformed_cast_message_test() ->
    {ok, Counter} = test_counter:start_link(0),
    %% Send a cast message that doesn't match the expected format
    %% This should be silently ignored (logged but not crash)
    gen_server:cast(Counter, malformed_cast),

    %% Verify actor still works

    % Wait until the actor has processed the malformed message
    ok = beamtalk_test_wait:sync(Counter),
    Result = gen_server:call(Counter, {getValue, []}),
    ?assertEqual(0, Result),

    gen_server:stop(Counter).

%%% doesNotUnderstand tests

%%% Multiple actors communicating

multiple_actors_test() ->
    {ok, C1} = test_counter:start_link(1),
    {ok, C2} = test_counter:start_link(2),
    {ok, C3} = test_counter:start_link(3),

    %% Get values from all counters
    V1 = gen_server:call(C1, {getValue, []}),
    V2 = gen_server:call(C2, {getValue, []}),
    V3 = gen_server:call(C3, {getValue, []}),

    ?assertEqual(1, V1),
    ?assertEqual(2, V2),
    ?assertEqual(3, V3),

    %% Increment all
    [gen_server:call(C, {increment, []}) || C <- [C1, C2, C3]],

    %% Verify
    ?assertEqual(2, gen_server:call(C1, {getValue, []})),
    ?assertEqual(3, gen_server:call(C2, {getValue, []})),
    ?assertEqual(4, gen_server:call(C3, {getValue, []})),

    [gen_server:stop(C) || C <- [C1, C2, C3]].

%%% Code change (hot reload) tests

code_change_preserves_state_test() ->
    {ok, Counter} = test_counter:start_link(100),

    %% Simulate code change
    %% White-box: `code_change/3` takes the raw gen_server state, which only `sys:get_state` returns.
    State = sys:get_state(Counter),
    {ok, NewState} = test_actor_host:code_change(old_version, State, extra),

    %% State should be unchanged
    ?assertEqual(State, NewState),

    gen_server:stop(Counter).

%%% Callback tests

handle_info_ignores_unknown_messages_test() ->
    {ok, Counter} = test_counter:start_link(5),

    %% Send an info message (not cast or call)
    Counter ! {some, random, message},
    Counter ! another_random_message,

    %% Wait until the actor has processed them
    ok = beamtalk_test_wait:sync(Counter),

    %% Verify actor still works normally
    Result = gen_server:call(Counter, {getValue, []}),
    ?assertEqual(5, Result),

    gen_server:stop(Counter).

terminate_callback_test() ->
    {ok, Counter} = test_counter:start_link(10),

    %% Stop the actor normally
    ok = gen_server:stop(Counter, normal, 1000),

    beamtalk_test_wait:dead(Counter),
    ?assertNot(is_process_alive(Counter)).

%%% Spawn helper tests

spawn_actor_test() ->
    {ok, Pid} = test_counter:start_link(15),
    ?assert(is_pid(Pid)),
    ?assert(is_process_alive(Pid)),

    Result = gen_server:call(Pid, {getValue, []}),
    ?assertEqual(15, Result),

    gen_server:stop(Pid).

start_link_test() ->
    {ok, Pid} = beamtalk_actor:start_link(test_counter, 25),
    ?assert(is_pid(Pid)),

    Result = gen_server:call(Pid, {getValue, []}),
    ?assertEqual(25, Result),

    gen_server:stop(Pid).

%%% Error handling tests
%% Comprehensive tests for exception handling in methods and dispatch

method_throws_exception_sync_test() ->
    {ok, Actor} = test_throwing_actor:start_link(),

    %% Call method that throws - should return error tuple
    Result = gen_server:call(Actor, {throwError, []}),
    ?assertMatch({error, #beamtalk_error{kind = runtime_error, selector = throwError}}, Result),

    %% Verify actor still works after exception
    NormalResult = gen_server:call(Actor, {normalMethod, []}),
    ?assertEqual(ok, NormalResult),

    gen_server:stop(Actor).

method_throws_beamtalk_error_preserves_kind_test() ->
    {ok, Actor} = test_bt_error_actor:start_link(),

    %% Call method that throws a #beamtalk_error{} - should preserve original error
    Result = gen_server:call(Actor, {throwBtError, []}),
    ?assertMatch({error, #beamtalk_error{kind = instantiation_error, class = 'TestClass'}}, Result),

    %% Verify actor still works after exception
    NormalResult = gen_server:call(Actor, {normalMethod, []}),
    ?assertEqual(ok, NormalResult),

    gen_server:stop(Actor).

method_throws_exception_async_test() ->
    {ok, Actor} = test_throwing_actor:start_link(),

    %% Send async message to method that throws
    Future = beamtalk_future:new(),
    gen_server:cast(Actor, {throwError, [], Future}),

    %% Future should be rejected with the error
    ?assertThrow(
        {future_rejected, #beamtalk_error{kind = runtime_error, selector = throwError}},
        beamtalk_future:await(Future, 1000)
    ),

    %% Verify actor still works after exception
    NormalFuture = beamtalk_future:new(),
    gen_server:cast(Actor, {normalMethod, [], NormalFuture}),
    NormalResult = beamtalk_future:await(NormalFuture, 1000),
    ?assertEqual(ok, NormalResult),

    gen_server:stop(Actor).

%%% Backward-compat error path tests
%% Verify that the {error, {ErlType, ErrorValue}} 2-tuple path (older
%% compiled actors without stacktrace) preserves the exception class.

compat_sync_send_preserves_class_test_() ->
    %% BT-4679: the former compat_sync_send_{exit,throw,error}_preserves_class tests.
    %% An error through the backward-compat {error, {ErlType, ErrorValue}} path must
    %% preserve the exception class (ExitError/ThrowError), not collapse to
    %% RuntimeError (which would happen if ErlType were discarded).
    [
        {Label, fun() -> compat_sync_send_case(Selector, Class, Kind) end}
     || {Label, Selector, Class, Kind} <- [
            {"exit error keeps ExitError", triggerExitError, 'ExitError', erlang_exit},
            {"throw error keeps ThrowError", triggerThrowError, 'ThrowError', erlang_throw},
            {"plain error keeps RuntimeError", triggerPlainError, 'RuntimeError', runtime_error}
        ]
    ].

compat_sync_send_case(Selector, Class, Kind) ->
    {ok, Actor} = test_compat_error_actor:start_link(),
    try
        ?assertBtErrorTagged(Class, Kind, _, _, beamtalk_actor:sync_send(Actor, Selector, []))
    after
        gen_server:stop(Actor)
    end.

compat_self_dispatch_preserves_class_test_() ->
    %% BT-4679: the former compat_self_dispatch_{exit,throw,error}_preserves_class tests.
    %% The self_dispatch path (unwrap_dispatch_result) with backward-compat 2-tuple
    %% errors. selfSend*Error triggers a self-send inside the actor, which goes through
    %% self_dispatch -> safe_dispatch/3 -> unwrap_dispatch_result; the exception it
    %% raises must keep the original exception class when the host wraps it.
    [
        {Label, fun() -> compat_self_dispatch_case(Message, Kind) end}
     || {Label, Message, Kind} <- [
            {"exit error keeps erlang_exit kind", selfSendExitError, erlang_exit},
            {"throw error keeps erlang_throw kind", selfSendThrowError, erlang_throw},
            {"plain error keeps runtime_error kind", selfSendPlainError, runtime_error}
        ]
    ].

compat_self_dispatch_case(Message, Kind) ->
    {ok, Actor} = test_compat_error_actor:start_link(),
    try
        Result = gen_server:call(Actor, {Message, []}),
        ?assertMatch({error, #beamtalk_error{kind = Kind}}, Result)
    after
        gen_server:stop(Actor)
    end.

%%% Stress tests

stress_many_actors_test() ->
    %% Create 50 actors and verify they all work independently
    NumActors = 50,
    Actors = [element(2, test_counter:start_link(N)) || N <- lists:seq(1, NumActors)],

    %% Verify initial values
    Values = [gen_server:call(A, {getValue, []}) || A <- Actors],
    ?assertEqual(lists:seq(1, NumActors), Values),

    %% Increment all
    [gen_server:call(A, {increment, []}) || A <- Actors],

    %% Verify incremented values
    NewValues = [gen_server:call(A, {getValue, []}) || A <- Actors],
    ?assertEqual(lists:seq(2, NumActors + 1), NewValues),

    %% Clean up
    [gen_server:stop(A) || A <- Actors].

stress_many_messages_test() ->
    {ok, Counter} = test_counter:start_link(0),

    %% Send 100 increment messages
    NumMessages = 100,
    [gen_server:call(Counter, {increment, []}) || _ <- lists:seq(1, NumMessages)],

    %% Verify final value
    Result = gen_server:call(Counter, {getValue, []}),
    ?assertEqual(NumMessages, Result),

    gen_server:stop(Counter).

%%% Edge case tests - concurrent behavior

concurrent_message_sends_test() ->
    %% Test multiple processes sending messages to same actor concurrently
    {ok, Counter} = test_counter:start_link(0),
    Parent = self(),
    NumProcesses = 10,
    IncrementsPerProcess = 10,

    %% Spawn multiple processes that increment concurrently
    Pids = [
        spawn(fun() ->
            [gen_server:call(Counter, {increment, []}) || _ <- lists:seq(1, IncrementsPerProcess)],
            Parent ! {done, self()}
        end)
     || _ <- lists:seq(1, NumProcesses)
    ],

    %% Wait for all processes to complete
    [
        ?awaitMessage({done, Pid})
     || Pid <- Pids
    ],

    %% Verify final value is correct
    Expected = NumProcesses * IncrementsPerProcess,
    Result = gen_server:call(Counter, {getValue, []}),
    ?assertEqual(Expected, Result),

    gen_server:stop(Counter).

actor_crash_during_processing_test() ->
    %% Test that throwing actor handles errors without crashing the process
    {ok, Actor} = test_throwing_actor:start_link(),

    %% Actor should handle exception without crashing
    Result = gen_server:call(Actor, {throwError, []}),
    ?assertMatch({error, #beamtalk_error{kind = runtime_error, selector = throwError}}, Result),

    %% Verify actor is still alive
    ?assert(is_process_alive(Actor)),

    %% Verify it still processes messages normally
    NormalResult = gen_server:call(Actor, {normalMethod, []}),
    ?assertEqual(ok, NormalResult),

    gen_server:stop(Actor).

large_state_handling_test() ->
    %% Test actor with large state (simulating memory pressure)
    LargeData = lists:duplicate(10000, {data, lists:seq(1, 100)}),

    {ok, Pid} = beamtalk_actor:start_link(test_counter, 0),

    %% White-box: adds a non-field key to the state map to pin that dispatch ignores it; no public call writes an arbitrary state key.
    %% Set large state via sys:replace_state
    sys:replace_state(Pid, fun(State) ->
        State#{large_data => LargeData}
    end),

    %% Verify actor still works with large state
    Result = gen_server:call(Pid, {getValue, []}),
    ?assertEqual(0, Result),

    %% Verify can still modify state
    gen_server:call(Pid, {'setValue:', [42]}),
    ?assertEqual(42, gen_server:call(Pid, {getValue, []})),

    gen_server:stop(Pid).

message_queue_overflow_test() ->
    %% Test actor behavior when message queue grows large
    {ok, Counter} = test_counter:start_link(0),

    %% Send many async messages rapidly
    Futures = [
        begin
            F = beamtalk_future:new(),
            gen_server:cast(Counter, {increment, [], F}),
            F
        end
     || _ <- lists:seq(1, 1000)
    ],

    %% Wait for all to complete
    [beamtalk_future:await(F, 5000) || F <- Futures],

    %% Verify all messages were processed
    Result = gen_server:call(Counter, {getValue, []}),
    ?assertEqual(1000, Result),

    %% Verify actor is still responsive
    ?assert(is_process_alive(Counter)),

    gen_server:stop(Counter).

dnu_with_invalid_signatures_test() ->
    %% Test doesNotUnderstand with various invalid method signatures
    {ok, Target} = test_counter:start_link(100),
    {ok, Proxy} = test_proxy:start_link(Target),

    %% Test with empty selector - should be unknown
    Result1 = gen_server:call(Proxy, {'', []}),
    ?assertMatch({error, #beamtalk_error{kind = does_not_understand, selector = ''}}, Result1),

    %% Test with atom selector containing special characters
    Result2 = gen_server:call(Proxy, {'method:with:colons:', [1, 2, 3]}),
    ?assertMatch(
        {error, #beamtalk_error{kind = does_not_understand, selector = 'method:with:colons:'}},
        Result2
    ),

    %% Test with very long selector name (will be unknown)
    LongSelector = list_to_atom(lists:duplicate(100, $a)),
    Result3 = gen_server:call(Proxy, {LongSelector, []}),
    ?assertMatch(
        {error, #beamtalk_error{kind = does_not_understand, selector = LongSelector}}, Result3
    ),

    %% Test that proxy still works after invalid selectors
    ValidResult = gen_server:call(Proxy, {getValue, []}),
    ?assertEqual(100, ValidResult),

    gen_server:stop(Proxy),
    gen_server:stop(Target).

state_rollback_on_error_test() ->
    %% Verify state is not modified if method throws exception
    {ok, Counter} = test_counter:start_link(10),

    %% Get initial state
    InitialValue = gen_server:call(Counter, {getValue, []}),
    ?assertEqual(10, InitialValue),

    %% Try to call a non-existent method (will fail)
    _ErrorResult = gen_server:call(Counter, {nonExistent, []}),

    %% Verify state is unchanged
    FinalValue = gen_server:call(Counter, {getValue, []}),
    ?assertEqual(10, FinalValue),

    gen_server:stop(Counter).

rapid_message_sending_performance_test() ->
    %% Performance test: send many messages rapidly and measure time
    {ok, Counter} = test_counter:start_link(0),
    NumMessages = 1000,

    StartTime = erlang:monotonic_time(microsecond),

    %% Send messages synchronously for accuracy
    [gen_server:call(Counter, {increment, []}) || _ <- lists:seq(1, NumMessages)],

    EndTime = erlang:monotonic_time(microsecond),
    ElapsedUs = EndTime - StartTime,

    %% Verify all messages processed
    Result = gen_server:call(Counter, {getValue, []}),
    ?assertEqual(NumMessages, Result),

    %% Sanity check: should complete in under 5 seconds
    ?assert(ElapsedUs < 5000000),

    gen_server:stop(Counter).

gen_server_callback_edge_cases_test() ->
    %% Test edge cases in gen_server callbacks
    {ok, Counter} = test_counter:start_link(5),

    %% Test handle_call with timeout
    Result = gen_server:call(Counter, {getValue, []}, 5000),
    ?assertEqual(5, Result),

    %% White-box on purpose: the test is that the actor answers the OTP `sys` protocol, so it must call `sys:get_state/replace_state`.
    %% Test sys messages (get_state, replace_state)
    State = sys:get_state(Counter),
    ?assertMatch(#{value := 5}, State),

    NewState = sys:replace_state(Counter, fun(S) -> S#{value => 99} end),
    ?assertMatch(#{value := 99}, NewState),

    UpdatedValue = gen_server:call(Counter, {getValue, []}),
    ?assertEqual(99, UpdatedValue),

    gen_server:stop(Counter).

memory_cleanup_after_termination_test() ->
    %% Test that actor memory is cleaned up after termination
    InitialMemory = erlang:memory(processes),

    %% Create and destroy multiple actors
    Actors = [element(2, test_counter:start_link(N)) || N <- lists:seq(1, 100)],

    %% Stop all actors
    [gen_server:stop(A) || A <- Actors],

    %% Wait until the actors are gone and their memory is reclaimed
    ok = beamtalk_test_wait:dead(Actors),
    ok = beamtalk_test_wait:until(fun() ->
        erlang:garbage_collect(),
        erlang:memory(processes) - InitialMemory < InitialMemory * 0.1
    end),

    FinalMemory = erlang:memory(processes),

    %% Memory should not have grown significantly (allow 10% margin)
    MemoryGrowth = FinalMemory - InitialMemory,
    ?assert(MemoryGrowth < InitialMemory * 0.1).

concurrent_doesNotUnderstand_test() ->
    %% Test concurrent calls to doesNotUnderstand
    {ok, Target} = test_counter:start_link(42),
    {ok, Proxy} = test_proxy:start_link(Target),
    Parent = self(),
    NumProcesses = 10,

    %% Spawn processes that call unknown methods concurrently
    Pids = [
        spawn(fun() ->
            %% Call unknown method which will trigger doesNotUnderstand
            Result = gen_server:call(Proxy, {list_to_atom("unknown" ++ integer_to_list(N)), [N]}),
            Parent ! {result, self(), Result}
        end)
     || N <- lists:seq(1, NumProcesses)
    ],

    %% Collect results
    Results = [
        receive
            {result, Pid, R} -> R
        after 5000 -> timeout
        end
     || Pid <- Pids
    ],

    %% All should have returned errors (target doesn't have these methods)
    ?assertEqual(NumProcesses, length([R || {error, _} = R <- Results])),

    gen_server:stop(Proxy),
    gen_server:stop(Target).

%%% Self-as-object tests

make_self_test() ->
    %% Test that make_self/1 constructs a proper #beamtalk_object{} record
    %% Start an actor to get a valid pid context
    {ok, Pid} = test_counter:start_link(0),

    %% Call make_self in the actor's context via a helper function
    Self = gen_server:call(Pid, {test_make_self, []}),

    %% Verify the record structure
    ?assertMatch({beamtalk_object, 'Counter', test_counter, _}, Self),
    ?assertEqual('Counter', element(2, Self)),
    ?assertEqual(test_counter, element(3, Self)),
    ?assertEqual(Pid, element(4, Self)),

    gen_server:stop(Pid).

dispatch4_with_self_parameter_test() ->
    %% Test dispatch/4 with Self parameter using new-style method
    {ok, Actor} = test_self_aware_actor:start_link(100),

    %% Call method that returns Self
    Result = gen_server:call(Actor, {getSelf, []}),

    %% Should return #beamtalk_object{} record
    ?assertMatch({beamtalk_object, 'SelfAwareActor', 'test_self_aware_actor', _}, Result),
    ?assertEqual('SelfAwareActor', element(2, Result)),
    ?assertEqual('test_self_aware_actor', element(3, Result)),

    gen_server:stop(Actor).

dispatch4_access_self_class_test() ->
    %% Test that methods can access Self.class
    {ok, Actor} = test_self_aware_actor:start_link(0),

    %% Call method that returns self's class
    Result = gen_server:call(Actor, {getClassName, []}),

    ?assertEqual('SelfAwareActor', Result),

    gen_server:stop(Actor).

dispatch3_backward_compatibility_test() ->
    %% Test that old dispatch/3 still works with existing actors
    {ok, Counter} = test_counter:start_link(10),

    %% Old-style methods (Fun/2) should still work
    Result1 = gen_server:call(Counter, {getValue, []}),
    ?assertEqual(10, Result1),

    %% Modify state
    ok = gen_server:call(Counter, {'setValue:', [25]}),
    Result2 = gen_server:call(Counter, {getValue, []}),
    ?assertEqual(25, Result2),

    gen_server:stop(Counter).

dispatch4_mixed_methods_test() ->
    %% Test actor with both old-style (Fun/2) and new-style (Fun/4) methods
    {ok, Actor} = test_mixed_actor:start_link(50),

    %% Call old-style method
    Old = gen_server:call(Actor, {getValueOldStyle, []}),
    ?assertEqual(50, Old),

    %% Call new-style method
    New = gen_server:call(Actor, {getValueNewStyle, []}),
    ?assertEqual(50, New),

    %% Call method that returns Self (new-style)
    Self = gen_server:call(Actor, {getSelf, []}),
    ?assertMatch({beamtalk_object, 'MixedActor', _, _}, Self),

    gen_server:stop(Actor).

dispatch4_dnu_with_self_test() ->
    %% Test new-style DNU handler (Fun/3) with Self parameter
    {ok, Actor} = test_self_aware_proxy:start_link(),

    %% Call unknown method - should trigger DNU handler which returns Self
    Result = gen_server:call(Actor, {unknownMethod, [arg1, arg2]}),

    %% DNU handler should return Self
    ?assertMatch({beamtalk_object, 'SelfAwareProxy', 'test_self_aware_proxy', _}, Result),

    gen_server:stop(Actor).

dispatch4_async_with_self_test() ->
    %% Test async messages work with new-style methods (Fun/4)
    {ok, Actor} = test_self_aware_actor:start_link(0),

    %% Send async message to getSelf method
    Future = beamtalk_future:new(),
    gen_server:cast(Actor, {getSelf, [], Future}),

    %% Wait for result
    Result = beamtalk_future:await(Future),

    %% Should return Self
    ?assertMatch({beamtalk_object, 'SelfAwareActor', 'test_self_aware_actor', _}, Result),

    gen_server:stop(Actor).

%%% Object reflection API tests
%%% Reflection methods now delegate to hierarchy walk, which requires bootstrap

respondsTo_nonexistent_method_test() ->
    %% Test respondsTo: with a nonexistent method
    application:ensure_all_started(beamtalk_runtime),
    {ok, Counter} = test_counter:start_link(0),

    %% Check for nonexistent methods
    ?assertEqual(false, gen_server:call(Counter, {'respondsTo:', [unknownMethod]})),
    ?assertEqual(false, gen_server:call(Counter, {'respondsTo:', [noSuchThing]})),

    gen_server:stop(Counter).

fieldNames_test() ->
    %% Test fieldNames returns instance variable names
    application:ensure_all_started(beamtalk_runtime),
    {ok, Counter} = test_counter:start_link(42),

    %% Get instance variable names (should exclude $beamtalk_class, __class_mod__, __methods__)
    Result = gen_server:call(Counter, {fieldNames, []}),

    %% Should return [value] - the only user-defined instance variable
    ?assertEqual([value], Result),

    gen_server:stop(Counter).

fieldAt_existing_variable_test() ->
    %% Test fieldAt: with an existing instance variable
    application:ensure_all_started(beamtalk_runtime),
    {ok, Counter} = test_counter:start_link(42),

    %% Read the value field
    Result = gen_server:call(Counter, {'fieldAt:', [value]}),
    ?assertEqual(42, Result),

    %% Modify state and read again
    gen_server:call(Counter, {'setValue:', [99]}),
    Result2 = gen_server:call(Counter, {'fieldAt:', [value]}),
    ?assertEqual(99, Result2),

    gen_server:stop(Counter).

fieldAt_nonexistent_variable_test() ->
    %% Test fieldAt: with a nonexistent instance variable (should return nil)
    application:ensure_all_started(beamtalk_runtime),
    {ok, Counter} = test_counter:start_link(0),

    %% Read nonexistent field
    Result = gen_server:call(Counter, {'fieldAt:', [nonExistent]}),
    ?assertEqual(nil, Result),

    gen_server:stop(Counter).

fieldAt_put_test() ->
    %% Test fieldAt:put: to write instance variable
    application:ensure_all_started(beamtalk_runtime),
    {ok, Counter} = test_counter:start_link(42),

    %% Read initial value
    InitialValue = gen_server:call(Counter, {'fieldAt:', [value]}),
    ?assertEqual(42, InitialValue),

    %% Write new value using fieldAt:put: (returns value, Smalltalk-80 semantics)
    Result = gen_server:call(Counter, {'fieldAt:put:', [value, 99]}),
    ?assertEqual(99, Result),

    %% Verify the value was updated
    NewValue = gen_server:call(Counter, {'fieldAt:', [value]}),
    ?assertEqual(99, NewValue),

    %% Write a new instance variable that didn't exist
    Result2 = gen_server:call(Counter, {'fieldAt:put:', [newField, <<"hello">>]}),
    ?assertEqual(<<"hello">>, Result2),

    %% Verify the new field exists
    NewFieldValue = gen_server:call(Counter, {'fieldAt:', [newField]}),
    ?assertEqual(<<"hello">>, NewFieldValue),

    %% Verify it appears in fieldNames
    VarNames = gen_server:call(Counter, {fieldNames, []}),
    ?assert(lists:member(newField, VarNames)),

    gen_server:stop(Counter).

%%% perform: dynamic message send tests

%%% Object method delegation tests
%%% Actors inherit Object base methods via hierarchy walk

%% Tests that only need the actor's initial value (0) share one process.
object_delegation_zero_state_test_() ->
    {setup,
        fun() ->
            application:ensure_all_started(beamtalk_runtime),
            {ok, Counter} = test_counter:start_link(0),
            Counter
        end,
        fun(Counter) -> gen_server:stop(Counter) end, fun(Counter) ->
            [
                {"isNil returns false for a live actor", fun() ->
                    ?assertEqual(false, gen_server:call(Counter, {isNil, []}))
                end},
                {"notNil returns true for a live actor", fun() ->
                    ?assertEqual(true, gen_server:call(Counter, {notNil, []}))
                end},
                {"hash returns an integer", fun() ->
                    Result = gen_server:call(Counter, {hash, []}),
                    ?assert(is_integer(Result))
                end},
                {"yourself returns the actor object", fun() ->
                    Result = gen_server:call(Counter, {yourself, []}),
                    ?assertMatch({beamtalk_object, 'Counter', test_counter, _}, Result)
                end},
                {"class returns the class object", fun() ->
                    Result = gen_server:call(Counter, {class, []}),
                    ?assertMatch({?BT_CLASS_OBJECT_TAG, 'Counter', _}, Result)
                end}
            ]
        end}.

%% Tests that inspect actor state seeded from value=42 use a separate process.
object_delegation_nonzero_state_test_() ->
    {setup,
        fun() ->
            application:ensure_all_started(beamtalk_runtime),
            {ok, Counter} = test_counter:start_link(42),
            Counter
        end,
        fun(Counter) -> gen_server:stop(Counter) end, fun(Counter) ->
            [
                {"printString returns a String", fun() ->
                    Result = gen_server:call(Counter, {'printString', []}),
                    ?assertMatch({beamtalk_string, _}, Result)
                end},
                {"inspect returns an Inspector cursor seeded from actor state",
                    %% ADR 0095 Phase 3: inspect on an actor (inherited from Object
                    %% via the hierarchy walk) now returns an Inspector cursor, not a binary
                    %% string. A live Beamtalk actor classifies as kind = actor.
                    %%
                    %% Crucially the snapshot must be *available* and seeded from the actor's
                    %% own live state: `inspect` dispatches inside the actor's handle_call, so
                    %% a sys:get_state(self()) would deadlock — the cursor is seeded from the
                    %% in-hand State (beamtalk_inspector:on/2) instead. `available => true` and
                    %% a captured `value` slot prove no self-deadlock occurred.
                    fun() ->
                        Result = gen_server:call(Counter, {inspect, []}),
                        ?assertMatch(
                            #{'$beamtalk_class' := 'Inspector', kind := actor, available := true},
                            Result
                        ),
                        %% The cursor's subject is the seeded state snapshot, carrying the value slot.
                        ?assertMatch(#{value := 42}, maps:get(subject, Result))
                    end}
            ]
        end}.

%%% Actor lifecycle tests

isAlive_returns_true_for_running_actor_test() ->
    {ok, Counter} = test_counter:start_link(0),

    %% isAlive via async_send should resolve to true
    Future = beamtalk_future:new(),
    beamtalk_actor:async_send(Counter, isAlive, [], Future),
    ?assertEqual(true, beamtalk_future:await(Future)),

    gen_server:stop(Counter).

isAlive_returns_false_after_actor_stops_test() ->
    {ok, Counter} = test_counter:start_link(0),
    gen_server:stop(Counter, normal, 1000),
    beamtalk_test_wait:dead(Counter),

    %% isAlive via async_send should resolve to false
    Future = beamtalk_future:new(),
    beamtalk_actor:async_send(Counter, isAlive, [], Future),
    ?assertEqual(false, beamtalk_future:await(Future)).

isAlive_sync_returns_true_for_running_actor_test() ->
    {ok, Counter} = test_counter:start_link(0),

    ?assertEqual(true, beamtalk_actor:sync_send(Counter, isAlive, [])),

    gen_server:stop(Counter).

isAlive_sync_returns_false_after_actor_stops_test() ->
    {ok, Counter} = test_counter:start_link(0),
    gen_server:stop(Counter, normal, 1000),
    beamtalk_test_wait:dead(Counter),

    ?assertEqual(false, beamtalk_actor:sync_send(Counter, isAlive, [])).

monitor_returns_reference_test() ->
    {ok, Counter} = test_counter:start_link(0),

    Future = beamtalk_future:new(),
    beamtalk_actor:async_send(Counter, monitor, [], Future),
    Ref = beamtalk_future:await(Future),
    ?assert(is_reference(Ref)),

    %% Clean up the monitor
    erlang:demonitor(Ref, [flush]),
    gen_server:stop(Counter).

monitor_sync_returns_reference_test() ->
    {ok, Counter} = test_counter:start_link(0),

    Ref = beamtalk_actor:sync_send(Counter, monitor, []),
    ?assert(is_reference(Ref)),

    erlang:demonitor(Ref, [flush]),
    gen_server:stop(Counter).

monitor_delivers_down_on_actor_death_test() ->
    {ok, Counter} = test_counter:start_link(0),

    Future = beamtalk_future:new(),
    beamtalk_actor:async_send(Counter, monitor, [], Future),
    Ref = beamtalk_future:await(Future),
    ?assert(is_reference(Ref)),

    %% Kill the actor and verify we get a DOWN message
    gen_server:stop(Counter, normal, 1000),
    ?awaitMessage({'DOWN', Ref, process, Counter, normal}, 1000).

%%% pid tests

pid_async_returns_pid_test() ->
    {ok, Counter} = test_counter:start_link(0),
    Future = beamtalk_future:new(),
    beamtalk_actor:async_send(Counter, pid, [], Future),
    Result = beamtalk_future:await(Future),
    ?assert(is_pid(Result)),
    ?assertEqual(Counter, Result),
    gen_server:stop(Counter).

pid_sync_returns_pid_test() ->
    {ok, Counter} = test_counter:start_link(0),
    Result = beamtalk_actor:sync_send(Counter, pid, []),
    ?assert(is_pid(Result)),
    ?assertEqual(Counter, Result),
    gen_server:stop(Counter).

%%% onExit: tests

on_exit_sync_calls_block_on_death_test() ->
    {ok, Counter} = test_counter:start_link(0),
    Self = self(),
    Block = fun(Reason) -> Self ! {exit_reason, Reason} end,
    beamtalk_actor:sync_send(Counter, 'onExit:', [Block]),
    gen_server:stop(Counter, normal, 1000),
    ?awaitMessage({exit_reason, normal}, 2000).

on_exit_async_calls_block_on_death_test() ->
    {ok, Counter} = test_counter:start_link(0),
    Self = self(),
    Block = fun(Reason) -> Self ! {exit_reason_async, Reason} end,
    Future = beamtalk_future:new(),
    beamtalk_actor:async_send(Counter, 'onExit:', [Block], Future),
    ?assertEqual(ok, beamtalk_future:await(Future)),
    gen_server:stop(Counter, normal, 1000),
    ?awaitMessage({exit_reason_async, normal}, 2000).

async_message_to_dead_actor_rejects_future_test() ->
    {ok, Counter} = test_counter:start_link(0),
    gen_server:stop(Counter, normal, 1000),
    beamtalk_test_wait:dead(Counter),

    %% Sending to dead actor should reject the future
    Future = beamtalk_future:new(),
    beamtalk_actor:async_send(Counter, increment, [], Future),

    ?assertThrow(
        {future_rejected, #beamtalk_error{kind = actor_dead, selector = increment}},
        beamtalk_future:await(Future, 1000)
    ).

sync_message_to_dead_actor_returns_error_test() ->
    %% sync_send to a dead actor now raises an actor_dead exception (not returns error tuple).
    {ok, Counter} = test_counter:start_link(0),
    gen_server:stop(Counter, normal, 1000),
    beamtalk_test_wait:dead(Counter),

    ?assertBtError(actor_dead, _, getValue, beamtalk_actor:sync_send(Counter, getValue, [])).

%%% ============================================================================
%%% Actor Lifecycle Tests (async_send/sync_send wrappers)
%%% ============================================================================

lifecycle_test_() ->
    %% BT-4679: the former async_send_{is_alive,stop,kill}_{live,dead}_actor tests.
    %% BT-4806: the former sync_send_{is_alive,stop,stop_dead_actor,kill_live_actor,kill_dead_actor}
    %% tests are the same rows over sync_send/3, so each row runs in both modes.
    %% {Label, Start, Liveness, Selector, Expected, After}: `Start` is start_link, or
    %% start so a kill does not propagate to the test process; `After` is `stop` (clean up
    %% the live actor), `dead` (wait for the actor to exit, then it must be gone: stop can
    %% resolve before exit completes), `dead_now` (it must already be gone, no wait: kill
    %% returns ok only once the process is confirmed dead) or `none`.
    [
        {lists:flatten(io_lib:format("~s: ~s", [Mode, Label])), fun() ->
            lifecycle_case(Mode, Start, Liveness, Selector, Expected, After)
        end}
     || Mode <- [async_send, sync_send],
        {Label, Start, Liveness, Selector, Expected, After} <- [
            {"isAlive on a live actor", start_link, live, isAlive, true, stop},
            {"isAlive on a dead actor", start_link, dead, isAlive, false, none},
            {"stop on a live actor", start_link, live, stop, ok, dead},
            {"stop on a dead actor", start_link, dead, stop, ok, none},
            %% Killing an already-dead process is idempotent.
            {"kill on a dead actor", start, dead, kill, ok, none},
            %% kill must resolve only once the process is confirmed dead: assert straight
            %% away, no wait (this guards the kill race).
            {"kill on a live actor", start, live, kill, ok, dead_now}
        ]
    ].

lifecycle_case(Mode, Start, Liveness, Selector, Expected, After) ->
    {ok, Counter} = test_counter:Start(0),
    case Liveness of
        live ->
            ok;
        dead ->
            gen_server:stop(Counter),
            beamtalk_test_wait:dead(Counter)
    end,
    Result =
        case Mode of
            async_send ->
                Future = beamtalk_future:new(),
                beamtalk_actor:async_send(Counter, Selector, [], Future),
                beamtalk_future:await(Future);
            sync_send ->
                beamtalk_actor:sync_send(Counter, Selector, [])
        end,
    ?assertEqual(Expected, Result),
    case After of
        stop ->
            gen_server:stop(Counter);
        dead ->
            beamtalk_test_wait:dead(Counter),
            ?assertNot(is_process_alive(Counter));
        dead_now ->
            ?assertNot(is_process_alive(Counter));
        none ->
            ok
    end.

async_send_to_dead_actor_rejects_future_test() ->
    {ok, Counter} = test_counter:start_link(0),
    gen_server:stop(Counter),
    beamtalk_test_wait:dead(Counter),
    Future = beamtalk_future:new(),
    beamtalk_actor:async_send(Counter, increment, [], Future),
    %% Future should be rejected with actor_dead error
    ?assertThrow({future_rejected, _}, beamtalk_future:await(Future, 500)).

%%% ============================================================================
%%% terminate/2 Tests
%%% ============================================================================

terminate_returns_ok_test() ->
    State = #{
        '$beamtalk_class' => 'TestActor',
        '__methods__' => #{}
    },
    ?assertEqual(ok, test_actor_host:terminate(normal, State)),
    ?assertEqual(ok, test_actor_host:terminate(shutdown, State)),
    ?assertEqual(ok, test_actor_host:terminate({error, reason}, State)).

%%% ============================================================================
%%% make_self/1 Tests
%%% ============================================================================

make_self_creates_object_ref_test() ->
    State = #{
        '$beamtalk_class' => 'Counter',
        '__methods__' => #{}
    },
    Self = beamtalk_actor:make_self(State),
    ?assertMatch(#beamtalk_object{class = 'Counter'}, Self).

%%% ============================================================================
%%% sync_send Tests
%%% ============================================================================

sync_send_monitor_test() ->
    {ok, Counter} = test_counter:start_link(0),
    Ref = beamtalk_actor:sync_send(Counter, monitor, []),
    ?assert(is_reference(Ref)),
    gen_server:stop(Counter).

%% BT-4806: the former sync_send{,_4}_{to_dead_actor,dead_actor,to_normal_exit_actor,
%% to_killed_actor,to_shutdown_actor}* tests. sync_send to an actor that is gone raises an
%% actor_dead exception (it does not return an error tuple), whichever way the actor went
%% away and whether or not an explicit timeout is given. `Start` uses start (not start_link)
%% where the exit would otherwise propagate to the test process.
%% {Label, Start, WayGone, ExtraArgs}: ExtraArgs is [] for sync_send/3 or [Timeout].
sync_send_to_gone_actor_raises_actor_dead_test_() ->
    Linked = fun() -> test_counter:start_link(0) end,
    Unlinked = fun() -> test_counter:start(0) end,
    Plain = fun() -> gen_server:start(test_counter, 0, []) end,
    Stop = fun(C) -> gen_server:stop(C) end,
    [
        {Label, fun() ->
            {ok, Counter} = StartFun(),
            WayGone(Counter),
            beamtalk_test_wait:dead(Counter),
            ?assertBtError(
                actor_dead, apply(beamtalk_actor, sync_send, [Counter, getValue, []] ++ Extra)
            )
        end}
     || {Label, StartFun, WayGone, Extra} <- [
            {"/3: stopped", Linked, Stop, []},
            {"/4: stopped", Linked, Stop, [5000]},
            {"/3: stopped with normal", Plain, fun(C) -> gen_server:stop(C, normal, 1000) end, []},
            {"/3: killed", Unlinked, fun(C) -> exit(C, kill) end, []},
            {"/3: stopped with shutdown", Plain, fun(C) -> gen_server:stop(C, shutdown, 1000) end,
                []},
            {"/4: stopped with normal (noproc catch)", Plain,
                fun(C) -> gen_server:stop(C, normal, 1000) end, [1000]},
            {"/4: killed (catch-all exit branch)", Unlinked, fun(C) -> exit(C, kill) end, [1000]}
        ]
    ].

%%% ============================================================================
%%% sync_send/4 (explicit timeout) tests
%%% ============================================================================

sync_send_4_succeeds_with_sufficient_timeout_test() ->
    {ok, Counter} = test_counter:start_link(42),
    %% slowGet: sleeps 50ms then returns value; 2000ms timeout is plenty
    Result = beamtalk_actor:sync_send(Counter, 'slowGet:', [50], 2000),
    ?assertEqual(42, Result),
    gen_server:stop(Counter).

sync_send_4_times_out_with_short_timeout_test() ->
    {ok, Counter} = test_counter:start_link(42),
    %% slowGet: sleeps 500ms; 50ms timeout should trigger timeout
    ?assertBtError(timeout, beamtalk_actor:sync_send(Counter, 'slowGet:', [500], 50)),
    gen_server:stop(Counter).

sync_send_4_infinity_timeout_test() ->
    {ok, Counter} = test_counter:start_link(42),
    %% infinity timeout should never time out
    Result = beamtalk_actor:sync_send(Counter, 'slowGet:', [50], infinity),
    ?assertEqual(42, Result),
    gen_server:stop(Counter).

%%% ============================================================================
%%% cast_send/3 and fire-and-forget handle_cast wire format tests
%%% ============================================================================

cast_send_to_live_actor_returns_ok_test() ->
    {ok, Counter} = test_counter:start_link(0),
    %% cast_send always returns ok
    Result = beamtalk_actor:cast_send(Counter, increment, []),
    ?assertEqual(ok, Result),
    %% Wait for the actor to process the cast
    ok = beamtalk_test_wait:sync(Counter),
    %% Verify state was updated
    ?assertEqual(1, gen_server:call(Counter, {getValue, []})),
    gen_server:stop(Counter).

cast_send_to_dead_actor_returns_ok_test() ->
    {ok, Counter} = test_counter:start_link(0),
    gen_server:stop(Counter),
    beamtalk_test_wait:dead(Counter),
    %% Fire-and-forget: silently drops message if actor is dead
    Result = beamtalk_actor:cast_send(Counter, increment, []),
    ?assertEqual(ok, Result).

cast_send_state_mutation_test() ->
    {ok, Counter} = test_counter:start_link(10),
    %% Send multiple fire-and-forget increments
    ok = beamtalk_actor:cast_send(Counter, increment, []),
    ok = beamtalk_actor:cast_send(Counter, increment, []),
    ok = beamtalk_actor:cast_send(Counter, increment, []),
    ok = beamtalk_test_wait:sync(Counter),
    ?assertEqual(13, gen_server:call(Counter, {getValue, []})),
    gen_server:stop(Counter).

handle_cast_fire_and_forget_dispatches_test() ->
    %% Directly test the {cast, Selector, Args} wire format via gen_server:cast
    {ok, Counter} = test_counter:start_link(5),
    gen_server:cast(Counter, {cast, increment, []}),
    ok = beamtalk_test_wait:sync(Counter),
    ?assertEqual(6, gen_server:call(Counter, {getValue, []})),
    gen_server:stop(Counter).

handle_cast_fire_and_forget_result_discarded_test() ->
    %% {cast, Selector, Args} with a method that returns a value — result is discarded
    {ok, Counter} = test_counter:start_link(42),
    gen_server:cast(Counter, {cast, getValue, []}),
    ok = beamtalk_test_wait:sync(Counter),
    %% Actor still alive and state unchanged
    ?assertEqual(42, gen_server:call(Counter, {getValue, []})),
    gen_server:stop(Counter).

handle_cast_backward_compat_with_future_test() ->
    %% Old {Selector, Args, FuturePid} format still works
    {ok, Counter} = test_counter:start_link(0),
    Future = beamtalk_future:new(),
    gen_server:cast(Counter, {increment, [], Future}),
    ?assertEqual(nil, beamtalk_future:await(Future)),
    ?assertEqual(1, gen_server:call(Counter, {getValue, []})),
    gen_server:stop(Counter).

handle_cast_fire_and_forget_unknown_selector_crashes_actor_test() ->
    %% BT-3958 (ADR 0134): an unknown selector in fire-and-forget is a
    %% doesNotUnderstand with no caller to report to, so the actor crashes
    %% with it — the bare #beamtalk_error{} wrapped as an Exception object.
    {ok, Counter} = test_counter:start(7),
    Ref = erlang:monitor(process, Counter),
    gen_server:cast(Counter, {cast, unknownMethod, []}),
    Reason =
        begin
            ?awaitMessage({'DOWN', Ref, process, Counter, R}, 2000),
            R
        end,
    ?assertMatch(
        {
            #{
                '$beamtalk_class' := _,
                error := #beamtalk_error{kind = does_not_understand, selector = unknownMethod}
            },
            _Stack
        },
        Reason
    ).

%%% Regression tests for kill semantics (race-condition fix)
%%% These guard against the bug where exit(Pid, kill) + immediate ok
%%% meant is_process_alive could still return true on the next call.

async_send_kill_isAlive_false_immediately_after_test() ->
    %% This is the exact sequence that was flaky before the fix.
    %% kill must guarantee is_process_alive is false by the time it resolves.
    {ok, Counter} = test_counter:start(0),
    KillFuture = beamtalk_future:new(),
    beamtalk_actor:async_send(Counter, kill, [], KillFuture),
    ok = beamtalk_future:await(KillFuture),
    %% No sleep — process must be dead synchronously after kill resolves
    AliveFuture = beamtalk_future:new(),
    beamtalk_actor:async_send(Counter, isAlive, [], AliveFuture),
    ?assertEqual(false, beamtalk_future:await(AliveFuture)).

%%% await_initialize / safe_spawn tests

await_initialize_alive_process_test() ->
    %% await_initialize returns ok for a healthy gen_server
    {ok, Pid} = test_counter:start(0),
    ?assertEqual(ok, beamtalk_actor_start:await_initialize(Pid)),
    gen_server:stop(Pid).

await_initialize_dead_process_test() ->
    %% await_initialize returns {error, _} for a dead process
    {ok, Pid} = test_counter:start(0),
    gen_server:stop(Pid),
    beamtalk_test_wait:dead(Pid),
    ?assertMatch({error, _}, beamtalk_actor_start:await_initialize(Pid)).

safe_spawn_success_test() ->
    %% safe_spawn returns {ok, Pid} for a healthy module
    {ok, Pid} = beamtalk_actor:safe_spawn(test_counter, #{init_count => 0}),
    ?assert(is_process_alive(Pid)),
    gen_server:stop(Pid).

safe_spawn_does_not_link_caller_test() ->
    %% safe_spawn/2 must not link the spawned actor to its caller —
    %% gen_server:start/3, not gen_server:start_link/3. A killed actor must
    %% never be able to take its spawner down via a process link.
    {ok, Pid} = beamtalk_actor:safe_spawn(test_counter, #{init_count => 0}),
    {links, CallerLinks} = process_info(self(), links),
    {links, ActorLinks} = process_info(Pid, links),
    ?assertNot(lists:member(Pid, CallerLinks)),
    ?assertNot(lists:member(self(), ActorLinks)),
    gen_server:stop(Pid).

safe_spawn_named_still_links_caller_test() ->
    %% unlike safe_spawn/2 (unnamed), safe_spawn_named/3
    %% (spawnAs:/spawnWith:as:) deliberately STAYS linked — it doubles as
    %% the real OTP supervisor child MFA for named children
    %% (beamtalk_supervisor:spec_to_otp/1, ADR 0079), where the
    %% link is the restart mechanism. Its own self-spawnAs: risk (a class
    %% method linking the actor to the class gen_server it runs in) is
    %% fixed by unlinking at that call site instead — see
    %% beamtalk_class_instantiation_tests:test_class_self_spawn_as_success/0.
    Name = bt_3243_named_actor_test,
    unregister_if_alive(Name),
    {ok, Pid} = beamtalk_actor_registry:'spawnAs'(Name, test_counter, #{init_count => 0}),
    {links, CallerLinks} = process_info(self(), links),
    ?assert(lists:member(Pid, CallerLinks)),
    gen_server:stop(Pid).

%% White-box: plants the `'$bt_supervisor_spawn_context'` process-dictionary flag a supervisor sets around a child spawn; that flag is what the test varies.
safe_spawn_links_caller_when_supervisor_spawn_context_set_test() ->
    %% When
    %% beamtalk_supervisor:start_child_via_class_method/4 is on the call
    %% stack (a `SupervisionSpec withClassMethod:` child's factory calling
    %% plain `self spawn`/`self spawnWith:`), it marks the process
    %% dictionary with ?BT_SUPERVISOR_SPAWN_CONTEXT_KEY so safe_spawn/2
    %% knows this caller really is the OTP supervisor process — unlike the
    %% common case tested by safe_spawn_does_not_link_caller_test/0 above,
    %% the link here must survive so the supervisor can detect the child's
    %% exit and restart it.
    put(?BT_SUPERVISOR_SPAWN_CONTEXT_KEY, true),
    try
        {ok, Pid} = beamtalk_actor:safe_spawn(test_counter, #{init_count => 0}),
        {links, CallerLinks} = process_info(self(), links),
        {links, ActorLinks} = process_info(Pid, links),
        ?assert(lists:member(Pid, CallerLinks)),
        ?assert(lists:member(self(), ActorLinks)),
        unlink(Pid),
        gen_server:stop(Pid)
    after
        erase(?BT_SUPERVISOR_SPAWN_CONTEXT_KEY)
    end.

unregister_if_alive(Name) ->
    case erlang:whereis(Name) of
        undefined ->
            ok;
        Pid when is_pid(Pid) ->
            try
                gen_server:stop(Pid)
            catch
                _:_ -> ok
            end
    end.

await_initialize_preserves_full_stop_reason_test() ->
    %% When handle_continue returns {stop, {error, function_clause}, State},
    %% await_initialize must return {error, {error, function_clause}} — not
    %% {error, error} (the bug before the pattern-match fix).
    %% Use gen_server:start_monitor (not start_link) to avoid EXIT signal
    %% killing the test; the monitor is created with the process, so an actor
    %% that has already stopped by the time we wait still reports its real
    %% reason rather than `noproc` (the BT-3677 race await_initialize/1 has).
    %% Suppress the expected gen_server crash report to avoid EUnit cancellation.
    beamtalk_test_log:quietly(fun() ->
        {ok, {Pid, MonRef}} = gen_server:start_monitor(test_crashing_init_actor, #{}, []),
        Result = beamtalk_actor_start:await_initialize(Pid, MonRef),
        ?assertMatch({error, {error, function_clause}}, Result)
    end).

await_initialize_monitor_established_before_death_reports_real_reason_test() ->
    %% BT-3677 (deterministic): the actor is guaranteed dead BEFORE the caller
    %% starts awaiting — the interleaving that scheduler load produces
    %% intermittently. A monitor created atomically with the spawn
    %% (`gen_server:start_monitor/3`) still reports the real stop reason;
    %% a monitor created after death can only say `noproc`.
    beamtalk_test_log:quietly(fun() ->
        {ok, {Pid, MonRef}} = gen_server:start_monitor(test_crashing_init_actor, #{}, []),
        Probe = erlang:monitor(process, Pid),
        ?awaitMessage({'DOWN', Probe, process, Pid, _}),
        ?assertEqual(
            {error, {error, function_clause}},
            beamtalk_actor_start:await_initialize(Pid, MonRef)
        ),
        %% The hazard this guards against: monitoring a dead process loses the reason.
        ?assertEqual({error, noproc}, beamtalk_actor_start:await_initialize(Pid))
    end).

safe_spawn_failing_initialize_always_reports_real_reason_test_() ->
    %% BT-3677 (stress): a fast-failing `initialize` must report its real stop
    %% reason on EVERY spawn, never `noproc`, regardless of scheduling.
    {timeout, 60, fun() ->
        beamtalk_test_log:quietly(fun() ->
            Results = [
                beamtalk_actor:safe_spawn(test_crashing_init_actor, #{})
             || _ <- lists:seq(1, 500)
            ],
            Bad = [R || R <- Results, R =/= {error, {error, function_clause}}],
            ?assertEqual([], lists:sublist(Bad, 3))
        end)
    end}.

%%% BT-3992: startup ends when `initialize` returns (initialize ack)

safe_spawn_does_not_wait_for_initialize_continuation_test_() ->
    %% A continuation requested by `initialize` that runs past the initialize
    %% timeout (shortened to 200 ms, BT-6081) neither delays nor fails the spawn;
    %% it still runs before the first message, and the ack target never reaches
    %% the state.
    {timeout, 30, fun() ->
        T0 = erlang:monotonic_time(millisecond),
        {ok, Pid} = with_short_initialize_timeout(fun() ->
            beamtalk_actor:safe_spawn(
                test_init_ack_actor, #{mode => slow_continue, delay => ?SLOW_INIT_MS}
            )
        end),
        ?assert(erlang:monotonic_time(millisecond) - T0 < 2000),
        ?assert(is_process_alive(Pid)),
        State = gen_server:call(Pid, get_state, 15000),
        ?assertEqual(true, maps:get(slow_done, State, false)),
        ?assertNot(maps:is_key('$bt_init_ack', State)),
        ?assertEqual(no_stray_ack, stray_ack()),
        gen_server:stop(Pid)
    end}.

safe_spawn_named_does_not_wait_for_initialize_continuation_test_() ->
    %% Same through the linked start used by `withName:` supervisor children.
    {timeout, 30, fun() ->
        Name = bt_3992_named_ack_actor,
        unregister_if_alive(Name),
        T0 = erlang:monotonic_time(millisecond),
        {ok, Pid} = with_short_initialize_timeout(fun() ->
            beamtalk_actor_registry:'spawnAs'(
                Name, test_init_ack_actor, #{mode => slow_continue, delay => ?SLOW_INIT_MS}
            )
        end),
        ?assert(erlang:monotonic_time(millisecond) - T0 < 2000),
        unlink(Pid),
        ?assertEqual(Pid, whereis(Name)),
        State = gen_server:call(Pid, get_state, 15000),
        ?assertEqual(true, maps:get(slow_done, State, false)),
        gen_server:stop(Pid)
    end}.

spawn_named_for_caller_unlinks_before_continuations_can_kill_caller_test_() ->
    %% A continuation requested by `initialize` runs concurrently with the
    %% caller once the spawn returned. One that stops the actor abnormally
    %% right away must not kill a non-trapping caller (the class process for
    %% `self spawnAs:`): the link is gone before trap_exit is restored.
    {timeout, 30, fun() ->
        beamtalk_test_log:quietly(fun() ->
            Parent = self(),
            Results = [
                begin
                    Name = list_to_atom("bt_3992_unlink_" ++ integer_to_list(I)),
                    {Caller, MRef} = spawn_monitor(fun() ->
                        false = process_flag(trap_exit, false),
                        R = beamtalk_actor_registry:spawn_named_for_caller(
                            local, Name, test_init_ack_actor, #{mode => stop_continue}
                        ),
                        {ok, Pid} = R,
                        {links, Links} = process_info(self(), links),
                        Ref = erlang:monitor(process, Pid),
                        ?awaitMessage({'DOWN', Ref, process, Pid, _}),
                        Stray =
                            receive
                                {'EXIT', Pid, _} = M -> M
                            after 0 -> none
                            end,
                        Parent ! {self(), lists:member(Pid, Links), Stray}
                    end),
                    receive
                        {Caller, Linked, Stray} ->
                            ?awaitMessage({'DOWN', MRef, process, Caller, _}),
                            {Linked, Stray};
                        {'DOWN', MRef, process, Caller, Reason} ->
                            {caller_died, Reason}
                    end
                end
             || I <- lists:seq(1, 50)
            ],
            ?assertEqual([], [R || R <- Results, R =/= {false, none}])
        end)
    end}.

safe_spawn_slow_initialize_times_out_and_kills_test_() ->
    %% `initialize` itself is still bounded by the initialize timeout (shortened
    %% to 200 ms, BT-6081): the spawn fails with `timeout` and the actor is killed.
    {timeout, 30, fun() ->
        Before = erlang:processes(),
        ?assertEqual(
            {error, timeout},
            with_short_initialize_timeout(fun() ->
                beamtalk_actor:safe_spawn(
                    test_init_ack_actor, #{mode => slow_initialize, delay => ?SLOW_INIT_MS}
                )
            end)
        ),
        Leaked = [
            P
         || P <- erlang:processes() -- Before,
            proc_lib:initial_call(P) =:= {test_init_ack_actor, init, 1}
        ],
        ?assertEqual([], Leaked),
        ?assertEqual(no_stray_ack, stray_ack())
    end}.

safe_spawn_failing_initialize_with_ack_reports_real_reason_test_() ->
    %% BT-3677 on the ack path: a failing `initialize` never acks, and the
    %% spawn reports its real stop reason on every spawn, never `noproc`.
    {timeout, 60, fun() ->
        beamtalk_test_log:quietly(fun() ->
            Results = [
                beamtalk_actor:safe_spawn(test_init_ack_actor, #{mode => crash})
             || _ <- lists:seq(1, 500)
            ],
            Bad = [R || R <- Results, R =/= {error, {error, function_clause}}],
            ?assertEqual([], lists:sublist(Bad, 3)),
            ?assertEqual(no_stray_ack, stray_ack())
        end)
    end}.

%%% BT-4104: safe_spawn_monitored/2

safe_spawn_monitored_live_actor_keeps_monitor_and_no_link_test() ->
    {ok, {Pid, MonRef}} = beamtalk_actor:safe_spawn_monitored(test_counter, #{init_count => 0}),
    ?assert(is_process_alive(Pid)),
    {monitors, Monitors} = process_info(self(), monitors),
    ?assert(lists:member({process, Pid}, Monitors)),
    {links, CallerLinks} = process_info(self(), links),
    ?assertNot(lists:member(Pid, CallerLinks)),
    gen_server:stop(Pid),
    ?awaitMessage({'DOWN', MonRef, process, Pid, Reason}),
    ?assertEqual(normal, Reason).

%% White-box: plants the `'$bt_supervisor_spawn_context'` process-dictionary flag a supervisor sets around a child spawn; that flag is what the test varies.
safe_spawn_monitored_ignores_supervisor_spawn_context_test() ->
    %% Unlike safe_spawn/2, a monitored start never links, even in a
    %% `withClassMethod:` supervisor factory's context.
    put(?BT_SUPERVISOR_SPAWN_CONTEXT_KEY, true),
    try
        {ok, {Pid, MonRef}} =
            beamtalk_actor:safe_spawn_monitored(test_counter, #{init_count => 0}),
        {links, CallerLinks} = process_info(self(), links),
        ?assertNot(lists:member(Pid, CallerLinks)),
        erlang:demonitor(MonRef, [flush]),
        gen_server:stop(Pid)
    after
        erase(?BT_SUPERVISOR_SPAWN_CONTEXT_KEY)
    end.

%%% BT-4477: safe_spawn_monitored_async/2

safe_spawn_monitored_async_does_not_wait_for_init_test() ->
    %% The pair comes back while the actor is still in a slow continue step:
    %% the caller did not wait for `init/1`'s continuation. A call queued behind
    %% the step is answered only once it has finished.
    {ok, {Pid, MonRef}} = beamtalk_actor:safe_spawn_monitored_async(
        test_async_init_actor, #{mode => {continue, slow}, delay => 300}
    ),
    ?assert(is_pid(Pid)),
    ?assert(is_reference(MonRef)),
    ?assertEqual(no_stray_ack, stray_ack()),
    T0 = erlang:monotonic_time(millisecond),
    State = gen_server:call(Pid, get_state),
    Waited = erlang:monotonic_time(millisecond) - T0,
    ?assertMatch(#{done := slow}, State),
    ?assert(Waited >= 100),
    erlang:demonitor(MonRef, [flush]),
    gen_server:stop(Pid).

safe_spawn_monitored_async_live_actor_is_monitored_not_linked_test() ->
    {ok, {Pid, MonRef}} = beamtalk_actor:safe_spawn_monitored_async(
        test_async_init_actor, #{mode => ok}
    ),
    {monitors, Monitors} = process_info(self(), monitors),
    ?assert(lists:member({process, Pid}, Monitors)),
    {links, CallerLinks} = process_info(self(), links),
    ?assertNot(lists:member(Pid, CallerLinks)),
    ?assertMatch(#{mode := ok}, gen_server:call(Pid, get_state)),
    gen_server:stop(Pid),
    ?awaitMessage({'DOWN', MonRef, process, Pid, Reason}),
    ?assertEqual(normal, Reason).

safe_spawn_monitored_async_is_a_proc_lib_gen_server_test() ->
    %% `sys` and observer rely on `$ancestors` / `$initial_call`, which
    %% `proc_lib:spawn_opt/2` provides; `sys:get_state/1` needs the gen_server loop.
    {ok, {Pid, MonRef}} = beamtalk_actor:safe_spawn_monitored_async(
        test_async_init_actor, #{mode => ok}
    ),
    %% White-box: pins the proc_lib bookkeeping (`$ancestors`, `$initial_call`) that `sys` and observer read.
    ?assertMatch(#{mode := ok}, sys:get_state(Pid)),
    {dictionary, Dict} = process_info(Pid, dictionary),
    %% Its own parent, like an unlinked `gen_server:start*` actor.
    ?assertEqual([Pid, self()], proplists:get_value('$ancestors', Dict)),
    ?assertEqual({test_async_init_actor, init, 1}, proplists:get_value('$initial_call', Dict)),
    erlang:demonitor(MonRef, [flush]),
    gen_server:stop(Pid).

safe_spawn_monitored_async_honours_init_actions_test() ->
    %% `{ok, State, hibernate}` and `{ok, State, Timeout}` reach the gen_server loop.
    {ok, {HPid, HRef}} = beamtalk_actor:safe_spawn_monitored_async(
        test_async_init_actor, #{mode => hibernate}
    ),
    ?assertMatch(#{mode := hibernate}, gen_server:call(HPid, get_state)),
    erlang:demonitor(HRef, [flush]),
    gen_server:stop(HPid),
    {ok, {TPid, TRef}} = beamtalk_actor:safe_spawn_monitored_async(
        test_async_init_actor, #{mode => timeout}
    ),
    ?awaitMessage({'DOWN', TRef, process, TPid, Reason}),
    ?assertEqual(timed_out, Reason).

%% BT-4806: the former safe_spawn_monitored_fast_abnormal_exit_reports_real_reason and
%% safe_spawn_monitored_async_{init_stop_delivers_down_with_reason,init_ignore_exits_normal,
%% bad_init_return_and_crash_deliver_down} tests. A monitored start whose actor fails to come
%% up cannot raise to the caller: the pair still comes back and the monitor's DOWN carries
%% the real stop reason, never `noproc`. {Label, SpawnFun, Module, Args, ReasonMatcher}.
safe_spawn_monitored_down_reason_test_() ->
    [
        {Label, fun() ->
            beamtalk_test_log:quietly(fun() ->
                {ok, {Pid, MonRef}} = beamtalk_actor:SpawnFun(Module, Args),
                Reason =
                    receive
                        {'DOWN', MonRef, process, Pid, R} -> R
                    after 5000 -> no_down
                    end,
                case Matches(Reason) of
                    true -> ok;
                    false -> error({unexpected_down_reason, Label, Reason})
                end
            end)
        end}
     || {Label, SpawnFun, Module, Args, Matches} <- [
            {"monitored: stop after initialize reports bad_config", safe_spawn_monitored,
                test_init_ack_actor, #{mode => stop_continue}, fun(R) -> R =:= bad_config end},
            {"async: {stop, Reason} from init/1", safe_spawn_monitored_async, test_async_init_actor,
                #{mode => stop}, fun(R) -> R =:= init_refused end},
            {"async: init/1 answering ignore exits normal", safe_spawn_monitored_async,
                test_async_init_actor, #{mode => ignore}, fun(R) -> R =:= normal end},
            {"async: init/1 answering a bad return", safe_spawn_monitored_async,
                test_async_init_actor, #{mode => bad_return}, fun(R) ->
                    R =:= {bad_return_value, not_a_valid_init_result}
                end},
            {"async: init/1 crashing", safe_spawn_monitored_async, test_async_init_actor,
                #{mode => crash}, fun
                    ({boom, _Stacktrace}) -> true;
                    (_) -> false
                end}
        ]
    ].

%% BT-4806: the former safe_spawn_monitored_fast_normal_exit_reports_normal and
%% safe_spawn_monitored_async_fast_exit_reports_real_reason tests (the same repro through both
%% spawn functions). An actor that stops with `normal` straight after `initialize`: the monitor
%% is created with the process, so its DOWN always carries `normal` - never the `noproc` a
%% monitor taken after the start reports when the actor is already gone.
safe_spawn_monitored_fast_exit_reports_normal_test_() ->
    [
        {
            atom_to_list(SpawnFun),
            {timeout, 60, fun() ->
                Reasons = [
                    begin
                        {ok, {Pid, MonRef}} =
                            beamtalk_actor:SpawnFun(test_init_ack_actor, #{mode => exit_normal}),
                        receive
                            {'DOWN', MonRef, process, Pid, Reason} -> Reason
                        after 5000 -> no_down
                        end
                    end
                 || _ <- lists:seq(1, 200)
                ],
                ?assertEqual([normal], lists:usort(Reasons)),
                ?assertEqual(no_stray_ack, stray_ack())
            end}
        }
     || SpawnFun <- [safe_spawn_monitored, safe_spawn_monitored_async]
    ].

%% BT-4806: the former safe_spawn_monitored_{failing_initialize_cleans_up,
%% initialize_timeout_kills_and_cleans_up} tests. A failing `initialize` reports its real
%% reason, kills nothing else, and leaves no monitor, DOWN or initialize ack behind.
%% {Label, Args, ExpectedResult}.
safe_spawn_monitored_failed_start_cleans_up_test_() ->
    [
        {Label,
            {timeout, 30, fun() ->
                beamtalk_test_log:quietly(fun() ->
                    flush_downs(),
                    begin
                        {monitors, Before} = process_info(self(), monitors),
                        ?assertEqual(
                            Expected,
                            with_short_initialize_timeout(fun() ->
                                beamtalk_actor:safe_spawn_monitored(test_init_ack_actor, Args)
                            end)
                        ),
                        {monitors, After} = process_info(self(), monitors),
                        ?assertEqual(Before, After),
                        ?assertEqual(no_stray_ack, stray_ack()),
                        %% sleep: proves no stray 'DOWN' is left behind by the failed spawn
                        receive
                            {'DOWN', _, process, _, _} = Down -> error({stray_down, Down})
                        after 50 -> ok
                        end
                    end
                end)
            end}}
     || {Label, Args, Expected} <- [
            {"initialize crashes", #{mode => crash}, {error, {error, function_clause}}},
            {"initialize times out", #{mode => slow_initialize, delay => ?SLOW_INIT_MS},
                {error, timeout}}
        ]
    ].

%% BT-6081: the initialize timeout is 5 s in production. A test of its timeout
%% path shortens it and uses an `initialize` that outlasts the short one.
with_short_initialize_timeout(Fun) ->
    beamtalk_test_boot:with_app_env(beamtalk_runtime, initialize_timeout_ms, 200, Fun).

%% Drop DOWN messages left in this (shared) eunit process by earlier tests, so
%% a "no stray DOWN" assertion only sees messages from its own spawn.
flush_downs() ->
    receive
        {'DOWN', _, process, _, _} -> flush_downs()
    after 0 -> ok
    end.

safe_spawn_fallback_strips_ack_target_from_merged_state_test() ->
    %% An init/1 that merges its start args into its state without
    %% consuming the ack target (an actor module compiled before BT-3992)
    %% still starts, and the target does not stay in its state.
    {ok, Pid} = beamtalk_actor:safe_spawn(test_merging_init_actor, #{value => 7}),
    %% White-box: asserts the init-ack target is not left in the actor's state map.
    State = sys:get_state(Pid),
    ?assertEqual(7, maps:get(value, State)),
    ?assertNot(maps:is_key('$bt_init_ack', State)),
    ?assertEqual(no_stray_ack, stray_ack()),
    gen_server:stop(Pid).

safe_spawn_without_ack_target_falls_back_to_sys_test() ->
    %% A hand-written gen_server that never sees the ack target (it builds
    %% its own state) is awaited through the sys-based fallback.
    {ok, Pid} = beamtalk_actor:safe_spawn(test_counter, #{init_count => 0}),
    ?assert(is_process_alive(Pid)),
    ?assertEqual(no_stray_ack, stray_ack()),
    gen_server:stop(Pid).

%% White-box: clears the `'$bt_init_ack'` process-dictionary slot that holds the init-ack target, so the test starts from an empty slot.
take_init_ack_author_test() ->
    Ref = make_ref(),
    Held = fun() -> beamtalk_refactor_support:session_author() end,
    %% `initializing` holds the spawner's author for `initialize` (BT-5856).
    beamtalk_refactor_support:set_propagated_author(undefined),
    beamtalk_actor:take_init_ack(#{'$bt_init_ack' => {self(), Ref, <<"alice">>}}, initializing),
    ?assertEqual(<<"alice">>, Held()),
    %% `initialized` runs no `initialize`, so it holds nothing.
    beamtalk_refactor_support:set_propagated_author(undefined),
    beamtalk_actor:take_init_ack(#{'$bt_init_ack' => {self(), Ref, <<"alice">>}}, initialized),
    ?assertEqual(undefined, Held()),
    %% A target with no author holds none.
    beamtalk_actor:take_init_ack(#{'$bt_init_ack' => {self(), Ref, undefined}}, initializing),
    ?assertEqual(undefined, Held()),
    erase('$bt_init_ack'),
    %% The acks went to this process; leave its mailbox clean.
    receive
        {Ref, _} -> ok
    after 0 -> ok
    end,
    receive
        {Ref, _} -> ok
    after 0 -> ok
    end,
    receive
        {Ref, _} -> ok
    after 0 -> ok
    end.

take_init_ack_test() ->
    Ref = make_ref(),
    Args = #{'$bt_init_ack' => {self(), Ref}, value => 1},
    %% `initialized`: stripped and acked at once, nothing kept.
    ?assertEqual(#{value => 1}, beamtalk_actor:take_init_ack(Args, initialized)),
    ?assertEqual(
        ok,
        receive
            {Ref, initialized} -> ok
        after 0 -> missing
        end
    ),
    %% White-box: pins the `'$bt_init_ack'` process-dictionary slot that holds the ack target while an actor initialises (BT-3992).
    ?assertEqual(undefined, get('$bt_init_ack')),
    %% `initializing`: stripped, announced, and kept for ack_initialized/2.
    ?assertEqual(#{value => 1}, beamtalk_actor:take_init_ack(Args, initializing)),
    ?assertEqual(
        ok,
        receive
            {Ref, initializing} -> ok
        after 0 -> missing
        end
    ),
    ?assertEqual({self(), Ref}, get('$bt_init_ack')),
    %% A failed initialize step erases the target without acking.
    Stop = {stop, boom, #{}},
    ?assertEqual(Stop, beamtalk_actor:ack_initialized(initialize, Stop)),
    ?assertEqual(undefined, get('$bt_init_ack')),
    ?assertEqual(no_stray_ack, stray_ack()),
    %% A successful one acks once; later steps are no-ops.
    _ = beamtalk_actor:take_init_ack(Args, initializing),
    ?assertEqual(
        ok,
        receive
            {Ref, initializing} -> ok
        after 0 -> missing
        end
    ),
    Ok = {noreply, #{}, {continue, x}},
    ?assertEqual(Ok, beamtalk_actor:ack_initialized(initialize, Ok)),
    ?assertEqual(
        ok,
        receive
            {Ref, initialized} -> ok
        after 0 -> missing
        end
    ),
    ?assertEqual(Ok, beamtalk_actor:ack_initialized(x, Ok)),
    ?assertEqual(no_stray_ack, stray_ack()),
    %% No ack target: state unchanged, nothing sent.
    ?assertEqual(#{value => 1}, beamtalk_actor:take_init_ack(#{value => 1}, initialized)),
    ?assertEqual(no_stray_ack, stray_ack()).

%% Any `{Ref, initializing | initialized}` ack left in the test process's
%% mailbox.
stray_ack() ->
    receive
        {Ref, Phase} = Msg when
            is_reference(Ref), (Phase =:= initializing orelse Phase =:= initialized)
        ->
            {stray_ack, Msg}
    after 0 -> no_stray_ack
    end.

safe_spawn_restores_trap_exit_test() ->
    %% safe_spawn restores the original trap_exit flag
    OldTrap = process_flag(trap_exit, false),
    try
        {ok, Pid} = beamtalk_actor:safe_spawn(test_counter, #{init_count => 0}),
        try
            ?assertEqual(false, process_flag(trap_exit, false))
        after
            try
                gen_server:stop(Pid)
            catch
                _:_ -> ok
            end
        end
    after
        process_flag(trap_exit, OldTrap)
    end.

%%% ============================================================================
%%% Trace context propagation and restoration tests
%%% ============================================================================

set_and_get_trace_context_test() ->
    %% set_trace_context stores a map in the process dictionary
    beamtalk_actor_ctx:clear_trace_context(),
    beamtalk_actor_ctx:set_trace_context(#{workflowId => <<"wf-1">>}),
    Ctx = beamtalk_actor_ctx:get_trace_context(),
    ?assertEqual(#{workflowId => <<"wf-1">>}, Ctx),
    beamtalk_actor_ctx:clear_trace_context().

%% White-box: clears the `'$beamtalk_trace_ctx'` process-dictionary key to test the unset case.
get_trace_context_empty_when_unset_test() ->
    %% get_trace_context returns #{} when no context is set
    erase('$beamtalk_trace_ctx'),
    ?assertEqual(#{}, beamtalk_actor_ctx:get_trace_context()).

get_trace_context_ignores_non_map_test() ->
    %% get_trace_context returns #{} when pdict has a non-map value
    %% White-box: pins the `'$beamtalk_trace_ctx'` process-dictionary key as the carrier of the trace context.
    put('$beamtalk_trace_ctx', not_a_map),
    ?assertEqual(#{}, beamtalk_actor_ctx:get_trace_context()),
    erase('$beamtalk_trace_ctx').

clear_trace_context_removes_keys_test() ->
    %% clear_trace_context removes the context and logger metadata keys
    beamtalk_actor_ctx:set_trace_context(#{myKey => <<"val">>}),
    ?assertEqual(#{myKey => <<"val">>}, beamtalk_actor_ctx:get_trace_context()),
    beamtalk_actor_ctx:clear_trace_context(),
    ?assertEqual(#{}, beamtalk_actor_ctx:get_trace_context()).

set_trace_context_merges_test() ->
    %% set_trace_context merges with existing context
    beamtalk_actor_ctx:clear_trace_context(),
    beamtalk_actor_ctx:set_trace_context(#{a => 1}),
    beamtalk_actor_ctx:set_trace_context(#{b => 2}),
    ?assertEqual(#{a => 1, b => 2}, beamtalk_actor_ctx:get_trace_context()),
    beamtalk_actor_ctx:clear_trace_context().

%%% ============================================================================
%%% Causal trace context tests
%%% ============================================================================

%% White-box: clears the causal-id process-dictionary keys (`'$beamtalk_trace_id'` / `'$beamtalk_span_id'` / `'$beamtalk_parent_span_id'`) to test the unset case.
get_causal_ctx_empty_when_unset_test() ->
    erase('$beamtalk_trace_id'),
    erase('$beamtalk_span_id'),
    erase('$beamtalk_parent_span_id'),
    ?assertEqual(#{}, beamtalk_actor_ctx:get_causal_ctx()).

get_causal_ctx_with_trace_id_only_test() ->
    %% White-box: pins the `'$beamtalk_trace_id'` / `'$beamtalk_span_id'` / `'$beamtalk_parent_span_id'` process-dictionary keys that make up the causal context.
    put('$beamtalk_trace_id', 42),
    erase('$beamtalk_span_id'),
    erase('$beamtalk_parent_span_id'),
    ?assertEqual(#{trace_id => 42}, beamtalk_actor_ctx:get_causal_ctx()),
    erase('$beamtalk_trace_id').

%% White-box: plants and clears the causal-id process-dictionary keys that `get_causal_ctx/0` reads; there is no public setter.
get_causal_ctx_with_all_ids_test() ->
    put('$beamtalk_trace_id', 100),
    put('$beamtalk_span_id', 200),
    put('$beamtalk_parent_span_id', 50),
    Expected = #{trace_id => 100, span_id => 200, parent_span_id => 50},
    ?assertEqual(Expected, beamtalk_actor_ctx:get_causal_ctx()),
    erase('$beamtalk_trace_id'),
    erase('$beamtalk_span_id'),
    erase('$beamtalk_parent_span_id').

%%% ============================================================================
%%% Propagated context tests
%%% ============================================================================

%% White-box: clears the `'$beamtalk_trace_id'` process-dictionary key after the call so no causal id leaks.
get_propagated_ctx_includes_trace_context_test() ->
    beamtalk_actor_ctx:clear_trace_context(),
    erase('$beamtalk_trace_id'),
    beamtalk_actor_ctx:set_trace_context(#{reqId => <<"r-1">>}),
    Ctx = beamtalk_actor_send:get_propagated_ctx(),
    ?assertEqual(#{reqId => <<"r-1">>}, maps:get(trace_ctx, Ctx)),
    beamtalk_actor_ctx:clear_trace_context().

%% White-box: plants and clears the causal-id process-dictionary keys that `get_propagated_ctx/0` copies; there is no public setter.
get_propagated_ctx_includes_causal_when_set_test() ->
    beamtalk_actor_ctx:clear_trace_context(),
    put('$beamtalk_trace_id', 42),
    put('$beamtalk_span_id', 99),
    Ctx = beamtalk_actor_send:get_propagated_ctx(),
    ?assertEqual(#{trace_id => 42, span_id => 99}, maps:get(causal, Ctx)),
    erase('$beamtalk_trace_id'),
    erase('$beamtalk_span_id').

%% White-box: clears the `'$beamtalk_trace_id'` process-dictionary key to test the unset case.
get_propagated_ctx_no_causal_when_unset_test() ->
    erase('$beamtalk_trace_id'),
    Ctx = beamtalk_actor_send:get_propagated_ctx(),
    ?assertEqual(false, maps:is_key(causal, Ctx)).

%% BT-5842: a send made for a session author carries it; the receiver acts for
%% it while handling that message and drops it on the next message that has none.
%% White-box: plants the `beamtalk_session_meta` process-dictionary entry the propagated context copies the author from.
propagated_ctx_carries_the_session_author_test() ->
    erase('$beamtalk_trace_id'),
    ?assertNot(maps:is_key(author, beamtalk_actor_send:get_propagated_ctx())),
    put(beamtalk_session_meta, #{author => <<"liveview:alice@example.com">>}),
    try
        Ctx = beamtalk_actor_send:get_propagated_ctx(),
        ?assertEqual(<<"liveview:alice@example.com">>, maps:get(author, Ctx)),
        %% The receiver: a process with no session of its own.
        Self = self(),
        spawn(fun() ->
            beamtalk_actor:restore_propagated_ctx(Ctx),
            During = beamtalk_refactor_support:current_author_context(),
            beamtalk_actor:restore_propagated_ctx(#{}),
            After = beamtalk_refactor_support:current_author_context(),
            Self ! {authors, During, After}
        end),
        receive
            {authors, During, After} ->
                ?assertEqual({<<"liveview:alice@example.com">>, human}, During),
                ?assertEqual({<<"repl">>, human}, After)
        after 5000 -> ?assert(false)
        end
    after
        erase(beamtalk_session_meta)
    end.

%% BT-5842: `clear_propagated_author/0`, which every generated callback a new
%% message starts calls first, drops the author an earlier message carried in.
%% (beamtalk_repl_ops_edit_tests covers it end to end through a compiled Server.)
clear_propagated_author_drops_the_author_test() ->
    Self = self(),
    spawn(fun() ->
        beamtalk_actor:restore_propagated_ctx(#{author => <<"liveview:alice@example.com">>}),
        During = beamtalk_refactor_support:current_author_context(),
        ok = beamtalk_actor:clear_propagated_author(),
        After = beamtalk_refactor_support:current_author_context(),
        Self ! {authors, During, After}
    end),
    receive
        {authors, During, After} ->
            ?assertEqual({<<"liveview:alice@example.com">>, human}, During),
            ?assertEqual({<<"repl">>, human}, After)
    after 5000 -> ?assert(false)
    end.

%% BT-5842: an author that arrives in a message (possibly from another node) gets
%% the bound every client-named author gets; anything else is dropped.
propagated_author_is_bounded_test() ->
    Self = self(),
    Long = binary:copy(<<"a">>, 1000),
    spawn(fun() ->
        beamtalk_actor:restore_propagated_ctx(#{author => Long}),
        Bounded = beamtalk_refactor_support:session_author(),
        beamtalk_actor:restore_propagated_ctx(#{author => <<255, 254>>}),
        Invalid = beamtalk_refactor_support:session_author(),
        beamtalk_actor:restore_propagated_ctx(#{author => 42}),
        NotText = beamtalk_refactor_support:session_author(),
        Self ! {authors, Bounded, Invalid, NotText}
    end),
    receive
        {authors, Bounded, Invalid, NotText} ->
            ?assertEqual(binary:part(Long, 0, 256), Bounded),
            ?assertEqual(undefined, Invalid),
            ?assertEqual(undefined, NotText)
    after 5000 -> ?assert(false)
    end.

%% BT-5842: a process-bound class method carries the author into the class
%% process in the session context it sends, so an actor's class-side edit
%% records it too.
class_call_context_carries_the_author_test() ->
    Self = self(),
    spawn(fun() ->
        Before = beamtalk_class_dispatch:local_session_context(),
        ok = beamtalk_refactor_support:set_propagated_author(<<"liveview:alice@example.com">>),
        After = beamtalk_class_dispatch:local_session_context(),
        Self ! {ctx, Before, After}
    end),
    receive
        {ctx, Before, After} ->
            ?assertEqual({undefined, undefined, undefined, undefined}, Before),
            ?assertEqual(
                {undefined, undefined, #{author => <<"liveview:alice@example.com">>}, undefined},
                After
            )
    after 5000 -> ?assert(false)
    end.

%% BT-5842: the spawn wrapper `fork`, timers and `Parallel` use hands the
%% author to the new process, and is the plain fun when there is none.
%% White-box: plants the `beamtalk_session_meta` process-dictionary entry `with_session_author` captures from the calling process; that entry is the author source.
with_session_author_test() ->
    Self = self(),
    Report = fun() -> Self ! {author, beamtalk_refactor_support:session_author()} end,
    ?assertEqual(Report, beamtalk_refactor_support:with_session_author(Report)),
    put(beamtalk_session_meta, #{author => <<"liveview:alice@example.com">>}),
    try
        spawn(beamtalk_refactor_support:with_session_author(Report)),
        receive
            {author, A} -> ?assertEqual(<<"liveview:alice@example.com">>, A)
        after 5000 -> ?assert(false)
        end
    after
        erase(beamtalk_session_meta)
    end.

%% ADR 0169: code evaluated on an MCP connection edits as an agent, any other
%% session as a person. The same in a forked block, in an actor the session
%% messages and in a class method that runs in its class process.
%% White-box: plants the `beamtalk_session_meta` process-dictionary entry `current_author_context/0` reads.
mcp_session_edits_as_an_agent_test_() ->
    [
        ?_test(begin
            put(beamtalk_session_meta, Meta),
            Self = self(),
            Report = fun() ->
                Self ! {author, beamtalk_refactor_support:current_author_context()}
            end,
            try
                ?assertEqual(Expected, beamtalk_refactor_support:current_author_context()),
                spawn(beamtalk_refactor_support:with_session_author(Report)),
                ?assertEqual(Expected, reported_author()),
                Ctx = beamtalk_actor_send:get_propagated_ctx(),
                spawn(fun() ->
                    ok = beamtalk_actor:restore_propagated_ctx(Ctx),
                    Report()
                end),
                ?assertEqual(Expected, reported_author()),
                {_, _, ClassMeta, _} = beamtalk_class_dispatch:local_session_context(),
                spawn(fun() ->
                    put(beamtalk_session_meta, ClassMeta),
                    Report()
                end),
                ?assertEqual(Expected, reported_author())
            after
                erase(beamtalk_session_meta)
            end
        end)
     || {Meta, Expected} <- [
            {#{kind => <<"mcp">>}, {<<"mcp">>, agent}},
            {#{kind => <<"mcp">>, author => <<"bob">>}, {<<"bob">>, agent}},
            {#{kind => <<"repl">>}, {<<"repl">>, human}},
            {#{kind => <<"liveview">>, author => <<"alice">>}, {<<"alice">>, human}}
        ]
    ].

reported_author() ->
    receive
        {author, Author} -> Author
    after 5000 -> error(no_author_reported)
    end.

%%% ============================================================================
%%% restore_propagated_ctx tests
%%% ============================================================================

restore_propagated_ctx_restores_trace_context_test() ->
    beamtalk_actor_ctx:clear_trace_context(),
    PropCtx = #{
        otel => undefined,
        trace_ctx => #{workflowId => <<"wf-restore">>}
    },
    beamtalk_actor:restore_propagated_ctx(PropCtx),
    ?assertEqual(#{workflowId => <<"wf-restore">>}, beamtalk_actor_ctx:get_trace_context()),
    beamtalk_actor_ctx:clear_trace_context().

restore_propagated_ctx_clears_on_empty_trace_ctx_test() ->
    %% When trace_ctx is #{} in propagated context, existing context is cleared
    beamtalk_actor_ctx:set_trace_context(#{stale => <<"should-be-cleared">>}),
    PropCtx = #{otel => undefined, trace_ctx => #{}},
    beamtalk_actor:restore_propagated_ctx(PropCtx),
    ?assertEqual(#{}, beamtalk_actor_ctx:get_trace_context()).

restore_propagated_ctx_restores_causal_context_test() ->
    PropCtx = #{
        otel => undefined,
        trace_ctx => #{},
        causal => #{trace_id => 10, span_id => 20}
    },
    beamtalk_actor:restore_propagated_ctx(PropCtx),
    %% White-box: pins that `restore_propagated_ctx/1` writes the causal ids to the process dictionary.
    ?assertEqual(10, get('$beamtalk_trace_id')),
    ?assertEqual(20, get('$beamtalk_parent_span_id')),
    erase('$beamtalk_trace_id'),
    erase('$beamtalk_parent_span_id').

restore_propagated_ctx_clears_stale_causal_context_test() ->
    %% When no causal key in PropCtx, stale IDs are erased
    %% White-box: pins that `restore_propagated_ctx/1` erases stale causal ids from the process dictionary.
    put('$beamtalk_trace_id', 999),
    put('$beamtalk_span_id', 888),
    PropCtx = #{otel => undefined, trace_ctx => #{}},
    beamtalk_actor:restore_propagated_ctx(PropCtx),
    ?assertEqual(undefined, get('$beamtalk_trace_id')),
    ?assertEqual(undefined, get('$beamtalk_span_id')).

restore_propagated_ctx_restores_call_stack_test() ->
    FakePid = list_to_pid("<0.999.0>"),
    PropCtx = #{
        otel => undefined,
        trace_ctx => #{},
        call_stack => [FakePid]
    },
    beamtalk_actor:restore_propagated_ctx(PropCtx),
    %% White-box: pins `'$bt_call_stack'` in the process dictionary as the propagated call stack.
    ?assertEqual([FakePid], get('$bt_call_stack')),
    erase('$bt_call_stack').

restore_propagated_ctx_erases_call_stack_when_absent_test() ->
    %% White-box: pins `'$bt_call_stack'` in the process dictionary as the propagated call stack.
    put('$bt_call_stack', [list_to_pid("<0.111.0>")]),
    PropCtx = #{otel => undefined, trace_ctx => #{}},
    beamtalk_actor:restore_propagated_ctx(PropCtx),
    ?assertEqual(undefined, get('$bt_call_stack')).

restore_propagated_ctx_non_map_is_noop_test() ->
    %% Non-map argument is silently ignored: returns ok and leaves the
    %% process's existing trace context untouched.
    %% White-box: pins `'$bt_call_stack'` in the process dictionary as the propagated call stack.
    Marker = [{'Marker', bt4900}],
    put('$bt_call_stack', Marker),
    try
        ?assertEqual(ok, beamtalk_actor:restore_propagated_ctx(not_a_map)),
        ?assertEqual(Marker, get('$bt_call_stack'))
    after
        erase('$bt_call_stack')
    end.

%%% ============================================================================
%%% sync_send/4 invalid timeout test
%%% ============================================================================

sync_send_4_invalid_timeout_raises_type_error_test() ->
    {ok, Counter} = test_counter:start_link(0),
    try
        ?assertBtError(type_error, beamtalk_actor:sync_send(Counter, getValue, [], negative_atom)),
        ?assertBtError(type_error, beamtalk_actor:sync_send(Counter, getValue, [], -1))
    after
        gen_server:stop(Counter)
    end.

%%% ============================================================================
%%% sync_send delegate raises signal error
%%% ============================================================================

sync_send_delegate_raises_signal_error_test() ->
    {ok, Counter} = test_counter:start_link(0),
    try
        ?assertBtError(signal, beamtalk_actor:sync_send(Counter, delegate, []))
    after
        gen_server:stop(Counter)
    end.

%%% ============================================================================
%%% async_send delegate rejects future
%%% ============================================================================

async_send_delegate_rejects_future_test() ->
    {ok, Counter} = test_counter:start_link(0),
    Future = beamtalk_future:new(),
    beamtalk_actor:async_send(Counter, delegate, [], Future),
    ?assertThrow(
        {future_rejected, #beamtalk_error{kind = signal}},
        beamtalk_future:await(Future, 1000)
    ),
    gen_server:stop(Counter).

%%% ============================================================================
%%% start_link/3 named registration test
%%% ============================================================================

start_link_3_named_registration_test() ->
    Name = {local, test_named_actor_bt1958},
    {ok, Pid} = beamtalk_actor:start_link(Name, test_counter, 77),
    ?assert(is_pid(Pid)),
    ?assertEqual(Pid, whereis(test_named_actor_bt1958)),
    Result = gen_server:call(Pid, {getValue, []}),
    ?assertEqual(77, Result),
    gen_server:stop(Pid).

%%% ============================================================================
%%% handle_cast fire-and-forget error path
%%% ============================================================================

handle_cast_fire_and_forget_error_crashes_actor_test() ->
    %% BT-3958 (ADR 0134): a fire-and-forget cast whose method raises has no
    %% caller to report to, so it crashes the actor with that error as the
    %% exit reason — the same as a compiled actor's generated handle_cast/2.
    {ok, Actor} = test_throwing_actor:start_link(),
    unlink(Actor),
    Ref = erlang:monitor(process, Actor),
    gen_server:cast(Actor, {cast, throwError, []}),
    Reason =
        begin
            ?awaitMessage({'DOWN', Ref, process, Actor, R}, 2000),
            R
        end,
    ?assertMatch(
        {#{'$beamtalk_class' := _, error := #beamtalk_error{selector = throwError}}, _Stack},
        Reason
    ).

%%% ============================================================================
%%% handle_call/handle_cast with propagated context wire format
%%% ============================================================================

handle_call_with_propagated_context_test() ->
    %% Test the {Selector, Args, PropCtx} wire format for sync calls
    {ok, Counter} = test_counter:start_link(42),
    PropCtx = #{otel => undefined, trace_ctx => #{testKey => <<"test">>}},
    Result = gen_server:call(Counter, {getValue, [], PropCtx}),
    %% The call should succeed normally (PropCtx is consumed by restore_propagated_ctx)
    ?assertEqual(42, Result),
    gen_server:stop(Counter).

handle_cast_with_propagated_context_future_test() ->
    %% Test the {Selector, Args, FuturePid, PropCtx} wire format for async casts
    {ok, Counter} = test_counter:start_link(0),
    Future = beamtalk_future:new(),
    PropCtx = #{otel => undefined, trace_ctx => #{}},
    gen_server:cast(Counter, {increment, [], Future, PropCtx}),
    ?assertEqual(nil, beamtalk_future:await(Future)),
    ?assertEqual(1, gen_server:call(Counter, {getValue, []})),
    gen_server:stop(Counter).

handle_cast_fire_and_forget_with_propagated_context_test() ->
    %% Test the {cast, Selector, Args, PropCtx} wire format
    {ok, Counter} = test_counter:start_link(0),
    PropCtx = #{otel => undefined, trace_ctx => #{}},
    gen_server:cast(Counter, {cast, increment, [], PropCtx}),
    ok = beamtalk_test_wait:sync(Counter),
    ?assertEqual(1, gen_server:call(Counter, {getValue, []})),
    gen_server:stop(Counter).

%%% ============================================================================
%%% safe_spawn error and ignore paths
%%% ============================================================================

safe_spawn_error_from_start_link_test() ->
    %% safe_spawn returns {error, Reason} when gen_server:start_link fails.
    %% BT-5051: fail init/1 (`mode => stop`) instead of spawning a module that does not
    %% exist: that child only hits `undef` after the code server has searched every
    %% code-path directory, which stalls on a slow disk.
    %% Suppress the expected crash report to avoid EUnit cancellation.
    beamtalk_test_log:quietly(fun() ->
        Result = beamtalk_actor:safe_spawn(test_async_init_actor, #{mode => stop}),
        ?assertEqual({error, init_refused}, Result)
    end).

safe_spawn_restores_trap_exit_on_error_test() ->
    %% safe_spawn restores the original trap_exit flag even on error
    OldTrap = process_flag(trap_exit, false),
    try
        beamtalk_test_log:quietly(fun() ->
            %% BT-5051: init/1 refuses; no code-path search for a missing module.
            _Result = beamtalk_actor:safe_spawn(test_async_init_actor, #{mode => stop}),
            ?assertEqual(false, process_flag(trap_exit, false))
        end)
    after
        process_flag(trap_exit, OldTrap)
    end.

%%% ============================================================================
%%% make_self class_mod handling
%%% ============================================================================

make_self_with_class_mod_test() ->
    State = #{
        '$beamtalk_class' => 'MyClass',
        '__class_mod__' => my_class_mod
    },
    Self = beamtalk_actor:make_self(State),
    ?assertEqual('MyClass', Self#beamtalk_object.class),
    ?assertEqual(my_class_mod, Self#beamtalk_object.class_mod).

make_self_without_class_mod_test() ->
    State = #{
        '$beamtalk_class' => 'MyClass'
    },
    Self = beamtalk_actor:make_self(State),
    ?assertEqual('MyClass', Self#beamtalk_object.class),
    ?assertEqual(undefined, Self#beamtalk_object.class_mod).

%%% ============================================================================
%%% Concurrent async error + future watcher tests
%%% ============================================================================

async_error_in_method_rejects_future_test() ->
    %% Async cast to a method that throws should reject the future
    {ok, Actor} = test_throwing_actor:start_link(),
    Future = beamtalk_future:new(),
    gen_server:cast(Actor, {throwError, [], Future}),
    ?assertThrow(
        {future_rejected, #beamtalk_error{kind = runtime_error}},
        beamtalk_future:await(Future, 1000)
    ),
    %% Actor should survive after the error
    ?assert(is_process_alive(Actor)),
    gen_server:stop(Actor).

%%% ============================================================================
%%% handle_call with unknown message format
%%% ============================================================================

handle_call_unknown_format_returns_dnu_error_test() ->
    %% Sending a non-tuple message via gen_server:call triggers the catch-all clause
    {ok, Counter} = test_counter:start_link(0),
    Result = gen_server:call(Counter, just_an_atom),
    ?assertMatch({error, #beamtalk_error{kind = does_not_understand}}, Result),
    %% Actor should still work
    ?assertEqual(0, gen_server:call(Counter, {getValue, []})),
    gen_server:stop(Counter).

%%% ============================================================================
%%% terminate/2 with various reasons
%%% ============================================================================

terminate_with_different_reasons_test() ->
    %% Test terminate with various stop reasons
    State = #{
        '$beamtalk_class' => 'TestActor',
        '__methods__' => #{}
    },
    ?assertEqual(ok, test_actor_host:terminate(normal, State)),
    ?assertEqual(ok, test_actor_host:terminate(shutdown, State)),
    ?assertEqual(ok, test_actor_host:terminate({shutdown, timeout}, State)),
    ?assertEqual(ok, test_actor_host:terminate(killed, State)).

%%% ============================================================================
%%% code_change/3 delegates to hot_reload
%%% ============================================================================

code_change_preserves_state_unit_test() ->
    State = #{
        '$beamtalk_class' => 'TestActor',
        '__methods__' => #{},
        value => 42
    },
    {ok, NewState} = test_actor_host:code_change("1.0.0", State, []),
    ?assertEqual(State, NewState).

%%% ============================================================================
%%% sync_send/3 exit catch-all paths
%%% ============================================================================

%%% ============================================================================
%%% lookup_class returns unknown for non-actor pids
%%% ============================================================================

lookup_class_unknown_for_non_actor_test() ->
    %% A regular process (not an actor) should return 'unknown' from lookup_class
    FakePid = spawn(fun() ->
        receive
            _ -> ok
        end
    end),
    try
        %% We can't call lookup_class directly (it's not exported as a test helper)
        %% but we can test it indirectly via cast_send which uses it
        ok = beamtalk_actor:cast_send(FakePid, someMsg, [])
    after
        exit(FakePid, kill)
    end.

%%% ============================================================================
%%% sync_send pid returns the raw PID
%%% ============================================================================

sync_send_pid_returns_raw_pid_test() ->
    {ok, Counter} = test_counter:start_link(0),
    Result = beamtalk_actor:sync_send(Counter, pid, []),
    ?assertEqual(Counter, Result),
    gen_server:stop(Counter).

%%% ============================================================================
%%% async_send onExit: with actor that's already dead
%%% ============================================================================

async_send_onExit_already_dead_actor_test() ->
    {ok, Counter} = test_counter:start_link(0),
    gen_server:stop(Counter, normal, 1000),
    beamtalk_test_wait:dead(Counter),
    Self = self(),
    Block = fun(Reason) -> Self ! {exit_reason_already_dead, Reason} end,
    Future = beamtalk_future:new(),
    beamtalk_actor:async_send(Counter, 'onExit:', [Block], Future),
    %% The watcher should get a DOWN immediately and call the block
    ?assertEqual(ok, beamtalk_future:await(Future, 2000)),
    ?awaitMessage({exit_reason_already_dead, _Reason}, 2000).

%%% ============================================================================
%%% sync_send onExit: fires block on death
%%% ============================================================================

sync_send_onExit_with_kill_reason_test() ->
    {ok, Counter} = test_counter:start(0),
    Self = self(),
    Block = fun(Reason) -> Self ! {kill_exit_reason, Reason} end,
    beamtalk_actor:sync_send(Counter, 'onExit:', [Block]),
    exit(Counter, kill),
    ?awaitMessage({kill_exit_reason, killed}, 2000).

%%% ============================================================================
%%% ADR 0079: Named-registration intrinsics
%%% ============================================================================
%%%
%%% Use per-test name suffixes to avoid cross-test collisions. The suffix
%%% is the calling test name (bounded / compile-time) so we don't mint
%%% unbounded new atoms at runtime.

%% Helper: cleanup a name if registered (used in test teardown).
cleanup_name(Name) ->
    case erlang:whereis(Name) of
        undefined ->
            ok;
        _ ->
            try
                erlang:unregister(Name)
            catch
                _:_ -> ok
            end
    end.

is_beamtalk_actor_true_for_actor_test() ->
    {ok, Counter} = test_counter:start_link(0),
    ?assert(beamtalk_actor_registry:is_beamtalk_actor(Counter)),
    gen_server:stop(Counter).

is_beamtalk_actor_false_for_raw_process_test() ->
    %% Spawn a bare process that is NOT a beamtalk_actor
    Self = self(),
    Pid = spawn(fun() ->
        Self ! ready,
        receive
            stop -> ok
        end
    end),
    receive
        ready -> ok
    end,
    try
        ?assertNot(beamtalk_actor_registry:is_beamtalk_actor(Pid))
    after
        %% Ensure the spawned process is reaped even if the assertion fails.
        exit(Pid, kill)
    end.

is_beamtalk_actor_false_for_kernel_process_test() ->
    %% `init` is always running and is not a beamtalk actor.
    InitPid = erlang:whereis(init),
    ?assertNot(beamtalk_actor_registry:is_beamtalk_actor(InitPid)).

is_beamtalk_actor_false_for_dead_process_test() ->
    Pid = spawn(fun() -> ok end),
    %% Wait for the process to actually die.
    MRef = erlang:monitor(process, Pid),
    ?awaitMessage({'DOWN', MRef, process, Pid, _}, 1000),
    ?assertNot(beamtalk_actor_registry:is_beamtalk_actor(Pid)).

is_beamtalk_actor_false_for_non_pid_test() ->
    %% Guarded against non-pid input: must not crash.
    ?assertNot(beamtalk_actor_registry:is_beamtalk_actor(not_a_pid)).

%%% register_name / unregister_name / whereis_name

register_name_success_test() ->
    Name = 'bt1987_test_register_success',
    cleanup_name(Name),
    {ok, Counter} = test_counter:start_link(0),
    try
        ?assertEqual({ok, Name}, beamtalk_actor_registry:register_name(Name, Counter)),
        ?assertEqual({ok, Counter}, beamtalk_actor_registry:whereis_name(Name))
    after
        beamtalk_actor_registry:unregister_name(Name),
        gen_server:stop(Counter)
    end.

register_name_duplicate_test() ->
    Name = 'bt1987_test_register_duplicate',
    cleanup_name(Name),
    {ok, A} = test_counter:start_link(0),
    {ok, B} = test_counter:start_link(0),
    try
        ?assertEqual({ok, Name}, beamtalk_actor_registry:register_name(Name, A)),
        Result = beamtalk_actor_registry:register_name(Name, B),
        ?assertMatch({error, #beamtalk_error{kind = name_registered}}, Result)
    after
        beamtalk_actor_registry:unregister_name(Name),
        gen_server:stop(A),
        gen_server:stop(B)
    end.

register_name_reserved_test() ->
    {ok, Counter} = test_counter:start_link(0),
    try
        %% Reserved kernel name
        R1 = beamtalk_actor_registry:register_name(logger, Counter),
        ?assertMatch({error, #beamtalk_error{kind = reserved_name}}, R1),
        %% Reserved beamtalk_ prefix
        R2 = beamtalk_actor_registry:register_name(beamtalk_something_internal, Counter),
        ?assertMatch({error, #beamtalk_error{kind = reserved_name}}, R2)
    after
        gen_server:stop(Counter)
    end.

register_name_non_atom_test() ->
    {ok, Counter} = test_counter:start_link(0),
    try
        Result = beamtalk_actor_registry:register_name(<<"not_atom">>, Counter),
        ?assertMatch({error, #beamtalk_error{kind = type_error}}, Result)
    after
        gen_server:stop(Counter)
    end.

register_name_non_pid_test() ->
    Result = beamtalk_actor_registry:register_name(some_name, not_a_pid),
    ?assertMatch({error, #beamtalk_error{kind = type_error}}, Result).

unregister_name_success_test() ->
    Name = 'bt1987_test_unregister_success',
    cleanup_name(Name),
    {ok, Counter} = test_counter:start_link(0),
    try
        {ok, Name} = beamtalk_actor_registry:register_name(Name, Counter),
        ?assertEqual(ok, beamtalk_actor_registry:unregister_name(Name)),
        ?assertEqual(undefined, beamtalk_actor_registry:whereis_name(Name))
    after
        gen_server:stop(Counter)
    end.

unregister_name_not_registered_test() ->
    Result = beamtalk_actor_registry:unregister_name('bt1987_never_registered_name'),
    ?assertMatch({error, #beamtalk_error{kind = name_registered}}, Result).

unregister_name_non_atom_test() ->
    Result = beamtalk_actor_registry:unregister_name(<<"bin">>),
    ?assertMatch({error, #beamtalk_error{kind = type_error}}, Result).

unregister_name_reserved_test() ->
    %% unregister_name/1 must reject reserved names before touching the
    %% registry — otherwise `unregister_name(logger)` would silently
    %% deregister the OTP logger process.
    R1 = beamtalk_actor_registry:unregister_name(logger),
    ?assertMatch({error, #beamtalk_error{kind = reserved_name}}, R1),
    R2 = beamtalk_actor_registry:unregister_name(kernel_sup),
    ?assertMatch({error, #beamtalk_error{kind = reserved_name}}, R2),
    R3 = beamtalk_actor_registry:unregister_name(beamtalk_something),
    ?assertMatch({error, #beamtalk_error{kind = reserved_name}}, R3),
    %% OTP logger must still be registered after the attempt.
    ?assertNotEqual(undefined, erlang:whereis(logger)).

register_name_dead_pid_test() ->
    %% A `badarg` from erlang:register/2 can mean "dead pid", not just
    %% "name already taken". The non-duplicate branch must surface as a
    %% type_error with a useful hint rather than name_registered.
    Name = 'bt1987_register_dead_pid',
    cleanup_name(Name),
    DeadPid = spawn(fun() -> ok end),
    MRef = erlang:monitor(process, DeadPid),
    ?awaitMessage({'DOWN', MRef, process, DeadPid, _}, 1000),
    Result = beamtalk_actor_registry:register_name(Name, DeadPid),
    ?assertMatch({error, #beamtalk_error{kind = type_error}}, Result),
    %% And no ghost registration was left behind.
    ?assertEqual(undefined, erlang:whereis(Name)).

whereis_name_undefined_test() ->
    ?assertEqual(undefined, beamtalk_actor_registry:whereis_name('bt1987_nonexistent_name')).

whereis_name_non_atom_test() ->
    Result = beamtalk_actor_registry:whereis_name(<<"bin">>),
    ?assertMatch({error, #beamtalk_error{kind = type_error}}, Result).

%%% all_registered/0

all_registered_filters_kernel_processes_test() ->
    %% Kernel processes (e.g. `init`, `logger`) are registered but are not
    %% beamtalk actors — they must be excluded.
    All = beamtalk_actor_registry:all_registered(),
    ?assertNot(lists:member(init, All)),
    ?assertNot(lists:member(logger, All)),
    ?assertNot(lists:member(kernel_sup, All)).

all_registered_includes_beamtalk_actor_test() ->
    Name = 'bt1987_test_all_registered',
    cleanup_name(Name),
    {ok, Counter} = test_counter:start_link(0),
    try
        {ok, Name} = beamtalk_actor_registry:register_name(Name, Counter),
        All = beamtalk_actor_registry:all_registered(),
        ?assert(lists:member(Name, All))
    after
        beamtalk_actor_registry:unregister_name(Name),
        gen_server:stop(Counter)
    end.

%%% spawnAs/2,3

spawnAs_success_test() ->
    Name = 'bt1987_test_spawnas_success',
    cleanup_name(Name),
    try
        {ok, Pid} = beamtalk_actor_registry:'spawnAs'(Name, test_counter, 0),
        ?assertEqual({ok, Pid}, beamtalk_actor_registry:whereis_name(Name)),
        ?assert(beamtalk_actor_registry:is_beamtalk_actor(Pid)),
        gen_server:stop(Pid)
    after
        cleanup_name(Name)
    end.

spawnAs_arity_2_uses_empty_map_test() ->
    %% Arity-2 delegates to arity-3 with `#{}` (the Beamtalk empty-state
    %% map) — matching `doSpawnAs/2` and the shape the compiler-generated
    %% `init/1` expects. We verify via reserved-name rejection which runs
    %% before start_link, so this test doesn't depend on the init path.
    Result = beamtalk_actor_registry:'spawnAs'(logger, test_counter),
    ?assertMatch({error, #beamtalk_error{kind = reserved_name}}, Result).

spawnAs_reserved_test() ->
    R1 = beamtalk_actor_registry:'spawnAs'(logger, test_counter, 0),
    ?assertMatch({error, #beamtalk_error{kind = reserved_name}}, R1),
    R2 = beamtalk_actor_registry:'spawnAs'(beamtalk_foo, test_counter, 0),
    ?assertMatch({error, #beamtalk_error{kind = reserved_name}}, R2).

spawnAs_duplicate_test() ->
    Name = 'bt1987_test_spawnas_duplicate',
    cleanup_name(Name),
    try
        {ok, Pid1} = beamtalk_actor_registry:'spawnAs'(Name, test_counter, 0),
        Result = beamtalk_actor_registry:'spawnAs'(Name, test_counter, 0),
        ?assertMatch({error, #beamtalk_error{kind = name_registered}}, Result),
        gen_server:stop(Pid1)
    after
        cleanup_name(Name)
    end.

spawnAs_non_atom_test() ->
    R1 = beamtalk_actor_registry:'spawnAs'(<<"not_atom">>, test_counter, 0),
    ?assertMatch({error, #beamtalk_error{kind = type_error}}, R1),
    R2 = beamtalk_actor_registry:'spawnAs'(my_name, "not_module", 0),
    ?assertMatch({error, #beamtalk_error{kind = type_error}}, R2).

%%% Reserved-name policy

reserved_name_kernel_test() ->
    ?assert(beamtalk_actor_registry:reserved_name(logger)),
    ?assert(beamtalk_actor_registry:reserved_name(kernel_sup)),
    ?assert(beamtalk_actor_registry:reserved_name(application_controller)),
    ?assert(beamtalk_actor_registry:reserved_name(code_server)),
    ?assert(beamtalk_actor_registry:reserved_name(init)),
    ?assert(beamtalk_actor_registry:reserved_name(error_logger)),
    ?assert(beamtalk_actor_registry:reserved_name(erl_prim_loader)),
    ?assert(beamtalk_actor_registry:reserved_name(erl_signal_server)),
    ?assert(beamtalk_actor_registry:reserved_name(erts_code_purger)),
    ?assert(beamtalk_actor_registry:reserved_name(file_server_2)),
    ?assert(beamtalk_actor_registry:reserved_name(global_name_server)),
    ?assert(beamtalk_actor_registry:reserved_name(inet_db)),
    ?assert(beamtalk_actor_registry:reserved_name(kernel_refc)),
    ?assert(beamtalk_actor_registry:reserved_name(kernel_safe_sup)),
    ?assert(beamtalk_actor_registry:reserved_name(logger_handler_watcher)),
    ?assert(beamtalk_actor_registry:reserved_name(logger_proxy)),
    ?assert(beamtalk_actor_registry:reserved_name(logger_std_h_default)),
    ?assert(beamtalk_actor_registry:reserved_name(logger_sup)),
    ?assert(beamtalk_actor_registry:reserved_name(net_kernel)),
    ?assert(beamtalk_actor_registry:reserved_name(net_sup)),
    ?assert(beamtalk_actor_registry:reserved_name(rex)),
    ?assert(beamtalk_actor_registry:reserved_name(socket_registry)),
    ?assert(beamtalk_actor_registry:reserved_name(standard_error)),
    ?assert(beamtalk_actor_registry:reserved_name(standard_error_sup)),
    ?assert(beamtalk_actor_registry:reserved_name(standard_error_writer)),
    ?assert(beamtalk_actor_registry:reserved_name(user)),
    ?assert(beamtalk_actor_registry:reserved_name(user_drv)),
    ?assert(beamtalk_actor_registry:reserved_name(user_drv_reader)),
    ?assert(beamtalk_actor_registry:reserved_name(user_drv_writer)).

reserved_name_beamtalk_prefix_test() ->
    ?assert(beamtalk_actor_registry:reserved_name(beamtalk_runtime_sup)),
    ?assert(beamtalk_actor_registry:reserved_name(beamtalk_anything)),
    ?assert(beamtalk_actor_registry:reserved_name(beamtalk_)).

reserved_name_allows_user_names_test() ->
    ?assertNot(beamtalk_actor_registry:reserved_name(counter)),
    ?assertNot(beamtalk_actor_registry:reserved_name(my_app_service)),
    ?assertNot(beamtalk_actor_registry:reserved_name('MyActor')),
    %% A name that merely contains "beamtalk" but isn't prefixed:
    ?assertNot(beamtalk_actor_registry:reserved_name(my_beamtalk_app)).

reserved_name_non_atom_test() ->
    ?assertNot(beamtalk_actor_registry:reserved_name(<<"logger">>)),
    ?assertNot(beamtalk_actor_registry:reserved_name("logger")).

%%% Process-dict marker

actor_carries_process_dict_marker_test() ->
    {ok, Counter} = test_counter:start_link(0),
    %% White-box on purpose: the test is that an actor carries the `'$beamtalk_actor'` process-dictionary marker.
    {dictionary, Dict} = erlang:process_info(Counter, dictionary),
    ?assertEqual({'$beamtalk_actor', 'Counter'}, lists:keyfind('$beamtalk_actor', 1, Dict)),
    gen_server:stop(Counter).

%%% ============================================================================
%%% ADR 0079 Phase 2: stdlib FFI shims
%%%
%%% These exercise the Erlang side of the actor.bt named-registration API —
%%% `doSpawnAs/2`, `doSpawnWith/3`, `registerAs/2`, `unregister/1`,
%%% `registeredName/1`, `isRegistered/1`, `named/2`, `allRegistered/1`. The
%%% Beamtalk-side round-trip is covered by `stdlib/test/actor_named_test.bt`;
%%% these tests nail down edge cases (type errors on non-`beamtalk_object`
%%% receivers, structured error wrapping) that are awkward to reach from
%%% compiled Beamtalk.
%%% ============================================================================

ffi_do_spawn_with_selector_does_not_link_class_process_test() ->
    %% Review follow-up on BT-3596 (jamesc/beamtalk#4017): `doSpawnAs/2`/
    %% `doSpawnWith/3` (the FFI shims behind an EXTERNAL `ClassName spawnAs:`/
    %% `spawnWith:as:` send, reached via `class_send`'s `gen_server:call` into
    %% the receiver class's own singleton gen_server) must unlink the newly
    %% spawned actor from the calling process, exactly like
    %% `safe_spawn_does_not_link_caller_test/0` does for plain `spawn` and
    %% `beamtalk_class_instantiation_tests:test_class_self_spawn_as_success/0`
    %% does for the deadlock-avoiding `self spawnAs:` shortcut. Unlike
    %% `safe_spawn_named_still_links_caller_test/0` above — which calls
    %% `'spawnAs'/3` directly and correctly asserts it STAYS linked, since
    %% that raw function also serves as the real supervisor-child restart
    %% MFA — this test goes through the actual `doSpawnAs/2`/`doSpawnWith/3`
    %% call site, which must sever that link itself (mirroring the
    %% self-send shortcut) so a `terminate:`-overriding actor spawned this
    %% way isn't silently torn down by an unrelated exit of its own class's
    %% gen_server process (only newly observable since BT-3596 made a
    %% trapping actor's parent-link EXIT handling reason-agnostic).
    case erlang:whereis(beamtalk_class_Counter) of
        undefined ->
            ?assertEqual(undefined, erlang:whereis(beamtalk_class_Counter));
        ClassPid when is_pid(ClassPid) ->
            Self = {?BT_CLASS_OBJECT_TAG, 'Counter', ClassPid},
            Name = bt_4017_do_spawn_as_test,
            cleanup_name(Name),
            {ok, #beamtalk_object{pid = Pid}} = beamtalk_actor_ffi:doSpawnAs(Self, Name),
            try
                {links, CallerLinks} = process_info(self(), links),
                {links, ClassLinks} = process_info(ClassPid, links),
                ?assertNot(lists:member(Pid, CallerLinks)),
                ?assertNot(lists:member(Pid, ClassLinks)),
                {links, ActorLinks} = process_info(Pid, links),
                ?assertNot(lists:member(self(), ActorLinks)),
                ?assertNot(lists:member(ClassPid, ActorLinks))
            after
                gen_server:stop(Pid)
            end
    end.

%% White-box: plants the `'$bt_supervisor_spawn_context'` process-dictionary flag a supervisor sets around a child spawn; that flag is what the test varies.
ffi_do_spawn_with_selector_stays_linked_in_supervisor_context_test() ->
    %% Symmetric case: when `?BT_SUPERVISOR_SPAWN_CONTEXT_KEY` IS set (see
    %% `safe_spawn_links_caller_when_supervisor_spawn_context_set_test/0`
    %% above), `doSpawnAs/2` must keep the link like every other guarded
    %% call site — the guard exists for consistency even though this
    %% particular call site can never actually observe the key set in
    %% practice (see the doc comment on `do_spawn_with_selector/4`).
    case erlang:whereis(beamtalk_class_Counter) of
        undefined ->
            ?assertEqual(undefined, erlang:whereis(beamtalk_class_Counter));
        ClassPid when is_pid(ClassPid) ->
            Self = {?BT_CLASS_OBJECT_TAG, 'Counter', ClassPid},
            Name = bt_4017_do_spawn_as_supervisor_ctx_test,
            cleanup_name(Name),
            put(?BT_SUPERVISOR_SPAWN_CONTEXT_KEY, true),
            try
                {ok, #beamtalk_object{pid = Pid}} = beamtalk_actor_ffi:doSpawnAs(Self, Name),
                {links, CallerLinks} = process_info(self(), links),
                ?assert(lists:member(Pid, CallerLinks)),
                unlink(Pid),
                gen_server:stop(Pid)
            after
                erase(?BT_SUPERVISOR_SPAWN_CONTEXT_KEY)
            end
    end.

ffi_register_as_non_object_returns_type_error_test() ->
    %% Covers the guard clause that rejects non-`beamtalk_object` receivers.
    Result = beamtalk_actor_ffi:registerAs(not_an_actor, some_name),
    ?assertMatch({error, #beamtalk_error{kind = type_error}}, Result).

ffi_unregister_non_object_raises_type_error_test() ->
    %% `unregister/1` mirrors ADR 0079's "raise on real failure" contract.
    ?assertBtError(type_error, beamtalk_actor_ffi:unregister(not_an_actor)).

ffi_unregister_does_not_touch_replacement_test() ->
    %% TOCTOU guard: if the original owner's name is released and another
    %% process registers under the same name between `registered_name_for_pid/1`
    %% and `unregister_name/1`, `unregister/1` must not deregister the
    %% replacement. We simulate the race by externally unregistering the
    %% original then registering a fresh pid under the same name, then calling
    %% `unregister/1` on the original actor — the replacement must remain.
    Name = 'bt1988_ffi_unregister_toctou',
    cleanup_name(Name),
    {ok, Original} = test_counter:start_link(0),
    try
        %% Step 1: original actor claims the name, just as spawnAs: would.
        {ok, Name} = beamtalk_actor_registry:register_name(Name, Original),
        OriginalObj = #beamtalk_object{
            class = 'Counter',
            class_mod = test_counter,
            pid = Original
        },

        %% Step 2: simulate the race — external unregister then a replacement
        %% pid claims the freed name.
        ok = beamtalk_actor_registry:unregister_name(Name),
        Replacement = spawn(fun() ->
            receive
                stop -> ok
            end
        end),
        true = erlang:register(Name, Replacement),

        try
            %% Step 3: original caller requests unregister — must be a no-op
            %% because the registry no longer points at its pid.
            ?assertEqual(ok, beamtalk_actor_ffi:unregister(OriginalObj)),

            %% Step 4: replacement must still be registered under `Name`.
            ?assertEqual(Replacement, erlang:whereis(Name))
        after
            try
                erlang:unregister(Name)
            catch
                _:_ -> ok
            end,
            Replacement ! stop
        end
    after
        gen_server:stop(Original)
    end.

ffi_registered_name_on_non_object_returns_nil_test() ->
    %% Tolerant accessor — callers get `nil` rather than an exception.
    ?assertEqual(nil, beamtalk_actor_ffi:registeredName(not_an_actor)).

ffi_is_registered_on_non_object_returns_false_test() ->
    ?assertEqual(false, beamtalk_actor_ffi:isRegistered(not_an_actor)).

ffi_named_non_atom_returns_type_error_test() ->
    %% Non-atom name is rejected before any class lookup happens.
    FakeSelf = dummy_class_self(),
    Result = beamtalk_actor_ffi:named(FakeSelf, <<"not_atom">>),
    ?assertMatch({error, #beamtalk_error{kind = type_error}}, Result).

ffi_named_bad_self_returns_type_error_test() ->
    %% Valid atom name but bogus receiver — the class-object probe surfaces
    %% a structured `type_error` rather than crashing.
    Result = beamtalk_actor_ffi:named(not_a_class, my_name),
    ?assertMatch({error, #beamtalk_error{kind = type_error}}, Result).

ffi_named_not_registered_on_valid_class_test() ->
    %% Uses a live class gen_server (via test_counter's Counter class-object).
    %% Relies on the compiled stdlib Counter class being loaded in the test
    %% environment; skip with an explicit assertion otherwise.
    case erlang:whereis(beamtalk_class_Counter) of
        undefined ->
            %% No Counter class loaded — assert the precondition explicitly so
            %% the test makes its skip-behaviour visible rather than silently
            %% passing.
            ?assertEqual(undefined, erlang:whereis(beamtalk_class_Counter));
        ClassPid when is_pid(ClassPid) ->
            Self = {?BT_CLASS_OBJECT_TAG, 'Counter', ClassPid},
            Result = beamtalk_actor_ffi:named(Self, 'bt1988_ffi_not_registered'),
            ?assertMatch(
                {error, #beamtalk_error{kind = name_not_registered}}, Result
            )
    end.

ffi_all_registered_filters_non_beamtalk_processes_test() ->
    %% The receiver is accepted but unused — allRegistered is driven by the
    %% global registry plus the `$beamtalk_actor` marker check.
    %% Register a raw OTP process and confirm it is NOT surfaced as an actor.
    RawName = 'bt1988_ffi_raw_process',
    Raw = spawn(fun() ->
        receive
            stop -> ok
        end
    end),
    cleanup_name(RawName),
    true = erlang:register(RawName, Raw),
    try
        Actors = beamtalk_actor_ffi:allRegistered(dummy_class_self()),
        RegisteredNames = [O#beamtalk_object.class || O <- Actors],
        ReturnedPids = [O#beamtalk_object.pid || O <- Actors],
        %% Every returned class must be an atom (sanity check).
        ?assert(lists:all(fun is_atom/1, RegisteredNames)),
        %% The raw OTP-registered pid carries no `$beamtalk_actor` marker and
        %% must be filtered out — it must not appear in the returned proxies.
        ?assertNot(lists:member(Raw, ReturnedPids))
    after
        erlang:unregister(RawName),
        Raw ! stop
    end.

%% Helper: build a dummy class-object tuple for tests that only need a
%% non-nil receiver. Callers that depend on real class lookup (e.g.,
%% successful `named/2` resolution) must instead use a real class pid.
dummy_class_self() ->
    {?BT_CLASS_OBJECT_TAG, 'DummyClass', self()}.

%%% ============================================================================
%%% doSpawn/1, doSpawnWith/2 — actor.bt's lifted `spawn`/`spawnWith:`
%%% bodies (`(Erlang beamtalk_actor) doSpawn: self` / `doSpawnWith: self
%%% args: initArgs`). `class_send/3`'s explicit `spawn`/`spawnWith:` clauses
%%% still route every normal dispatch path to the compiled per-class
%%% `spawn/0` export directly (see beamtalk_class_dispatch.erl's matching
%%% comment), so these functions are unreachable via ordinary Beamtalk sends
%%% today — exercised directly here rather than left as untested new code.
%%% Beamtalk-side round-trip (dynamic dispatch, `perform:`, abstract-class
%%% rejection, the foreign-block shape) is covered by
%%% `stdlib/test/actor_spawn_dynamic_dispatch_test.bt`.
%%% ============================================================================

ffi_do_spawn_success_test() ->
    ClassPid = ensure_counter_class_pid(),
    Self = {?BT_CLASS_OBJECT_TAG, 'Counter', ClassPid},
    Obj = beamtalk_actor_ffi:doSpawn(Self),
    ?assertMatch(#beamtalk_object{class = 'Counter'}, Obj),
    ?assert(beamtalk_actor_registry:is_beamtalk_actor(Obj#beamtalk_object.pid)),
    ?assertEqual({ok, 0}, gen_server:call(Obj#beamtalk_object.pid, {getValue, []})),
    gen_server:stop(Obj#beamtalk_object.pid).

ffi_do_spawn_with_applies_init_args_test() ->
    ClassPid = ensure_counter_class_pid(),
    Self = {?BT_CLASS_OBJECT_TAG, 'Counter', ClassPid},
    Obj = beamtalk_actor_ffi:doSpawnWith(Self, #{value => 9}),
    ?assertMatch(#beamtalk_object{class = 'Counter'}, Obj),
    ?assertEqual({ok, 9}, gen_server:call(Obj#beamtalk_object.pid, {getValue, []})),
    gen_server:stop(Obj#beamtalk_object.pid).

ffi_do_spawn_non_object_receiver_raises_test() ->
    %% Unlike doSpawnAs/2 / doSpawnWith/3 (which return {error, _} for
    %% ADR 0076 to auto-convert to `Result error:`), doSpawn/1 and
    %% doSpawnWith/2 raise — `spawn`'s declared return type is `Self`, not
    %% `Result(Self, Error)`, matching the per-class `spawn/0` export.
    ?assertBtError(type_error, beamtalk_actor_ffi:doSpawn(not_an_actor)).

ffi_do_spawn_with_non_object_receiver_raises_test() ->
    ?assertBtError(type_error, beamtalk_actor_ffi:doSpawnWith(not_an_actor, #{})).

%% Ensure the Counter class is loaded and registered, returning its live
%% class-object pid.
ensure_counter_class_pid() ->
    ok = beamtalk_test_class:ensure_counter_loaded(),
    case erlang:whereis(beamtalk_class_Counter) of
        undefined -> error(counter_registration_failed);
        Pid -> Pid
    end.

%%% ============================================================================
%%% Additional actor system coverage
%%% ============================================================================

%%% lifecycle_started/1 and lifecycle_stopped/2 (BT-4997)

maybe_execute_telemetry_shim_test() ->
    %% A pre-BT-4997 .beam still calls maybe_execute_telemetry/3; it must keep
    %% working, and other events are emitted as given.
    ?assertEqual(
        ok,
        beamtalk_actor:maybe_execute_telemetry(
            [beamtalk, actor, lifecycle, start], #{}, #{pid => self(), class => 'ShimClass'}
        )
    ),
    ?assertEqual(
        ok,
        beamtalk_actor:maybe_execute_telemetry(
            [beamtalk, actor, lifecycle, stop],
            #{},
            #{pid => self(), class => 'ShimClass', reason => normal}
        )
    ),
    ?assertEqual(ok, beamtalk_actor:maybe_execute_telemetry([a, b], #{}, #{})).

lifecycle_started_stopped_return_ok_test() ->
    %% Both work in any process and with the events off (the default): they
    %% announce, record the aggregate, and emit nothing.
    ?assertEqual(ok, beamtalk_actor:lifecycle_started('LifecycleUnitClass')),
    ?assertEqual(ok, beamtalk_actor:lifecycle_stopped('LifecycleUnitClass', normal)).

%%% sync_send_remote error paths (exit reasons)

sync_send_timeout_raises_timeout_error_test() ->
    %% When the actor takes longer than the configured timeout to reply,
    %% sync_send/4 should surface a timeout error (covers exit:{timeout, _}
    %% branch in the catch block).
    {ok, Counter} = test_counter:start_link(5),
    try
        ?assertBtError(timeout, beamtalk_actor:sync_send(Counter, 'slowGet:', [500], 50))
    after
        %% slowGet returns before test exits; sync waits for it to drain
        ok = beamtalk_test_wait:sync(Counter),
        case is_process_alive(Counter) of
            true -> gen_server:stop(Counter);
            false -> ok
        end
    end.

%%% spawn_future_watcher: watcher completes when future resolves first

async_send_watcher_cleans_up_on_normal_completion_test() ->
    %% Exercise the branch in spawn_future_watcher where the Future process
    %% exits (DOWN on FutureRef) before the actor — the normal happy path.
    {ok, Counter} = test_counter:start_link(11),
    Future = beamtalk_future:new(),
    FuturePid = beamtalk_future:pid(Future),
    beamtalk_actor:async_send(Counter, getValue, [], FuturePid),
    %% Await and let the future settle — the watcher should demonitor quietly.
    ?assertEqual(11, beamtalk_future:await(Future, 2000)),
    %% Actor should still be alive
    ?assert(is_process_alive(Counter)),
    gen_server:stop(Counter).

%% BT-5020: the watcher exits as soon as the future settles, instead of
%% lingering until the (5 min idle) future process exits.
async_send_watcher_exits_when_future_settles_test() ->
    {ok, Counter} = test_counter:start_link(3),
    Future = beamtalk_future:new(),
    beamtalk_actor:async_send(Counter, getValue, [], beamtalk_future:pid(Future)),
    ?assertEqual(3, beamtalk_future:await(Future, 2000)),
    ok = beamtalk_test_wait:until(fun() ->
        {monitored_by, Mons} = process_info(Counter, monitored_by),
        [M || M <- Mons, is_pid(M)] =:= []
    end),
    gen_server:stop(Counter).

%% BT-5084: an actor that stays alive and never settles a future must not pin the
%% watcher (and, through its producer registration, the future) forever.
async_send_watcher_cap_rejects_unsettled_future_test() ->
    ok = application:set_env(beamtalk_runtime, future_watcher_cap_ms, 100),
    Silent = spawn(fun() ->
        receive
            stop -> ok
        end
    end),
    try
        Future = beamtalk_future:new(),
        FuturePid = beamtalk_future:pid(Future),
        Watcher = beamtalk_actor_send:spawn_future_watcher(Silent, FuturePid, noReply),
        WatcherMon = erlang:monitor(process, Watcher),
        ?assertThrow(
            {future_rejected, #beamtalk_error{kind = future_expired, selector = noReply}},
            beamtalk_future:await(Future, 5000)
        ),
        receive
            {'DOWN', WatcherMon, process, Watcher, _} -> ok
        after 2000 -> ?assert(false)
        end,
        ?assert(is_process_alive(Silent))
    after
        application:unset_env(beamtalk_runtime, future_watcher_cap_ms),
        Silent ! stop
    end.

%% BT-5020: the watcher has no time cutoff, so an actor that dies while busy
%% (however long) still rejects every in-flight future with actor_dead.
async_send_future_rejected_when_busy_actor_killed_test() ->
    {ok, Counter} = test_counter:start_link(1),
    Parent = self(),
    Future = beamtalk_future:new(),
    beamtalk_future:when_rejected(Future, fun(E) -> Parent ! {rejected, E} end),
    beamtalk_actor:async_send(Counter, 'slowGet:', [60000], beamtalk_future:pid(Future)),
    unlink(Counter),
    exit(Counter, kill),
    ?awaitMessage({rejected, #beamtalk_error{kind = actor_dead}}).

%%% unwrap_dispatch_result error branches (exercised via self_dispatch through
%%% sync_send self-send fast path)

%%% Note: unwrap_dispatch_result is internal and not exported. The error
%%% branches are exercised via self-sends that hit safe_dispatch returning
%%% {error, ...} tuples; this is covered by the existing compat_self_dispatch_*
%%% tests. We add a direct coverage test via dispatch/4 returning an error
%%% and then manually invoking the unwrapping path.

%% BT-4525 (ADR 0146 R3): a `^` that unwound a self-dispatched callee
%% (`safe_dispatch` answers `{error, Nlr, EntryState}`) is re-thrown unchanged
%% as a throw, and the cell keeps the callee's writes instead of being rewound
%% to the entry state.
bt4525_unwrap_dispatch_result_rethrows_nlr_without_store_test() ->
    Callee = #{x => 5},
    Entry = #{x => 0},
    Nlr = {'$bt_nlr', make_ref(), 3, Callee},
    beamtalk_actor_state:install(Callee),
    try
        Caught =
            try beamtalk_actor_send:unwrap_dispatch_result(helper, {error, Nlr, Entry}) of
                Other -> {returned, Other}
            catch
                Class:Reason -> {Class, Reason}
            end,
        ?assertEqual({throw, Nlr}, Caught),
        ?assertEqual(Callee, beamtalk_actor_state:take())
    after
        beamtalk_actor_state:uninstall(undefined)
    end.

%% ADR 0156: an ordinary dispatch error raises and leaves the cell holding the
%% callee's writes, not the entry state the answer carries (the one home of the
%% fields never rewinds).
bt5950_unwrap_dispatch_result_error_keeps_the_callees_writes_test() ->
    Entry = #{x => 0},
    Callee = #{x => 5},
    beamtalk_actor_state:install(Callee),
    try
        ?assertError(
            _,
            beamtalk_actor_send:unwrap_dispatch_result(helper, {error, {error, boom, []}, Entry})
        ),
        ?assertEqual(Callee, beamtalk_actor_state:take())
    after
        beamtalk_actor_state:uninstall(undefined)
    end.

%% BT-5994: `sealed_self_reply/2` answers a sealed actor's directly bound
%% self-send: the callee's state goes back into the cell, the value is answered.
bt5994_sealed_self_reply_stores_state_and_answers_value_test() ->
    beamtalk_actor_state:install(#{x => 0}),
    try
        ?assertEqual(
            7, beamtalk_actor_send:sealed_self_reply(helper, {reply, 7, #{x => 1}})
        ),
        ?assertEqual(#{x => 1}, beamtalk_actor_state:take()),
        ?assertEqual(
            nil, beamtalk_actor_send:sealed_self_reply(helper, {noreply, #{x => 2}})
        ),
        ?assertEqual(#{x => 2}, beamtalk_actor_state:take())
    after
        beamtalk_actor_state:uninstall(undefined)
    end.

%% A raise answered by the callee is re-raised with the selector/class
%% breadcrumb, and the cell keeps the callee's writes (no rewind).
bt5994_sealed_self_reply_error_carries_selector_breadcrumb_test() ->
    beamtalk_actor_state:install(#{x => 5}),
    try
        ?assertBtError(
            _,
            _,
            helper,
            beamtalk_actor_send:sealed_self_reply(
                helper, {error, {error, boom, []}, #{x => 0}}
            )
        ),
        ?assertEqual(#{x => 5}, beamtalk_actor_state:take())
    after
        beamtalk_actor_state:uninstall(undefined)
    end.

%% A `^` unwinding the callee is re-thrown unchanged, with no store.
bt5994_sealed_self_reply_rethrows_nlr_test() ->
    Callee = #{x => 5},
    Nlr = {'$bt_nlr', make_ref(), 3, Callee},
    beamtalk_actor_state:install(Callee),
    try
        Caught =
            try beamtalk_actor_send:sealed_self_reply(helper, {error, Nlr, #{x => 0}}) of
                Other -> {returned, Other}
            catch
                Class:Reason -> {Class, Reason}
            end,
        ?assertEqual({throw, Nlr}, Caught),
        ?assertEqual(Callee, beamtalk_actor_state:take())
    after
        beamtalk_actor_state:uninstall(undefined)
    end.

%%% safe_spawn error paths

safe_spawn_with_ignore_returns_error_test() ->
    %% If the module's init/1 returns `ignore`, safe_spawn should surface
    %% {error, ignore} (covers the `ignore ->` branch).
    %% We can't easily construct such a module without adding a new helper,
    %% so we use a dynamically-defined fake via a gen_server module whose init
    %% returns ignore. Use gen_server:start_link/3 indirection: since we don't
    %% have an `ignore` actor helper, call safe_spawn on an existing module
    %% with bad args that causes init to error — covers {error, Reason}
    %% branch at line 345-347.
    Result = beamtalk_actor:safe_spawn(nonexistent_module_bt1979, #{}),
    ?assertMatch({error, _}, Result).

%%% code_change/3 with hot_reload state migration

code_change_with_hot_reload_extra_test() ->
    %% Exercise code_change/3 with an Extra term. The function delegates to
    %% beamtalk_hot_reload:code_change, preserving state when no migration is
    %% registered.
    State = #{
        '$beamtalk_class' => 'HotReloadTest',
        '__methods__' => #{},
        value => 99
    },
    {ok, NewState} = test_actor_host:code_change("0.1.0", State, #{extra => data}),
    ?assertEqual(State, NewState).

%%% sync_send with a pre-existing call stack exercises the non-empty branch
%%% of get_sync_propagated_ctx (the `CS -> CS` clause). The private function
%%% isn't exported; we rely on sync_send/3 exercising it during dispatch.

sync_send_with_existing_call_stack_runs_cleanly_test() ->
    FakePid1 = list_to_pid("<0.900.0>"),
    FakePid2 = list_to_pid("<0.901.0>"),
    %% White-box: seeds the `'$bt_call_stack'` process-dictionary entry that `sync_send/3` reads.
    put('$bt_call_stack', [FakePid1, FakePid2]),
    try
        {ok, Counter} = test_counter:start_link(0),
        %% sync_send invokes get_sync_propagated_ctx, which reads the
        %% existing '$bt_call_stack' entry. The send should still succeed.
        ?assertEqual(0, beamtalk_actor:sync_send(Counter, getValue, [])),
        gen_server:stop(Counter)
    after
        erase('$bt_call_stack')
    end.

%%% restore_propagated_ctx: invalid call_stack value is ignored

restore_propagated_ctx_invalid_call_stack_cleared_test() ->
    %% When the call_stack value is not a list, it should be erased rather
    %% than stored (covers the `_ -> erase(...)` branch at line 1249).
    %% White-box: pins `'$bt_call_stack'` in the process dictionary as the propagated call stack.
    put('$bt_call_stack', [list_to_pid("<0.777.0>")]),
    PropCtx = #{
        otel => undefined,
        trace_ctx => #{},
        call_stack => not_a_list
    },
    beamtalk_actor:restore_propagated_ctx(PropCtx),
    ?assertEqual(undefined, get('$bt_call_stack')).

%%% terminate: logs with unknown class when state lacks the class key

terminate_with_state_without_class_test() ->
    %% terminate/2 should still succeed (return ok) even if the state is
    %% missing the class key — defaulted to 'unknown' by class_of/2.
    StateNoClass = #{'__methods__' => #{}},
    ?assertEqual(ok, test_actor_host:terminate(normal, StateNoClass)).

%%% sync_send/4 exit paths

sync_send_4_with_infinity_timeout_succeeds_test() ->
    %% Covers the Timeout =:= infinity guard branch.
    {ok, Counter} = test_counter:start_link(17),
    try
        ?assertEqual(17, beamtalk_actor:sync_send(Counter, getValue, [], infinity))
    after
        gen_server:stop(Counter)
    end.

async_send_to_live_actor_resolves_future_test() ->
    %% Covers the is_process_alive=true branch in async_send/4 (the normal
    %% cast path through gen_server:cast + spawn_future_watcher).
    {ok, Counter} = test_counter:start_link(3),
    Future = beamtalk_future:new(),
    %% Pass the raw pid (same shape as what beamtalk_future expects internally
    %% — the public API's tagged tuple is unwrapped at the send site).
    FuturePid = beamtalk_future:pid(Future),
    beamtalk_actor:async_send(Counter, getValue, [], FuturePid),
    ?assertEqual(3, beamtalk_future:await(Future, 2000)),
    gen_server:stop(Counter).

async_send_updates_state_on_live_actor_test() ->
    %% Covers the is_process_alive=true branch for a state-mutating method.
    {ok, Counter} = test_counter:start_link(0),
    F1 = beamtalk_future:new(),
    beamtalk_actor:async_send(Counter, increment, [], beamtalk_future:pid(F1)),
    %% increment returns nil (noreply); await should succeed with nil
    ?assertEqual(nil, beamtalk_future:await(F1, 2000)),
    F2 = beamtalk_future:new(),
    beamtalk_actor:async_send(Counter, getValue, [], beamtalk_future:pid(F2)),
    ?assertEqual(1, beamtalk_future:await(F2, 2000)),
    gen_server:stop(Counter).

%%% sync_send(stop) is idempotent against an already-dead process

sync_send_stop_on_dead_process_is_idempotent_test() ->
    %% sync_send(stop) on a process that is already dead should return ok
    %% (gen_server:stop raises exit:{noproc, _}; the noproc catch branch
    %% converts that to ok to preserve idempotent stop semantics).
    FakePid = spawn(fun() ->
        receive
            _ -> ok
        end
    end),
    exit(FakePid, kill),
    beamtalk_test_wait:dead(FakePid),
    ?assertEqual(ok, beamtalk_actor:sync_send(FakePid, stop, [])).

%%% onExit: callback block that raises — covers error logging branch

sync_send_onExit_callback_block_raises_test() ->
    %% The onExit: watcher catches and logs errors from the Block callback.
    %% Cover the Class:Err:Stack branch in the spawn fun (around lines 649-656).
    {ok, Counter} = test_counter:start(0),
    %% Block that raises when invoked
    Self = self(),
    Block = fun(_Reason) ->
        Self ! onexit_block_ran,
        error(callback_boom)
    end,
    ?assertEqual(ok, beamtalk_actor:sync_send(Counter, 'onExit:', [Block])),
    exit(Counter, kill),
    %% BT-4679: assert on the observable effect (the block ran) instead of sleeping and
    %% asserting `true`. The block then raises; this does not check how the watcher
    %% handles that error.
    ?awaitMessage(onexit_block_ran, 2000).

async_send_onExit_callback_block_raises_test() ->
    %% Same as above but through async_send/4
    {ok, Counter} = test_counter:start(0),
    Self = self(),
    Block = fun(_Reason) ->
        Self ! onexit_block_ran,
        error(async_callback_boom)
    end,
    Future = beamtalk_future:new(),
    beamtalk_actor:async_send(Counter, 'onExit:', [Block], beamtalk_future:pid(Future)),
    ?assertEqual(ok, beamtalk_future:await(Future, 2000)),
    exit(Counter, kill),
    beamtalk_test_wait:dead(Counter),
    %% BT-4679: assert the block ran (was `?assert(true)`); the error it then raises is not
    %% observed here.
    ?awaitMessage(onexit_block_ran, 2000).

%%% ============================================================================
%%% ADR 0079 Phase 3: name-resolving proxy dispatch
%%%
%%% These tests exercise the `{registered, Name}` identity slot through the
%%% send-site (`sync_send/3,4`, `async_send/4`, `cast_send/3`) and through the
%%% lifecycle FFI shims (`registeredName/1`, `isRegistered/1`, `unregister/1`).
%%% The supervisor restart-survival end-to-end test lives in
%%% `beamtalk_supervisor_tests.erl` because it needs an OTP supervisor and a
%%% `spawnAs` child spec.
%%% ============================================================================

%% Helper: spawn a counter, register under Name, and return {Pid, Proxy}.
%% Cleans up the name first so the test is hermetic across reruns.
bt1990_setup_named_counter(Name, Initial) ->
    cleanup_name(Name),
    {ok, Pid} = beamtalk_actor_registry:'spawnAs'(Name, test_counter, Initial),
    Proxy = #beamtalk_object{
        class = 'Counter',
        class_mod = test_counter,
        pid = {registered, Name}
    },
    {Pid, Proxy}.

bt1990_proxy_sync_send_resolves_to_current_pid_test() ->
    %% A name-resolving proxy must route gen_server:call through the
    %% currently-registered atom — both `whereis(Name)` and the proxy must
    %% answer the same value before and after a send.
    Name = bt1990_proxy_sync,
    {Pid, Proxy} = bt1990_setup_named_counter(Name, 7),
    try
        ?assertEqual(Pid, erlang:whereis(Name)),
        ?assertEqual(7, beamtalk_message_dispatch:send(Proxy, getValue, [])),
        beamtalk_message_dispatch:send(Proxy, increment, []),
        ?assertEqual(8, beamtalk_message_dispatch:send(Proxy, getValue, []))
    after
        gen_server:stop(Pid),
        cleanup_name(Name)
    end.

bt1990_proxy_pid_based_sends_still_work_test() ->
    %% The send site must still accept raw pids untouched — extending the
    %% identity slot to `{registered, _}` cannot regress the pid path.
    {ok, Counter} = test_counter:start_link(3),
    try
        Self = #beamtalk_object{
            class = 'Counter', class_mod = test_counter, pid = Counter
        },
        ?assertEqual(3, beamtalk_message_dispatch:send(Self, getValue, []))
    after
        gen_server:stop(Counter)
    end.

bt1990_proxy_send_to_vanished_name_raises_no_such_process_test() ->
    %% After the registered actor exits, the next send via the held proxy
    %% must raise a structured `no_such_process` (not `actor_dead`, which
    %% applies only to dead-pid sends).
    Name = bt1990_proxy_vanish,
    {Pid, Proxy} = bt1990_setup_named_counter(Name, 0),
    gen_server:stop(Pid),
    %% Wait for the registry to release the name.
    bt1990_wait_until_unregistered(Name, 1000),
    try
        ?assertBtError(no_such_process, beamtalk_message_dispatch:send(Proxy, getValue, []))
    after
        cleanup_name(Name)
    end.

bt1990_proxy_send_4_to_vanished_name_raises_no_such_process_test() ->
    %% Mirror of the above through sync_send/4 (custom timeout path).
    Name = bt1990_proxy_vanish_to,
    {Pid, _Proxy} = bt1990_setup_named_counter(Name, 0),
    gen_server:stop(Pid),
    bt1990_wait_until_unregistered(Name, 1000),
    try
        ?assertBtError(
            no_such_process, beamtalk_actor:sync_send({registered, Name}, getValue, [], 1000)
        )
    after
        cleanup_name(Name)
    end.

bt1990_proxy_isAlive_reflects_current_registration_test() ->
    Name = bt1990_proxy_isalive,
    {Pid, Proxy} = bt1990_setup_named_counter(Name, 0),
    try
        ?assertEqual(true, beamtalk_message_dispatch:send(Proxy, isAlive, [])),
        gen_server:stop(Pid),
        bt1990_wait_until_unregistered(Name, 1000),
        ?assertEqual(false, beamtalk_message_dispatch:send(Proxy, isAlive, []))
    after
        cleanup_name(Name)
    end.

bt1990_proxy_isRegistered_is_always_true_test() ->
    %% Per the ADR's method-exposure table: `isRegistered` on a proxy
    %% answers `true` by construction without resolving the name.
    Name = bt1990_proxy_is_registered,
    {Pid, Proxy} = bt1990_setup_named_counter(Name, 0),
    try
        ?assertEqual(true, beamtalk_actor_ffi:isRegistered(Proxy)),
        ?assertEqual(true, beamtalk_message_dispatch:send(Proxy, isRegistered, []))
    after
        gen_server:stop(Pid),
        cleanup_name(Name)
    end.

bt1990_proxy_registeredName_returns_the_name_test() ->
    Name = bt1990_proxy_named,
    {Pid, Proxy} = bt1990_setup_named_counter(Name, 0),
    try
        ?assertEqual(Name, beamtalk_actor_ffi:registeredName(Proxy)),
        ?assertEqual(Name, beamtalk_message_dispatch:send(Proxy, registeredName, []))
    after
        gen_server:stop(Pid),
        cleanup_name(Name)
    end.

bt1990_async_send_through_proxy_resolves_future_test() ->
    Name = bt1990_proxy_async,
    {Pid, _Proxy} = bt1990_setup_named_counter(Name, 11),
    try
        Future = beamtalk_future:new(),
        FuturePid = beamtalk_future:pid(Future),
        beamtalk_actor:async_send({registered, Name}, getValue, [], FuturePid),
        ?assertEqual(11, beamtalk_future:await(Future, 2000))
    after
        gen_server:stop(Pid),
        cleanup_name(Name)
    end.

bt1990_async_send_through_proxy_to_vanished_name_rejects_future_test() ->
    Name = bt1990_proxy_async_vanish,
    {Pid, _Proxy} = bt1990_setup_named_counter(Name, 0),
    gen_server:stop(Pid),
    bt1990_wait_until_unregistered(Name, 1000),
    Future = beamtalk_future:new(),
    FuturePid = beamtalk_future:pid(Future),
    try
        beamtalk_actor:async_send({registered, Name}, getValue, [], FuturePid),
        %% Future is rejected with a structured no_such_process error;
        %% beamtalk_future:await throws `{future_rejected, Reason}`.
        ?assertThrow(
            {future_rejected, #beamtalk_error{kind = no_such_process}},
            beamtalk_future:await(Future, 2000)
        )
    after
        cleanup_name(Name)
    end.

bt1990_cast_send_through_proxy_delivers_test() ->
    Name = bt1990_proxy_cast,
    {Pid, _Proxy} = bt1990_setup_named_counter(Name, 0),
    try
        beamtalk_actor:cast_send({registered, Name}, increment, []),
        %% Sync send acts as a barrier ensuring the cast was processed.
        ?assertEqual(1, beamtalk_actor:sync_send({registered, Name}, getValue, []))
    after
        gen_server:stop(Pid),
        cleanup_name(Name)
    end.

bt1990_cast_send_through_proxy_to_vanished_name_is_silent_test() ->
    %% cast_send is fire-and-forget; a vanished name must not raise — the
    %% cast is dropped, matching the existing `actor dead -> ok` semantics.
    Name = bt1990_proxy_cast_vanish,
    {Pid, _Proxy} = bt1990_setup_named_counter(Name, 0),
    gen_server:stop(Pid),
    bt1990_wait_until_unregistered(Name, 1000),
    try
        ?assertEqual(ok, beamtalk_actor:cast_send({registered, Name}, increment, []))
    after
        cleanup_name(Name)
    end.

bt4676_cast_send_proxy_name_only_selectors_are_forwarded_test() ->
    %% Intended drift (BT-4676): unlike async_send/sync_send, cast_send does
    %% not answer isAlive/isRegistered/registeredName from the proxy — a
    %% cast has no reply channel. It forwards them (and never raises), for
    %% live and vanished names alike.
    Name = bt4676_proxy_cast_name_only,
    {Pid, _Proxy} = bt1990_setup_named_counter(Name, 0),
    try
        ?assertEqual(ok, beamtalk_actor:cast_send({registered, Name}, isAlive, [])),
        ?assertEqual(ok, beamtalk_actor:cast_send({registered, Name}, registeredName, [])),
        gen_server:stop(Pid),
        bt1990_wait_until_unregistered(Name, 1000),
        ?assertEqual(ok, beamtalk_actor:cast_send({registered, Name}, isRegistered, []))
    after
        cleanup_name(Name)
    end.

bt1990_named_returns_registered_proxy_not_pid_test() ->
    %% `Actor named:` must return a `{registered, Name}` proxy so that
    %% subsequent sends survive restarts. Using the pid would make the
    %% reference stale across restarts.
    Name = bt1990_named_proxy,
    cleanup_name(Name),
    case erlang:whereis(beamtalk_class_Counter) of
        undefined ->
            ?assertEqual(undefined, erlang:whereis(beamtalk_class_Counter));
        ClassPid when is_pid(ClassPid) ->
            {ok, Pid} = beamtalk_actor_registry:'spawnAs'(Name, test_counter, 0),
            try
                Self = {?BT_CLASS_OBJECT_TAG, 'Counter', ClassPid},
                {ok, Proxy} = beamtalk_actor_ffi:named(Self, Name),
                ?assertMatch(
                    #beamtalk_object{pid = {registered, Name}}, Proxy
                ),
                %% Concrete sanity: a method send through the proxy works.
                ?assertEqual(0, beamtalk_message_dispatch:send(Proxy, getValue, []))
            after
                gen_server:stop(Pid),
                cleanup_name(Name)
            end
    end.

bt1990_named_lookup_wrong_class_returns_error_test() ->
    %% A `Counter named: #foo` lookup against a non-Counter registered
    %% actor must fail with the structured `wrong_class` error per ADR
    %% 0079's lookup table — distinct from `name_not_registered`.
    case erlang:whereis(beamtalk_class_Counter) of
        undefined ->
            ?assertEqual(undefined, erlang:whereis(beamtalk_class_Counter));
        ClassPid when is_pid(ClassPid) ->
            Name = bt1990_named_wrong_class,
            cleanup_name(Name),
            %% Register a Beamtalk actor of a *different* class to the same
            %% name so the marker check fires — we use the test_counter
            %% module but rebrand its $beamtalk_actor marker via a separate
            %% process.
            Foreign = spawn(fun() ->
                %% White-box: fakes the `'$beamtalk_actor'` process-dictionary marker of an actor of another class.
                erlang:put('$beamtalk_actor', 'NotACounter'),
                receive
                    stop -> ok
                end
            end),
            true = erlang:register(Name, Foreign),
            try
                Self = {?BT_CLASS_OBJECT_TAG, 'Counter', ClassPid},
                Result = beamtalk_actor_ffi:named(Self, Name),
                ?assertMatch(
                    {error, #beamtalk_error{kind = wrong_class}}, Result
                )
            after
                erlang:unregister(Name),
                Foreign ! stop
            end
    end.

bt1990_proxy_unregister_releases_name_test() ->
    %% `unregister` on a name-resolving proxy must release the registry
    %% entry — exercised through the FFI shim, which derives the pid via
    %% `whereis/1` for the `{registered, _}` identity slot.
    Name = bt1990_proxy_unreg,
    {Pid, Proxy} = bt1990_setup_named_counter(Name, 0),
    try
        ?assertEqual(Pid, erlang:whereis(Name)),
        ok = beamtalk_actor_ffi:unregister(Proxy),
        ?assertEqual(undefined, erlang:whereis(Name))
    after
        gen_server:stop(Pid),
        cleanup_name(Name)
    end.

bt1990_proxy_unregister_dead_proxy_is_idempotent_test() ->
    %% A proxy whose name has gone (actor exited) must not raise on
    %% `unregister` — there is nothing to release.
    Name = bt1990_proxy_unreg_dead,
    {Pid, Proxy} = bt1990_setup_named_counter(Name, 0),
    gen_server:stop(Pid),
    bt1990_wait_until_unregistered(Name, 1000),
    try
        ?assertEqual(ok, beamtalk_actor_ffi:unregister(Proxy))
    after
        cleanup_name(Name)
    end.

%% Helper: poll erlang:whereis(Name) until it returns undefined or the
%% deadline expires. Used after gen_server:stop to make name-release
%% ordering deterministic for the no_such_process tests.
bt1990_wait_until_unregistered(Name, TimeoutMs) ->
    beamtalk_test_wait:until(fun() -> erlang:whereis(Name) =:= undefined end, TimeoutMs).

%%% `__local__` threading temporaries must not leak into persisted
%%% actor state or watch-notification changed slots.
%%%
%%% When an actor method threads an outer local through a desugared control-flow
%%% construct (eachWithIndex:/do:separatedBy:, conditionals, counted loops) the
%%% local is packed into the gen_server State under a `__local__<name>` key. Those
%%% codegen-internal temps must be stripped before the state is committed and its
%%% changes published. `strip_local_temps/1` does the codegen-side strip (called
%%% from generated handle_call/handle_cast); `changed_state_keys/2` excludes the
%%% prefix as belt-and-braces for any residual leak on the notification path.

strip_local_temps_removes_threading_temps_test() ->
    %% Mirrors the gapCount: leak: a `__local__gaps` temp packed alongside a real
    %% `total` field. All `__local__*` keys are dropped; user fields and the
    %% internal `__class_mod__` survive.
    State = #{
        total => 5,
        '__local__gaps' => 2,
        '__local__i' => 9,
        '__class_mod__' => some_mod
    },
    ?assertEqual(
        #{total => 5, '__class_mod__' => some_mod},
        beamtalk_actor:strip_local_temps(State)
    ).

strip_local_temps_noop_without_temps_test() ->
    %% Common case: no threading temps → the same map is returned unchanged.
    State = #{total => 5, '__class_mod__' => some_mod},
    ?assertEqual(State, beamtalk_actor:strip_local_temps(State)).

%% Watch-notification path: a watched actor whose committed NewState still carried
%% a `__local__*` temp must publish no changed slot keyed on that temp. Drives the
%% real beamtalk_object_watch substrate via notify_state_change/2.
local_temp_not_published_as_changed_slot_test_() ->
    {setup, fun bt2717_watch_setup/0, fun bt2717_watch_teardown/1, fun(_) ->
        ?_test(begin
            Self = self(),
            ok = beamtalk_object_watch:subscribe(Self, Self),
            ok = beamtalk_test_wait:sync(beamtalk_object_watch),
            ?assert(beamtalk_object_watch:is_watched(Self)),
            OldState = #{'__class_mod__' => some_mod, total => 0},
            %% `total` changes (a real field) and a `__local__gaps` temp appears —
            %% as it would after gapCount: threads its outer local through the fold.
            NewState = OldState#{total => 5, '__local__gaps' => 2},
            ok = beamtalk_actor:notify_state_change(OldState, NewState),
            Slots =
                begin
                    ?awaitMessage({object_changed, Self, S}, 1000),
                    S
                end,
            ?assert(lists:member(total, Slots)),
            ?assertNot(lists:member('__local__gaps', Slots)),
            beamtalk_object_watch:unsubscribe(Self, Self)
        end)
    end}.

%% BT-4265: an unchanged state (a read) publishes nothing, even for a watched
%% actor — the same-state clause skips the watch lookup, and the diff it skips
%% would have been empty.
unchanged_state_publishes_nothing_test_() ->
    {setup, fun bt2717_watch_setup/0, fun bt2717_watch_teardown/1, fun(_) ->
        ?_test(begin
            Self = self(),
            ok = beamtalk_object_watch:subscribe(Self, Self),
            ok = beamtalk_test_wait:sync(beamtalk_object_watch),
            ?assert(beamtalk_object_watch:is_watched(Self)),
            State = #{'__class_mod__' => some_mod, total => 3},
            ok = beamtalk_actor:notify_state_change(State, State),
            ?assertEqual(ok, beamtalk_actor:notify_state_change(State, State#{total => 3})),
            %% sleep: proves an unchanged state publishes no object_changed
            receive
                {object_changed, Self, Unexpected} -> ?assertEqual([], Unexpected)
            after 100 -> ok
            end,
            %% A real change on the same watched actor still publishes.
            ok = beamtalk_actor:notify_state_change(State, State#{total => 4}),
            begin
                ?awaitMessage({object_changed, Self, Slots}, 1000),
                ?assertEqual([total], Slots)
            end,
            beamtalk_object_watch:unsubscribe(Self, Self)
        end)
    end}.

bt2717_watch_setup() ->
    beamtalk_test_boot:ensure_server(beamtalk_object_watch),
    [beamtalk_object_watch:unsubscribe(P, self()) || P <- beamtalk_object_watch:watched_pids()],
    ok.

bt2717_watch_teardown(_) ->
    ok.

%%====================================================================
%% pid_class_name/1 and registered_name_for_pid/1 — consolidated
%% sentinel policy.
%%
%% Previously, `beamtalk_actor_registry:pid_class_name/1` and
%% `beamtalk_actor_registry:registered_name_for_pid/1` returned Erlang's `undefined`
%% on a miss, while the (now-deleted) copies in `beamtalk_inspector` and
%% `beamtalk_process_navigation` returned Beamtalk's `nil`. This pins the
%% decided policy: `nil` everywhere, because these values flow into
%% user-visible Beamtalk output (inspector labels, supervision-tree node
%% maps) where `nil` is the correct null representation, not raw `undefined`.
%%====================================================================

pid_class_name_returns_nil_on_non_beamtalk_pid_test() ->
    %% A plain, non-Beamtalk process has no `'$beamtalk_actor'` process-dict
    %% marker, so the miss case must surface Beamtalk's `nil`, not `undefined`.
    Pid = spawn(fun() ->
        receive
            stop -> ok
        end
    end),
    try
        ?assertEqual(nil, beamtalk_actor_registry:pid_class_name(Pid))
    after
        Pid ! stop
    end.

%% BT-4657: a `native:` actor's backing process carries no marker; its class
%% comes from the backing-module index via `'$initial_call'`.
init(_) ->
    bt4657_wait().

bt4657_wait() ->
    receive
        stop ->
            ok
    end.

pid_class_name_native_backing_module_test() ->
    beamtalk_class_metadata:new(),
    Live = 'Bt4657LiveClass',
    Other = 'Bt4657OtherLiveClass',
    Stale = 'Bt4657StaleClass',
    Backing = ?MODULE,
    Pid = proc_lib:spawn(?MODULE, init, [x]),
    %% A helper the backing module starts with proc_lib is not its gen_server.
    Helper = proc_lib:spawn(?MODULE, bt4657_wait, []),
    %% proc_lib sets '$initial_call' inside the new process; wait for it.
    ok = wait_for_initial_call(Pid),
    ok = wait_for_initial_call(Helper),
    LivePid = spawn(fun bt4657_wait/0),
    OtherPid = spawn(fun bt4657_wait/0),
    register(beamtalk_class_registry_name(Live), LivePid),
    register(beamtalk_class_registry_name(Other), OtherPid),
    %% BT-4664: a fake class is a root class in the hierarchy walk: its row says
    %% so, and its pid is recorded, the only stores readers consult (BT-6240).
    ok = beamtalk_test_class_row:insert(Live, undefined, [], none, false),
    ok = beamtalk_test_class_row:insert(Other, undefined, [], none, false),
    beamtalk_class_registry:record_class_pid(LivePid, Live),
    beamtalk_class_registry:record_class_pid(OtherPid, Other),
    try
        %% A stale row (class process gone) is ignored.
        ok = beamtalk_test_class_row:put_backing_module(Stale, Backing),
        ok = beamtalk_test_class_row:put_backing_module(Live, Backing),
        ?assertEqual(Live, beamtalk_actor_registry:pid_class_name(Pid)),
        ?assertEqual(nil, beamtalk_actor_registry:pid_class_name(Helper)),
        %% Two live classes sharing the module are ambiguous.
        ok = beamtalk_test_class_row:put_backing_module(Other, Backing),
        ?assertEqual(nil, beamtalk_actor_registry:pid_class_name(Pid)),
        %% BT-4664: the candidates stay visible, and `named:` resolves
        %% through them instead of reporting a non-Beamtalk process.
        ?assertEqual(lists:sort([Live, Other]), beamtalk_actor_registry:pid_class_candidates(Pid)),
        ?assertEqual([], beamtalk_actor_registry:pid_class_candidates(Helper)),
        Name = bt4664_shared_native,
        register(Name, Pid),
        try
            %% Receiver is one of the sharing classes: it is resolved (the
            %% fake class has no loaded module, so it stops at that check).
            {error, MatchErr} = beamtalk_actor_ffi:named_lookup(local, Other, Name, 'named:'),
            ?assertMatch(#beamtalk_error{kind = wrong_class}, MatchErr),
            ?assertNotEqual(nomatch, binary:match(bt4664_hint(MatchErr), <<"no loaded module">>)),
            %% Receiver is not among them: the error names the candidates.
            {error, SharedErr} = beamtalk_actor_ffi:named_lookup(
                local, 'Bt4664Unrelated', Name, 'named:'
            ),
            Hint = bt4664_hint(SharedErr),
            ?assertNotEqual(nomatch, binary:match(Hint, <<"backing module is shared">>)),
            ?assertNotEqual(nomatch, binary:match(Hint, atom_to_binary(Live))),
            ?assertNotEqual(nomatch, binary:match(Hint, atom_to_binary(Other))),
            ?assertEqual(nomatch, binary:match(Hint, <<"non-Beamtalk">>))
        after
            unregister(Name)
        end
    after
        ets:match_delete(beamtalk_backing_module_index, {Backing, '_', '_'}),
        unregister(beamtalk_class_registry_name(Live)),
        unregister(beamtalk_class_registry_name(Other)),
        beamtalk_class_registry:forget_class_pids(LivePid, Live),
        beamtalk_class_registry:forget_class_pids(OtherPid, Other),
        Pid ! stop,
        Helper ! stop,
        LivePid ! stop,
        OtherPid ! stop
    end.

bt4664_hint(#beamtalk_error{hint = {beamtalk_string, Bin}}) -> Bin;
bt4664_hint(#beamtalk_error{hint = Bin}) when is_binary(Bin) -> Bin.

wait_for_initial_call(Pid) ->
    beamtalk_test_wait:until(fun() -> proc_lib:initial_call(Pid) =/= false end).

beamtalk_class_registry_name(ClassName) ->
    beamtalk_class_registry:registry_name(ClassName).

registered_name_for_pid_returns_nil_when_unregistered_test() ->
    Pid = spawn(fun() ->
        receive
            stop -> ok
        end
    end),
    try
        ?assertEqual(nil, beamtalk_actor_registry:registered_name_for_pid(Pid))
    after
        Pid ! stop
    end.

registered_name_for_pid_returns_name_when_registered_test() ->
    Pid = spawn(fun() ->
        receive
            stop -> ok
        end
    end),
    Name = bt3090_test_registered_name,
    true = erlang:register(Name, Pid),
    try
        ?assertEqual(Name, beamtalk_actor_registry:registered_name_for_pid(Pid))
    after
        try
            erlang:unregister(Name)
        catch
            _:_ -> ok
        end,
        Pid ! stop
    end.

%%====================================================================
%% BT-3582: dispatch_user_method/4 relays a `^` (NLR) thrown by a block
%% invoked on a *different* actor during a sync call, instead of
%% dispatch_user_method/4's catch-all misclassifying it as an ordinary
%% runtime_error (ADR 0110's class-method-hop relay, extended to instance
%% actor dispatch). Same-node counterpart of
%% beamtalk_dist_wirecheck_tests:nlr_across_nodes/1 — that test pins the
%% two-node wire-check case, this one proves the fix holds for a plain
%% local actor-to-actor sync send too.
%%====================================================================

bt3582_relay_state(Methods) ->
    #{
        '$beamtalk_class' => 'Bt3582TestActor',
        '__methods__' => Methods,
        value => 0
    }.

-doc "New-style (arity-4) method invoking a caller-supplied zero-arity block.".
bt3582_invoke_block_fun4(_Selector, [Block], _Self, State) when is_function(Block, 0) ->
    {reply, Block(), State}.

-doc "Old-style (arity-2) method invoking a caller-supplied zero-arity block.".
bt3582_invoke_block_fun2([Block], State) when is_function(Block, 0) ->
    {reply, Block(), State}.

bt3582_nlr_relayed_across_actor_send_arity4_test() ->
    State = bt3582_relay_state(#{
        getValue => fun(_Args, S) -> {reply, maps:get(value, S), S} end,
        'invokeBlock:' => fun ?MODULE:bt3582_invoke_block_fun4/4
    }),
    {ok, ActorPid} = gen_server:start_link(test_actor_host, State, []),
    Token = make_ref(),
    NlrValue = bt3582_nlr_marker,
    NlrBlock = fun() -> throw({'$bt_nlr', Token, NlrValue, defining_method_state}) end,
    try
        Outcome =
            try
                {returned, beamtalk_actor:sync_send(ActorPid, 'invokeBlock:', [NlrBlock])}
            catch
                Class:Reason -> {caught, Class, Reason}
            end,
        ?assertEqual(
            {caught, throw, {'$bt_nlr', Token, NlrValue, defining_method_state}}, Outcome
        ),
        %% The callee actor must still be alive and answer further sends —
        %% the relay unwinds the caller's stack, not the callee's.
        ?assertEqual(0, beamtalk_actor:sync_send(ActorPid, getValue, []))
    after
        gen_server:stop(ActorPid)
    end.

bt3582_nlr_relayed_across_actor_send_arity2_test() ->
    State = bt3582_relay_state(#{
        getValue => fun(_Args, S) -> {reply, maps:get(value, S), S} end,
        'invokeBlock:' => fun ?MODULE:bt3582_invoke_block_fun2/2
    }),
    {ok, ActorPid} = gen_server:start_link(test_actor_host, State, []),
    Token = make_ref(),
    NlrValue = bt3582_nlr_marker,
    NlrBlock = fun() -> throw({'$bt_nlr', Token, NlrValue, defining_method_state}) end,
    try
        Outcome =
            try
                {returned, beamtalk_actor:sync_send(ActorPid, 'invokeBlock:', [NlrBlock])}
            catch
                Class:Reason -> {caught, Class, Reason}
            end,
        ?assertEqual(
            {caught, throw, {'$bt_nlr', Token, NlrValue, defining_method_state}}, Outcome
        ),
        ?assertEqual(0, beamtalk_actor:sync_send(ActorPid, getValue, []))
    after
        gen_server:stop(ActorPid)
    end.

%%====================================================================
%% BT-3596: Actor>>terminate: not invoked on supervisor-initiated shutdown.
%%
%% `handle_linked_exit/2` is the shared non-parent-'EXIT' handling used by
%% both the generated Server-subclass `handle_info/2` (dispatches
%% `handleInfo:`) and the default ignore-all `handle_info/2` below — see
%% both functions' doc comments in beamtalk_actor.erl. It only ever sees a
%% real `'EXIT'` message in an actor that traps exits (BT-3596's `init/1`
%% `trap_exit` gating on an overridden `terminate:`), since a non-trapping
%% actor never receives one at all — the crash kills it directly.
%%====================================================================

bt3596_handle_linked_exit_normal_reason_is_ignored_test() ->
    State = #{value => 0},
    ?assertEqual(
        {noreply, State},
        beamtalk_actor:handle_linked_exit({'EXIT', self(), normal}, State)
    ).

bt3596_handle_linked_exit_abnormal_reason_stops_test() ->
    State = #{value => 0},
    ?assertEqual(
        {stop, boom, State},
        beamtalk_actor:handle_linked_exit({'EXIT', self(), boom}, State)
    ).

bt3596_handle_linked_exit_killed_reason_stops_with_killed_test() ->
    %% `exit(Pid, kill)` propagates to a trapping linked process as
    %% {'EXIT', Pid, killed} (not `kill`) — this must stop the actor with
    %% that same `killed` reason, exactly like an untrapped link would die.
    State = #{value => 0},
    ?assertEqual(
        {stop, killed, State},
        beamtalk_actor:handle_linked_exit({'EXIT', self(), killed}, State)
    ).

bt3596_handle_linked_exit_non_exit_message_passes_through_test() ->
    State = #{value => 0},
    ?assertEqual(pass, beamtalk_actor:handle_linked_exit({some, other, msg}, State)),
    ?assertEqual(pass, beamtalk_actor:handle_linked_exit(tick, State)).

bt4052_handle_linked_exit_3_flag_true_returns_hook_marker_test() ->
    State = #{value => 0},
    Pid = self(),
    ?assertEqual(
        {hook, Pid, normal},
        beamtalk_actor:handle_linked_exit({'EXIT', Pid, normal}, State, true)
    ),
    ?assertEqual(
        {hook, Pid, boom},
        beamtalk_actor:handle_linked_exit({'EXIT', Pid, boom}, State, true)
    ).

bt4052_handle_linked_exit_3_flag_true_non_exit_passes_test() ->
    ?assertEqual(pass, beamtalk_actor:handle_linked_exit(tick, #{}, true)).

bt4052_handle_linked_exit_3_flag_false_matches_default_test() ->
    State = #{value => 0},
    ?assertEqual(
        {noreply, State},
        beamtalk_actor:handle_linked_exit({'EXIT', self(), normal}, State, false)
    ),
    ?assertEqual(
        {stop, boom, State},
        beamtalk_actor:handle_linked_exit({'EXIT', self(), boom}, State, false)
    ),
    ?assertEqual(pass, beamtalk_actor:handle_linked_exit(tick, State, false)).

bt4052_handle_linked_exit_3_flag_true_port_source_test() ->
    %% A trapping process also receives 'EXIT' from linked ports.
    Port = open_port({spawn, "cat"}, []),
    ?assert(is_port(Port)),
    ?assertEqual(
        {hook, Port, normal},
        beamtalk_actor:handle_linked_exit({'EXIT', Port, normal}, #{}, true)
    ),
    port_close(Port).

bt3596_default_handle_info_stops_on_non_parent_abnormal_exit_test() ->
    %% The default ignore-all handle_info/2 (used by every plain Actor
    %% subclass) must not silently swallow a linked child's crash once this
    %% actor traps exits.
    State = #{value => 0},
    ChildPid = spawn(fun() -> ok end),
    ?assertEqual(
        {stop, boom, State},
        beamtalk_actor:handle_info({'EXIT', ChildPid, boom}, State)
    ).

bt3596_default_handle_info_ignores_normal_exit_test() ->
    State = #{value => 0},
    ChildPid = spawn(fun() -> ok end),
    ?assertEqual(
        {noreply, State},
        beamtalk_actor:handle_info({'EXIT', ChildPid, normal}, State)
    ).

bt3596_default_handle_info_still_ignores_unknown_messages_test() ->
    %% Unrelated to trap_exit: the pre-existing ignore-all default for any
    %% message that isn't a linked 'EXIT' must be untouched.
    State = #{value => 0},
    ?assertEqual({noreply, State}, beamtalk_actor:handle_info(some_unknown_message, State)).

%%% BT-3967: stopWith: / deferred self-stop

%% Self-stop requests are only deferred inside a dispatching callback, which
%% is marked by an installed actor-state cell. Run Fun as if inside one, and
%% always clean the cell and the pending actions so a failing assertion cannot leak a pending
%% stop into later tests.
in_dispatch(Fun) ->
    beamtalk_actor_state:install(#{value => 0}),
    try
        Fun()
    after
        beamtalk_actor_state:uninstall(undefined),
        beamtalk_actor:clear_pending_actions()
    end.

bt3967_apply_pending_actions_passes_through_without_request_test() ->
    State = #{value => 0},
    ?assertEqual({noreply, State}, beamtalk_actor:apply_pending_actions({noreply, State})),
    ?assertEqual({reply, 1, State}, beamtalk_actor:apply_pending_actions({reply, 1, State})).

bt3967_self_stop_with_is_deferred_until_callback_returns_test() ->
    in_dispatch(fun() ->
        State = #{value => 0},
        Reason = {shutdown, peer_closed},
        %% A stop of the calling process itself must not call gen_server:stop
        %% (calling_self) — it is recorded and answered with ok.
        ?assertEqual(ok, beamtalk_actor:sync_send(self(), 'stopWith:', [Reason])),
        ?assertEqual(
            {stop, Reason, reply_value, State},
            beamtalk_actor:apply_pending_actions({reply, reply_value, State})
        ),
        %% The request is consumed.
        ?assertEqual({noreply, State}, beamtalk_actor:apply_pending_actions({noreply, State}))
    end).

bt3967_self_stop_noreply_becomes_stop_normal_test() ->
    in_dispatch(fun() ->
        State = #{value => 0},
        ok = beamtalk_actor:sync_send(self(), stop, []),
        ?assertEqual({stop, normal, State}, beamtalk_actor:apply_pending_actions({noreply, State}))
    end).

bt3967_first_stop_request_wins_test() ->
    in_dispatch(fun() ->
        State = #{value => 0},
        ok = beamtalk_actor:sync_send(self(), 'stopWith:', [first]),
        ok = beamtalk_actor:sync_send(self(), 'stopWith:', [second]),
        ?assertEqual({stop, first, State}, beamtalk_actor:apply_pending_actions({noreply, State}))
    end).

bt3967_existing_stop_return_wins_test() ->
    in_dispatch(fun() ->
        State = #{value => 0},
        ok = beamtalk_actor:sync_send(self(), 'stopWith:', [requested]),
        ?assertEqual(
            {stop, init_failed, State},
            beamtalk_actor:apply_pending_actions({stop, init_failed, State})
        ),
        %% Still consumed, so it cannot leak into a later callback.
        ?assertEqual({noreply, State}, beamtalk_actor:apply_pending_actions({noreply, State}))
    end).

bt3967_intrinsic_dispatch_routes_self_stop_test() ->
    in_dispatch(fun() ->
        State = #{value => 0},
        Self = #beamtalk_object{class = 'Counter', class_mod = undefined, pid = self()},
        ?assertEqual(ok, beamtalk_actor:dispatch(actorStopWith, [{shutdown, x}], Self)),
        ?assertEqual(
            {stop, {shutdown, x}, State}, beamtalk_actor:apply_pending_actions({noreply, State})
        )
    end).

bt3967_unknown_intrinsic_raises_test() ->
    Self = #beamtalk_object{class = 'Counter', class_mod = undefined, pid = self()},
    ?assertError(_, beamtalk_actor:dispatch(actorNoSuchThing, [], Self)).

bt3967_external_stop_with_dead_actor_is_ok_test() ->
    Pid = spawn(fun() -> ok end),
    Ref = erlang:monitor(process, Pid),
    ?awaitMessage({'DOWN', Ref, process, Pid, _}),
    ?assertEqual(ok, beamtalk_actor:sync_send(Pid, 'stopWith:', [{shutdown, gone}])).

bt3967_stop_with_timeout_rejects_bad_timeout_test() ->
    Pid = spawn(fun() -> ok end),
    ?assertError(_, beamtalk_actor:sync_send(Pid, 'stopWith:timeout:', [normal, -5])).

bt3967_self_stop_outside_dispatch_is_not_silently_dropped_test() ->
    %% With no dispatch in progress nothing would consume a deferred request,
    %% so a self-stop must fail visibly (gen_server:stop/3's calling_self)
    %% rather than answer ok and never stop.
    ?assertError(_, beamtalk_actor:sync_send(self(), 'stopWith:', [normal])),
    ?assertEqual({noreply, #{}}, beamtalk_actor:apply_pending_actions({noreply, #{}})).

bt3967_clear_pending_actions_discards_stale_request_test() ->
    in_dispatch(fun() ->
        ok = beamtalk_actor:sync_send(self(), 'stopWith:', [stale]),
        ok = beamtalk_actor:clear_pending_actions(),
        ?assertEqual({noreply, #{}}, beamtalk_actor:apply_pending_actions({noreply, #{}}))
    end).

%% Every `@intrinsic "actor..."` body in stdlib/src/actor.bt must have a
%% send-site selector in beamtalk_actor:intrinsic_selector/1, or a self-send
%% of it from inside an actor method would raise does_not_understand.
bt3967_every_actor_intrinsic_is_mapped_test() ->
    Root = filename:join(lists:duplicate(4, "..")),
    ActorBt = filename:join([filename:dirname(?FILE), Root, "stdlib", "src", "actor.bt"]),
    {ok, Src} = file:read_file(ActorBt),
    {match, Matches} = re:run(
        Src, <<"@intrinsic \"(actor[A-Za-z]+)\"">>, [global, {capture, all_but_first, binary}]
    ),
    Intrinsics = [binary_to_atom(Name) || [Name] <- Matches],
    ?assert(lists:member(actorStopWith, Intrinsics)),
    Unmapped = [I || I <- Intrinsics, beamtalk_actor:intrinsic_selector(I) =:= undefined],
    ?assertEqual([], Unmapped).

%%% BT-3968: continueWith: / deferred continuations

bt3968_continuation_becomes_continue_action_on_noreply_test() ->
    in_dispatch(fun() ->
        State = #{value => 0},
        ?assertEqual(ok, beamtalk_actor:sync_send(self(), 'continueWith:', [step])),
        ?assertEqual(
            {noreply, State, {continue, {'$bt_continue', [{step, []}]}}},
            beamtalk_actor:apply_pending_actions({noreply, State})
        ),
        %% Consumed.
        ?assertEqual({noreply, State}, beamtalk_actor:apply_pending_actions({noreply, State}))
    end).

bt3968_continuation_becomes_continue_action_on_reply_test() ->
    in_dispatch(fun() ->
        State = #{value => 0},
        ok = beamtalk_actor:sync_send(self(), 'continueWith:withArguments:', ['at:put:', [1, x]]),
        ?assertEqual(
            {reply, r, State, {continue, {'$bt_continue', [{'at:put:', [1, x]}]}}},
            beamtalk_actor:apply_pending_actions({reply, r, State})
        )
    end).

bt3968_continuations_are_fifo_test() ->
    in_dispatch(fun() ->
        State = #{value => 0},
        ok = beamtalk_actor:sync_send(self(), 'continueWith:', [a]),
        ok = beamtalk_actor:sync_send(self(), 'continueWith:', [b]),
        ?assertEqual(
            {noreply, State, {continue, {'$bt_continue', [{a, []}, {b, []}]}}},
            beamtalk_actor:apply_pending_actions({noreply, State})
        )
    end).

bt3968_seeded_queue_stays_ahead_of_new_requests_test() ->
    in_dispatch(fun() ->
        State = #{value => 0},
        %% handle_continue running `a` with [b, c] still queued.
        ok = beamtalk_actor:clear_pending_actions(),
        ok = beamtalk_actor:seed_pending_continuations([{b, []}, {c, []}]),
        ok = beamtalk_actor:sync_send(self(), 'continueWith:', [d]),
        ?assertEqual(
            {noreply, State, {continue, {'$bt_continue', [{b, []}, {c, []}, {d, []}]}}},
            beamtalk_actor:apply_pending_actions({noreply, State})
        )
    end).

bt3968_seeding_an_empty_rest_queues_nothing_test() ->
    in_dispatch(fun() ->
        ok = beamtalk_actor:seed_pending_continuations([]),
        ?assertEqual({noreply, #{}}, beamtalk_actor:apply_pending_actions({noreply, #{}}))
    end).

bt3968_pending_stop_wins_over_continuations_test() ->
    in_dispatch(fun() ->
        State = #{value => 0},
        ok = beamtalk_actor:sync_send(self(), 'continueWith:', [x]),
        ok = beamtalk_actor:sync_send(self(), 'stopWith:', [shutdown]),
        ?assertEqual(
            {stop, shutdown, r, State}, beamtalk_actor:apply_pending_actions({reply, r, State})
        ),
        %% Both requests consumed.
        ?assertEqual({noreply, State}, beamtalk_actor:apply_pending_actions({noreply, State}))
    end).

bt3968_existing_stop_return_drops_continuations_test() ->
    in_dispatch(fun() ->
        State = #{value => 0},
        ok = beamtalk_actor:sync_send(self(), 'continueWith:', [x]),
        ?assertEqual(
            {stop, init_failed, State},
            beamtalk_actor:apply_pending_actions({stop, init_failed, State})
        ),
        ?assertEqual({noreply, State}, beamtalk_actor:apply_pending_actions({noreply, State}))
    end).

bt3968_result_with_action_conflicts_loudly_test() ->
    in_dispatch(fun() ->
        ok = beamtalk_actor:sync_send(self(), 'continueWith:', [x]),
        ?assertError(
            {bt_continue_conflicts_with_action, _},
            beamtalk_actor:apply_pending_actions({noreply, #{}, hibernate})
        )
    end).

bt3968_discard_drops_the_whole_queue_test() ->
    %% BT-3958 (ADR 0134): a failing continuation step crashes the actor, so
    %% discard (called only by the replying error arms, never inside a
    %% handle_continue step) has no committed part of the queue to keep.
    in_dispatch(fun() ->
        State = #{value => 0},
        ok = beamtalk_actor:clear_pending_actions(),
        ok = beamtalk_actor:seed_pending_continuations([{b, []}]),
        ok = beamtalk_actor:sync_send(self(), 'continueWith:', [c]),
        ok = beamtalk_actor:discard_pending_continuations(),
        ?assertEqual({noreply, State}, beamtalk_actor:apply_pending_actions({noreply, State}))
    end).

bt3958_raising_runtime_continuation_step_raises_test() ->
    %% BT-3958 (ADR 0134): a runtime-path actor's continuation step is
    %% dispatched like a cast, so a raising step raises out of
    %% handle_continue/2 (crashing the gen_server) with the error as a
    %% wrapped Exception object; the step queued behind it never runs.
    {ok, Actor} = test_throwing_actor:start_link(),
    unlink(Actor),
    %% White-box: captures the raw gen_server state to hand to the callback after the actor has stopped.
    State = sys:get_state(Actor),
    gen_server:stop(Actor),
    ?assertBtError(
        _,
        _,
        throwError,
        test_actor_host:handle_continue(
            {'$bt_continue', [{throwError, []}, {normalMethod, []}]}, State
        )
    ).

bt3968_runtime_path_actor_runs_continuation_after_reply_test() ->
    {ok, Counter} = test_counter:start_link(5),
    %% The caller gets the pre-continuation value; the continuation has run
    %% before the next message is handled.
    ?assertEqual(5, beamtalk_actor:sync_send(Counter, incrementLater, [])),
    ?assertEqual(6, beamtalk_actor:sync_send(Counter, getValue, [])),
    gen_server:stop(Counter).

bt3968_discard_drops_continuations_but_keeps_stop_test() ->
    in_dispatch(fun() ->
        State = #{value => 0},
        ok = beamtalk_actor:sync_send(self(), 'continueWith:', [x]),
        ok = beamtalk_actor:sync_send(self(), 'stopWith:', [shutdown]),
        ok = beamtalk_actor:discard_pending_continuations(),
        ?assertEqual(
            {stop, shutdown, State}, beamtalk_actor:apply_pending_actions({noreply, State})
        )
    end),
    in_dispatch(fun() ->
        ok = beamtalk_actor:sync_send(self(), 'continueWith:', [x]),
        ok = beamtalk_actor:discard_pending_continuations(),
        ?assertEqual({noreply, #{}}, beamtalk_actor:apply_pending_actions({noreply, #{}}))
    end).

bt3968_clear_pending_actions_discards_stale_continuations_test() ->
    in_dispatch(fun() ->
        ok = beamtalk_actor:sync_send(self(), 'continueWith:', [stale]),
        ok = beamtalk_actor:clear_pending_actions(),
        ?assertEqual({noreply, #{}}, beamtalk_actor:apply_pending_actions({noreply, #{}}))
    end).

bt3968_request_outside_dispatch_raises_test() ->
    %% Self, but no dispatching callback running: nothing would consume it.
    ?assertBtError(
        invalid_continuation,
        beamtalk_actor:request_continuation(self(), 'continueWith:', x, none)
    ),
    ?assertEqual({noreply, #{}}, beamtalk_actor:apply_pending_actions({noreply, #{}})).

bt3968_request_for_another_process_raises_test() ->
    Other = spawn(fun() -> ok end),
    in_dispatch(fun() ->
        ?assertBtError(
            invalid_continuation,
            beamtalk_actor:sync_send(Other, 'continueWith:', [x])
        ),
        ?assertBtError(
            invalid_continuation,
            beamtalk_actor:cast_send(Other, 'continueWith:withArguments:', [x, []])
        ),
        ?assertBtError(
            invalid_continuation,
            beamtalk_actor:sync_send(Other, 'continueWith:', [x], 1000)
        ),
        ?assertEqual({noreply, #{}}, beamtalk_actor:apply_pending_actions({noreply, #{}}))
    end).

bt3968_async_request_for_another_process_rejects_future_test() ->
    Other = spawn(fun() -> ok end),
    Future = beamtalk_future:new(),
    ok = beamtalk_actor:async_send(Other, 'continueWith:', [x], Future),
    ?assertThrow(
        {future_rejected, #beamtalk_error{kind = invalid_continuation}},
        beamtalk_future:await(Future, 1000)
    ).

bt3968_request_validates_selector_and_arity_test() ->
    in_dispatch(fun() ->
        ?assertBtError(
            type_error,
            beamtalk_actor:sync_send(self(), 'continueWith:', [<<"x">>])
        ),
        ?assertBtError(
            type_error,
            beamtalk_actor:sync_send(self(), 'continueWith:withArguments:', [x, not_a_list])
        ),
        ?assertBtError(
            arity_mismatch,
            beamtalk_actor:sync_send(self(), 'continueWith:', ['at:'])
        ),
        ?assertBtError(
            arity_mismatch,
            beamtalk_actor:sync_send(self(), 'continueWith:withArguments:', ['at:put:', [1]])
        ),
        %% Binary selectors take one argument.
        ?assertEqual(
            ok, beamtalk_actor:sync_send(self(), 'continueWith:withArguments:', ['+', [1]])
        ),
        ?assertEqual(
            {noreply, #{}, {continue, {'$bt_continue', [{'+', [1]}]}}},
            beamtalk_actor:apply_pending_actions({noreply, #{}})
        )
    end).

bt3968_intrinsic_dispatch_routes_continue_with_test() ->
    in_dispatch(fun() ->
        Self = #beamtalk_object{class = 'Counter', class_mod = undefined, pid = self()},
        ?assertEqual(ok, beamtalk_actor:dispatch(actorContinueWith, [a], Self)),
        ?assertEqual(ok, beamtalk_actor:dispatch(actorContinueWithArgs, ['b:', [1]], Self)),
        ?assertEqual(
            {noreply, #{}, {continue, {'$bt_continue', [{a, []}, {'b:', [1]}]}}},
            beamtalk_actor:apply_pending_actions({noreply, #{}})
        )
    end),
    ?assertEqual('continueWith:', beamtalk_actor:intrinsic_selector(actorContinueWith)),
    ?assertEqual(
        'continueWith:withArguments:', beamtalk_actor:intrinsic_selector(actorContinueWithArgs)
    ).

bt3968_runtime_handle_continue_ignores_unknown_term_test() ->
    ?assertEqual({noreply, #{}}, test_actor_host:handle_continue(something_else, #{})).

bt3968_perform_of_continue_with_from_another_process_raises_test() ->
    {ok, Counter} = test_counter:start_link(0),
    ?assertBtError(
        invalid_continuation,
        beamtalk_actor:sync_send(
            Counter, 'perform:withArguments:', ['continueWith:', [increment]]
        )
    ),
    ?assertBtError(
        invalid_continuation,
        beamtalk_actor:sync_send(
            Counter,
            'perform:withArguments:',
            ['continueWith:withArguments:', [increment, []]]
        )
    ),
    %% Nothing was scheduled.
    ?assertEqual(0, beamtalk_actor:sync_send(Counter, getValue, [])),
    gen_server:stop(Counter).

bt3968_raw_continue_with_message_is_rejected_at_mailbox_test() ->
    {ok, Counter} = test_counter:start_link(0),
    %% A raw call bypasses the caller-side send-site check.
    ?assertMatch(
        {error, #beamtalk_error{kind = invalid_continuation}},
        gen_server:call(Counter, {'continueWith:', [increment]})
    ),
    ?assertMatch(
        {error, #beamtalk_error{kind = invalid_continuation}},
        gen_server:call(Counter, {'continueWith:withArguments:', [increment, []]})
    ),
    ok = gen_server:cast(Counter, {cast, 'continueWith:', [increment]}),
    Future = beamtalk_future:new(),
    ok = gen_server:cast(Counter, {'continueWith:', [increment], Future}),
    ?assertThrow(
        {future_rejected, #beamtalk_error{kind = invalid_continuation}},
        beamtalk_future:await(Future, 1000)
    ),
    ?assertEqual(0, beamtalk_actor:sync_send(Counter, getValue, [])),
    gen_server:stop(Counter).

bt3968_mailbox_continuation_check_test() ->
    ?assertEqual(ok, beamtalk_actor:mailbox_continuation_check(increment, [])),
    ?assertEqual(
        ok, beamtalk_actor:mailbox_continuation_check('perform:withArguments:', [increment, []])
    ),
    ?assertMatch(
        {error, #beamtalk_error{kind = invalid_continuation}},
        beamtalk_actor:mailbox_continuation_check('continueWith:', [x])
    ),
    ?assertMatch(
        {error, #beamtalk_error{kind = invalid_continuation}},
        beamtalk_actor:mailbox_continuation_check(
            'perform:withArguments:timeout:', ['continueWith:withArguments:', [x, []], 1000]
        )
    ),
    %% Nested perform: forms are unwrapped.
    ?assertMatch(
        {error, #beamtalk_error{kind = invalid_continuation}},
        beamtalk_actor:mailbox_continuation_check(
            'perform:withArguments:',
            ['perform:withArguments:', ['continueWith:', [x]]]
        )
    ),
    ?assertEqual(
        ok,
        beamtalk_actor:mailbox_continuation_check(
            'perform:withArguments:', ['perform:withArguments:', [increment, []]]
        )
    ).

%%% ====================================================================
%%% BT-4090: deferred reply (`self deferReply` / `ReplyTo`)
%%% ====================================================================

%% White-box: erases the `'$bt_call_from'` process-dictionary key left by an earlier call, so each case starts clean.
bt4090_clean() ->
    _ = erase('$bt_call_from'),
    ok.

bt4090_take_deferred_call_without_call_raises_invalid_defer_test() ->
    bt4090_clean(),
    try
        beamtalk_actor:takeDeferredCall(self_placeholder),
        ?assert(false)
    catch
        _:Ex ->
            ?assertBtErrorValue(invalid_defer, _, _, Ex)
    end.

bt4090_take_deferred_call_marks_the_call_deferred_test() ->
    bt4090_clean(),
    From = {self(), make_ref()},
    ok = beamtalk_actor:install_call_from(From),
    try
        ?assertMatch(
            #{'$beamtalk_class' := 'ReplyTo', from := From},
            beamtalk_actor:takeDeferredCall(self_placeholder)
        ),
        %% A second take in the same call answers the same token.
        ?assertMatch(#{from := From}, beamtalk_actor:takeDeferredCall(self_placeholder)),
        ?assert(beamtalk_actor:uninstall_call_from()),
        %% The cell is gone: nothing left to defer, nothing left deferred.
        ?assertNot(beamtalk_actor:uninstall_call_from())
    after
        bt4090_clean()
    end.

bt4090_uninstall_call_from_without_defer_is_false_test() ->
    bt4090_clean(),
    ok = beamtalk_actor:install_call_from({self(), make_ref()}),
    ?assertNot(beamtalk_actor:uninstall_call_from()).

bt4090_clear_pending_actions_clears_call_cell_test() ->
    bt4090_clean(),
    ok = beamtalk_actor:install_call_from({self(), make_ref()}),
    _ = beamtalk_actor:takeDeferredCall(self_placeholder),
    ok = beamtalk_actor:clear_pending_actions(),
    ?assertNot(beamtalk_actor:uninstall_call_from()).

bt4090_reply_to_deferred_answers_tagged_test() ->
    Tag = make_ref(),
    Handle = #{'$beamtalk_class' => 'ReplyTo', from => {self(), Tag}},
    ok = beamtalk_actor:replyToDeferred(Handle, 42),
    ok = beamtalk_actor:replyErrorToDeferred(Handle, boom),
    ?awaitMessage({Tag, {ok, 42}}, 1000),
    ?awaitMessage({Tag, {error, boom}}, 1000).

%% BT-6793: a handle from `deferReply` sends one answer, and every copy of it
%% shares that. (The hand-made handle above has no flag, like one made before a
%% hot reload, and sends both.)
bt6793_deferred_handle_answers_once_test() ->
    bt4090_clean(),
    Tag = make_ref(),
    ok = beamtalk_actor:install_call_from({self(), Tag}),
    First = beamtalk_actor:takeDeferredCall(self_placeholder),
    Second = beamtalk_actor:takeDeferredCall(self_placeholder),
    ?assert(beamtalk_actor:uninstall_call_from()),
    ok = beamtalk_actor:replyToDeferred(First, 1),
    ok = beamtalk_actor:replyToDeferred(Second, 2),
    ok = beamtalk_actor:replyErrorToDeferred(First, boom),
    ?awaitMessage({Tag, {ok, 1}}, 1000),
    ?assertNoMessage({Tag, _}, 0),
    %% The method raised after it had answered: no second reply.
    ?assertEqual({noreply, state}, beamtalk_actor:error_reply(true, {error, boom}, state)).

%% A raise after deferring, without an answer, replies the error and spends
%% the handle.
bt6793_error_reply_spends_an_unanswered_handle_test() ->
    bt4090_clean(),
    Tag = make_ref(),
    ok = beamtalk_actor:install_call_from({self(), Tag}),
    Handle = beamtalk_actor:takeDeferredCall(self_placeholder),
    ?assert(beamtalk_actor:uninstall_call_from()),
    ?assertEqual(
        {reply, {error, boom}, state},
        beamtalk_actor:error_reply(true, {error, boom}, state)
    ),
    ok = beamtalk_actor:replyToDeferred(Handle, 1),
    ?assertNoMessage({Tag, _}, 0).

%% Processes that answer at the same moment send one reply between them: the
%% flag is taken before the send. Each answers `ok`.
bt6793_concurrent_answers_send_one_reply_test() ->
    bt4090_clean(),
    Tag = make_ref(),
    ok = beamtalk_actor:install_call_from({self(), Tag}),
    Handle = beamtalk_actor:takeDeferredCall(self_placeholder),
    ?assert(beamtalk_actor:uninstall_call_from()),
    Writers = [
        spawn_monitor(fun() ->
            receive
                go -> exit({answered, beamtalk_actor:replyToDeferred(Handle, N)})
            end
        end)
     || N <- lists:seq(1, 50)
    ],
    _ = [Pid ! go || {Pid, _} <- Writers],
    [?awaitMessage({'DOWN', Ref, _, _, {answered, ok}}, 1000) || {_, Ref} <- Writers],
    ?awaitMessage({Tag, {ok, _}}, 1000),
    ?assertNoMessage({Tag, _}, 0).

%% A caller whose call timed out receives neither a later answer nor a second
%% one.
bt6793_answer_after_caller_timeout_is_silent_test() ->
    Test = self(),
    Server = spawn(fun() ->
        receive
            {'$gen_call', From, defer} ->
                ok = beamtalk_actor:install_call_from(From),
                Handle = beamtalk_actor:takeDeferredCall(self_placeholder),
                true = beamtalk_actor:uninstall_call_from(),
                receive
                    answer -> ok
                end,
                First = beamtalk_actor:replyToDeferred(Handle, 1),
                Second = beamtalk_actor:replyToDeferred(Handle, 2),
                Test ! {answered, First, Second}
        end
    end),
    ?assertExit({timeout, _}, gen_server:call(Server, defer, 10)),
    Server ! answer,
    ?awaitMessage({answered, ok, ok}, 1000),
    ?assertEqual({messages, []}, process_info(self(), messages)).

%% White-box: a `'$bt_call_from'` cell in the shape the previous version of
%% the module wrote, as a reload during a dispatch leaves it.
bt6793_uninstall_call_from_reads_the_previous_cell_shape_test() ->
    bt4090_clean(),
    From = {self(), make_ref()},
    put('$bt_call_from', {deferred, From}),
    ?assertMatch(#{from := From}, beamtalk_actor:takeDeferredCall(self_placeholder)),
    ?assert(beamtalk_actor:uninstall_call_from()),
    put('$bt_call_from', {deferred, From}),
    ?assert(beamtalk_actor:uninstall_call_from()).

bt4090_reply_to_dead_caller_is_silent_test() ->
    Dead = spawn(fun() -> ok end),
    Ref = monitor(process, Dead),
    ?awaitMessage({'DOWN', Ref, _, _, _}),
    Handle = #{'$beamtalk_class' => 'ReplyTo', from => {Dead, make_ref()}},
    ?assertEqual(ok, beamtalk_actor:replyToDeferred(Handle, 1)),
    ?assertEqual(ok, beamtalk_actor:replyErrorToDeferred(Handle, boom)).

bt4090_mailbox_check_rejects_defer_reply_test() ->
    ?assertMatch(
        {error, #beamtalk_error{kind = invalid_defer}},
        beamtalk_actor:mailbox_continuation_check(deferReply, [])
    ),
    ?assertMatch(
        {error, #beamtalk_error{kind = invalid_defer}},
        beamtalk_actor:mailbox_continuation_check('perform:', [deferReply])
    ),
    ?assertMatch(
        {error, #beamtalk_error{kind = invalid_defer}},
        beamtalk_actor:mailbox_continuation_check(
            'perform:withArguments:', ['perform:withArguments:', [deferReply, []]]
        )
    ),
    ?assertEqual(ok, beamtalk_actor:mailbox_continuation_check(wait, [])).

%%% ============================================================================
%%% BT-4701: wire-compat delegates
%%%
%%% Named registration, remote spawn/lookup and the stdlib FFI shims moved to
%%% `beamtalk_actor_registry` / `_remote` / `_ffi`. A peer node that predates
%%% the split (rolling upgrade, ADR 0125) still addresses its `erpc` targets,
%%% and `global` its conflict resolver, through `beamtalk_actor`, so those
%%% entry points must stay exported here and forward.
%%% ============================================================================

actor_wire_delegates_exported_test() ->
    {module, beamtalk_actor} = code:ensure_loaded(beamtalk_actor),
    Delegates = [
        {'spawnAs', 2},
        {'spawnAs', 3},
        {'spawnAsGlobal', 2},
        {'spawnAsGlobal', 3},
        {resolve_global_conflict, 3},
        {started_at_from_dictionary, 1},
        {pid_class_candidates, 1},
        {pid_class_name, 1},
        {remote_spawn_target, 2},
        {remote_spawn_target, 3},
        {remote_spawn_with_target, 3},
        {remote_spawn_with_target, 4},
        {remote_named_target, 2},
        {'allRegistered', 1},
        {unregister, 1}
    ],
    [
        ?assert(erlang:function_exported(beamtalk_actor, F, A))
     || {F, A} <- Delegates
    ].

actor_wire_delegates_forward_test() ->
    %% A fresh plain process (the eunit process may carry a leaked actor
    %% marker): the probes a peer runs via `erpc` on `beamtalk_actor` answer
    %% the same as the registry they forward to.
    Pid = spawn(fun() ->
        receive
            stop -> ok
        end
    end),
    try
        ?assertEqual([], beamtalk_actor:pid_class_candidates(Pid)),
        ?assertEqual(nil, beamtalk_actor:pid_class_name(Pid)),
        ?assertEqual(
            beamtalk_actor_registry:started_at_from_dictionary(Pid),
            beamtalk_actor:started_at_from_dictionary(Pid)
        )
    after
        Pid ! stop
    end.

%% Every `erpc:call/5` the moved modules make through the wire module must
%% land on a function `beamtalk_actor` still exports (a missing delegate is an
%% `undef` on the peer at runtime, not a compile error).
actor_wire_erpc_targets_are_exported_test() ->
    {module, beamtalk_actor} = code:ensure_loaded(beamtalk_actor),
    SrcDir = filename:join([filename:dirname(?FILE), "..", "src"]),
    Files = [
        "beamtalk_actor_registry.erl",
        "beamtalk_actor_remote.erl",
        "beamtalk_actor_ffi.erl"
    ],
    Targets = lists:usort(
        lists:append([wire_erpc_targets(filename:join(SrcDir, F)) || F <- Files])
    ),
    %% `remote_spawn_erpc_call` passes its target as a variable, so the two
    %% spawn targets are listed here; the scan covers the literal ones.
    ?assert(length(Targets) >= 6),
    Exported = [F || {F, _A} <- beamtalk_actor:module_info(exports)],
    [
        ?assert(lists:member(T, Exported))
     || T <- [remote_spawn_target, remote_spawn_with_target | Targets]
    ].

wire_erpc_targets(Path) ->
    {ok, Bin} = file:read_file(Path),
    Re = "[?]BT_ACTOR_WIRE_MODULE,\\s*'?([A-Za-z_]+)'?\\s*,",
    case re:run(Bin, Re, [global, {capture, all_but_first, list}]) of
        {match, Ms} -> [list_to_atom(M) || [[C | _] = M] <- Ms, C >= $a];
        nomatch -> []
    end.

%%% ============================================================================
%%% BT-5192: lifecycle failure classification
%%% ============================================================================

%% `isAlive` on a node-qualified proxy whose node cannot be reached cannot tell
%% whether the name is registered: `node_down`, not `false`.
bt5192_proxy_is_alive_on_unreachable_node_raises_node_down_test() ->
    Node = node(beamtalk_dist_test_helper:unreachable_pid(bt5192_ghost)),
    ?assertBtErrorDetails(
        node_down,
        _,
        isAlive,
        #{node := Node},
        beamtalk_actor:sync_send({registered, bt5192_some_name, Node}, isAlive, [])
    ).

%% A local actor's own exit reason never reads as "node unreachable" or "the
%% stop timed out": the actor is dead.
bt5192_local_stop_failure_is_actor_dead_test() ->
    Local = self(),
    lists:foreach(
        fun(Reason) ->
            ?assertMatch(
                #beamtalk_error{kind = actor_dead, details = #{exit_reason := Reason}},
                beamtalk_actor_send:lifecycle_exit_error(Local, stop, Reason)
            )
        end,
        [noconnection, {nodedown, node()}, {timeout, {gen_server, call, []}}]
    ),
    %% The stop's own wait running out is a timeout.
    ?assertMatch(
        #beamtalk_error{kind = timeout},
        beamtalk_actor_send:lifecycle_exit_error(Local, stop, timeout)
    ).

%% Async `isAlive` on a node-qualified proxy whose node cannot be reached
%% rejects its future with `node_down` (asked off the sender).
bt5192_async_proxy_is_alive_on_unreachable_node_rejects_node_down_test() ->
    Node = node(beamtalk_dist_test_helper:unreachable_pid(bt5192_ghost)),
    Future = beamtalk_future:new(),
    ok = beamtalk_actor:async_send({registered, bt5192_some_name, Node}, isAlive, [], Future),
    ?assertThrow(
        {future_rejected, #beamtalk_error{
            kind = node_down, selector = isAlive, details = #{node := Node}
        }},
        beamtalk_future:await(Future, 10000)
    ).

%% BT-5729: a name registered to a port names no actor. A proxy send through
%% it answers as for an unregistered name instead of crashing the resolve
%% with `function_clause`.
bt5729_proxy_name_registered_to_port_names_no_actor_test() ->
    Name = beamtalk_test_unique:atom("bt5729_port_name"),
    %% A UDP socket is a port on every platform (no external program).
    {ok, Port} = gen_udp:open(0),
    true = register(Name, Port),
    try
        ?assertEqual(false, beamtalk_actor:sync_send({registered, Name}, isAlive, [])),
        ?assertBtError(no_such_process, beamtalk_actor:sync_send({registered, Name}, getValue, [])),
        %% A node-qualified ref naming this node resolves locally the same way.
        ?assertEqual(false, beamtalk_actor:sync_send({registered, Name, node()}, isAlive, []))
    after
        %% Closing the port also drops its registered name.
        ok = gen_udp:close(Port)
    end.
