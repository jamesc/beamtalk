%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_native_actor_start_tests).

%%% **DDD Context:** Object System Context

-moduledoc """
BT-4577: the Beamtalk start paths (`safe_spawn_linked/2`, `'spawnAs'/3`,
`'spawnAsGlobal'/3`, `spawn_named_unlinked/3`) start a `native:` actor's
backing module through `start_link/1` when they are handed its facade, which
has no `init/1`. Covers anonymous, local and global named starts, a taken
name (refused before the backing `init/1` runs), an unlinked start, a
non-map config, and that a compiled-actor module is not mistaken for one.
""".

-include_lib("eunit/include/eunit.hrl").
-include("beamtalk.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").

-define(FACADE, beamtalk_test_native_counter_facade).

get_value(Pid) ->
    gen_server:call(Pid, {getValue, []}).

%% Stop a linked test process without taking the test process down.
backing_module_test() ->
    ?assertEqual(
        beamtalk_test_native_counter, beamtalk_actor_start:native_backing_module(?FACADE)
    ),
    %% A hand-written gen_server has no `__beamtalk_meta/0`.
    ?assertEqual(none, beamtalk_actor_start:native_backing_module(beamtalk_test_native_counter)).

anonymous_linked_start_test() ->
    {ok, Pid} = beamtalk_actor:safe_spawn_linked(?FACADE, #{initial => 3}),
    {links, Links} = process_info(self(), links),
    ?assert(lists:member(Pid, Links)),
    ?assertEqual({ok, 3}, get_value(Pid)),
    beamtalk_test_proc:kill_and_wait(Pid).

local_named_start_test() ->
    Name = bt4577_eunit_local,
    {ok, Pid} = beamtalk_actor_registry:'spawnAs'(Name, ?FACADE, #{initial => 4}),
    ?assertEqual(Pid, whereis(Name)),
    ?assertEqual({ok, 4}, get_value(Name)),
    beamtalk_test_proc:kill_and_wait(Pid).

global_named_start_test() ->
    Name = bt4577_eunit_global,
    {ok, Pid} = beamtalk_actor_registry:'spawnAsGlobal'(Name, ?FACADE, #{initial => 5}),
    ?assertEqual(Pid, global:whereis_name(Name)),
    ?assertEqual({ok, 5}, get_value(Pid)),
    beamtalk_test_proc:kill_and_wait(Pid).

%% BT-4956: a `native:` actor registered `#global` has a start time, written by
%% the runtime's registration path (the backing module has no `init/1` of ours),
%% so in a name conflict it counts as a Beamtalk actor (the resolver checks
%% the marker's presence, BT-4937; it never compares values, BT-5729).
global_native_actor_records_start_time_test() ->
    Before = erlang:system_time(microsecond),
    {ok, Pid} = beamtalk_actor_registry:'spawnAsGlobal'(
        bt4956_eunit_start_time, ?FACADE, #{initial => 1}
    ),
    After = erlang:system_time(microsecond),
    StartedAt = beamtalk_actor_registry:started_at_from_dictionary(Pid),
    ?assert(is_integer(StartedAt)),
    ?assert(StartedAt >= Before andalso StartedAt =< After),
    beamtalk_test_proc:kill_and_wait(Pid).

local_and_anonymous_native_actors_record_no_start_time_test() ->
    {ok, Anon} = beamtalk_actor:safe_spawn_linked(?FACADE, #{initial => 1}),
    ?assertEqual(undefined, beamtalk_actor_registry:started_at_from_dictionary(Anon)),
    {ok, Local} = beamtalk_actor_registry:'spawnAs'(bt4956_eunit_local, ?FACADE, #{}),
    ?assertEqual(undefined, beamtalk_actor_registry:started_at_from_dictionary(Local)),
    beamtalk_test_proc:kill_and_wait(Anon),
    beamtalk_test_proc:kill_and_wait(Local).

%% BT-5729: start times are not compared (they come from each host's clock);
%% two marked `native:` registrants resolve by the node-name rule, which on one
%% node keeps the lower pid, in either argument order.
global_native_conflict_keeps_the_lower_pid_test_() ->
    [
        {"lower pid first", fun() -> native_conflict(low_first) end},
        {"lower pid second", fun() -> native_conflict(high_first) end}
    ].

native_conflict(Order) ->
    {ok, A} = beamtalk_actor_registry:'spawnAsGlobal'(
        beamtalk_test_unique:atom("bt5729_native_a"), ?FACADE, #{}
    ),
    {ok, B} = beamtalk_actor_registry:'spawnAsGlobal'(
        beamtalk_test_unique:atom("bt5729_native_b"), ?FACADE, #{}
    ),
    %% The resolver stops the loser with `{shutdown, global_name_conflict}`,
    %% which would take a linked test process down with it.
    [unlink(P) || P <- [A, B]],
    ?assert(is_integer(beamtalk_actor_registry:started_at_from_dictionary(A))),
    ?assert(is_integer(beamtalk_actor_registry:started_at_from_dictionary(B))),
    {Low, High} = {min(A, B), max(A, B)},
    Mon = erlang:monitor(process, High),
    Args =
        case Order of
            low_first -> [name, Low, High];
            high_first -> [name, High, Low]
        end,
    ?assertEqual(Low, apply(beamtalk_actor_registry, resolve_global_conflict, Args)),
    ?awaitMessage({'DOWN', Mon, process, High, {shutdown, global_name_conflict}}),
    ?assert(is_process_alive(Low)),
    beamtalk_test_proc:kill_and_wait(Low).

taken_name_is_refused_before_start_test() ->
    Name = bt4577_eunit_taken,
    Holder = spawn(fun() ->
        receive
            stop -> ok
        end
    end),
    true = register(Name, Holder),
    ?assertMatch(
        {error, #beamtalk_error{kind = name_registered}},
        beamtalk_actor_registry:'spawnAs'(Name, ?FACADE, #{})
    ),
    ?assertEqual(Holder, whereis(Name)),
    Holder ! stop.

unlinked_named_start_test() ->
    Name = bt4577_eunit_unlinked,
    {ok, Pid} = beamtalk_actor_registry:spawn_named_unlinked(Name, ?FACADE, #{}),
    {links, Links} = process_info(self(), links),
    ?assertNot(lists:member(Pid, Links)),
    ?assertEqual({ok, 0}, get_value(Pid)),
    %% No stray 'EXIT' from the removed start link.
    receive
        {'EXIT', Pid, _} -> ?assert(false)
    after 0 -> ok
    end,
    beamtalk_test_proc:kill_and_wait(Pid).

%% BT-6743: a failing backing `init/1` is `{error, Reason}`, whether or not the
%% caller traps exits, and leaves the caller's flag, links and mailbox alone.
%% This is the start the facade's own `spawn/1` makes.
failing_init_is_answered_test_() ->
    [
        {
            lists:flatten(io_lib:format("~p, trapping ~p", [Failure, Trapping])),
            fun() -> failing_init(Failure, Trapping) end
        }
     || Failure <- [stop, crash, ignore], Trapping <- [false, true]
    ].

failing_init(Failure, Trapping) ->
    OldTrap = process_flag(trap_exit, Trapping),
    try
        self() ! bt6743_marker,
        Before = caller_state(),
        {error, Reason} = beamtalk_actor:safe_spawn_linked(?FACADE, #{initFailure => Failure}),
        assert_reason(Failure, Reason),
        ?assertEqual(Before, caller_state()),
        ?awaitMessage(bt6743_marker)
    after
        process_flag(trap_exit, OldTrap)
    end.

%% The order of the links list is not stable, so it is compared sorted.
caller_state() ->
    {links, Links} = process_info(self(), links),
    [
        process_info(self(), trap_exit),
        lists:sort(Links),
        process_info(self(), messages)
    ].

assert_reason(stop, Reason) ->
    ?assertMatch(#beamtalk_error{kind = type_error}, Reason);
assert_reason(crash, Reason) ->
    ?assertMatch({init_failure_requested, _}, Reason);
assert_reason(ignore, Reason) ->
    ?assertEqual(ignore, Reason).

%% BT-6753: the anonymous start a remote `spawnOn:` makes.
anonymous_unlinked_start_test() ->
    {ok, Pid} = beamtalk_actor:safe_spawn(?FACADE, #{initial => 6}),
    ?assertEqual({links, []}, process_info(Pid, links)),
    ?assertEqual({ok, 6}, get_value(Pid)),
    beamtalk_test_proc:kill_and_wait(Pid).

non_map_config_is_type_error_test() ->
    ?assertMatch(
        {error, #beamtalk_error{kind = type_error}},
        beamtalk_actor:safe_spawn_linked(?FACADE, [not_a_map])
    ).
