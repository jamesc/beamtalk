%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_actor_hibernate_tests).

%%% **DDD Context:** Actor System Context

-moduledoc """
BT-6858: `class hibernateAfter` reaches the process on every start path, and a
hibernating actor wakes, keeps its state and takes part in suspend, code change
and class reload like any other.

The fixtures ask for `0`, so an actor hibernates as soon as its mailbox is empty
and never waits in the ordinary `gen_server` loop. parked_in/1 can therefore tell
"hibernates" from "does not" at the first moment the process waits, without a
sleep. This module is also the backing module of the `native:` fixture.
""".

-behaviour(gen_server).

-include_lib("eunit/include/eunit.hrl").
-include("beamtalk.hrl").

-export([start_link/1, start_link/2, init/1, handle_call/3, handle_cast/2]).

-define(HIBERNATING, 'bt@hibernating_actor').
-define(PLAIN, 'bt@box_actor').
-define(NATIVE, 'bt@hibernating_native_actor').
-define(NATIVE_REFUSED, 'bt@hibernating_native_refused').

%%% ---------------------------------------------------------------------
%%% Backing gen_server of HibernatingNativeActor

start_link(Config) -> start_link(Config, []).

start_link(Config, Options) -> gen_server:start_link(?MODULE, Config, Options).

init(Config) -> {ok, maps:get(count, Config, 0)}.

handle_call({count, [], _PropCtx}, _From, Count) -> {reply, {ok, Count}, Count}.

handle_cast(_Msg, Count) -> {noreply, Count}.

%%% ---------------------------------------------------------------------

setup() ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    ok = beamtalk_test_class:ensure_fixture_loaded('HibernatingActor', ?HIBERNATING),
    ok = beamtalk_test_class:ensure_fixture_loaded('HibernatingNativeActor', ?NATIVE),
    ok = beamtalk_test_class:ensure_fixture_loaded('HibernatingNativeRefused', ?NATIVE_REFUSED),
    ok.

hibernate_test_() ->
    {setup, fun setup/0, [
        {"the value a class module answers", fun value_of_a_module/0},
        {"start options of a class with and without it", fun start_options/0},
        {"every start path of a compiled actor passes it", fun every_path_hibernates/0},
        {"no start path of another actor hibernates", fun other_actors_do_not/0},
        {"every start path of a native actor passes it", fun every_native_path_hibernates/0},
        {"a native backing without start_link/2 is refused", fun native_refused/0},
        {"wakes for a message, keeps its state, hibernates again", fun wakes_and_keeps_state/0},
        {"suspend and resume", fun suspend_and_resume/0},
        {"code change", fun code_change_while_hibernating/0},
        {"survives a purge of the code it started with", fun purge_while_hibernating/0}
    ]}.

value_of_a_module() ->
    ?assertEqual(0, beamtalk_actor:hibernate_after(?HIBERNATING)),
    ?assertEqual(0, beamtalk_actor:hibernate_after(?NATIVE)),
    ?assertEqual(infinity, beamtalk_actor:hibernate_after(?PLAIN)),
    %% A hand-written gen_server, and a module that does not exist.
    ?assertEqual(infinity, beamtalk_actor:hibernate_after(beamtalk_test_native_counter)),
    ?assertEqual(infinity, beamtalk_actor:hibernate_after(bt6858_no_such_module)).

start_options() ->
    ?assertEqual([{hibernate_after, 0}], beamtalk_actor:gen_start_options(?HIBERNATING)),
    ?assertEqual([], beamtalk_actor:gen_start_options(?PLAIN)).

every_path_hibernates() ->
    [
        ?assertEqual({Path, hibernation}, {Path, parked_after_start(Start)})
     || {Path, Start} <- start_paths(?HIBERNATING) ++ monitored_paths(?HIBERNATING)
    ].

other_actors_do_not() ->
    [
        ?assertEqual({Path, loop}, {Path, parked_after_start(Start)})
     || {Path, Start} <- start_paths(?PLAIN) ++ monitored_paths(?PLAIN)
    ].

every_native_path_hibernates() ->
    [
        ?assertEqual({Path, hibernation}, {Path, parked_after_start(Start)})
     || {Path, Start} <- shared_paths(?NATIVE)
    ].

native_refused() ->
    [
        ?assertMatch(
            {Path,
                {error, #beamtalk_error{
                    kind = unsupported_operation,
                    class = 'HibernatingNativeRefused',
                    selector = hibernateAfter
                }}},
            {Path, Start()}
        )
     || {Path, Start} <- shared_paths(?NATIVE_REFUSED)
    ],
    %% `spawn` raises that error itself, and its hint says what to export.
    try ?NATIVE_REFUSED:spawn() of
        Actor -> ?assertEqual(refused, Actor)
    catch
        error:#{error := #beamtalk_error{kind = Kind, hint = {beamtalk_string, Hint}}} ->
            ?assertEqual(unsupported_operation, Kind),
            ?assertNotEqual(nomatch, binary:match(Hint, <<"start_link/2">>)),
            ?assertNotEqual(nomatch, binary:match(Hint, <<"beamtalk_test_native_counter">>))
    end.

wakes_and_keeps_state() ->
    with_actor(fun(Pid) ->
        [
            begin
                ?assertEqual(hibernation, parked_in(Pid)),
                ?assertEqual(N, beamtalk_actor:sync_send(Pid, increment, []))
            end
         || N <- [1, 2, 3]
        ],
        ?assertEqual(hibernation, parked_in(Pid))
    end).

suspend_and_resume() ->
    with_actor(fun(Pid) ->
        1 = beamtalk_actor:sync_send(Pid, increment, []),
        hibernation = parked_in(Pid),
        ok = sys:suspend(Pid),
        ok = beamtalk_actor:cast_send(Pid, increment, []),
        ok = sys:resume(Pid),
        ?assertEqual(3, beamtalk_actor:sync_send(Pid, increment, [])),
        ?assertEqual(hibernation, parked_in(Pid))
    end).

code_change_while_hibernating() ->
    with_actor(fun(Pid) ->
        1 = beamtalk_actor:sync_send(Pid, increment, []),
        hibernation = parked_in(Pid),
        ?assertEqual(
            {ok, 1, []},
            beamtalk_hot_reload:trigger_code_change(?HIBERNATING, [Pid], #{module => ?HIBERNATING})
        ),
        ?assertEqual(hibernation, parked_in(Pid)),
        ?assertEqual(2, beamtalk_actor:sync_send(Pid, increment, []))
    end).

%% Two loads of the class module: the second removes the code the actor started
%% with, which kills a process that still refers to it.
purge_while_hibernating() ->
    with_actor(fun(Pid) ->
        1 = beamtalk_actor:sync_send(Pid, increment, []),
        hibernation = parked_in(Pid),
        [
            begin
                _ = code:purge(?HIBERNATING),
                {module, ?HIBERNATING} = code:load_file(?HIBERNATING)
            end
         || _ <- [1, 2]
        ],
        ?assertEqual(2, beamtalk_actor:sync_send(Pid, increment, [])),
        ?assertEqual(hibernation, parked_in(Pid))
    end).

%%% ---------------------------------------------------------------------
%%% Helpers

with_actor(Test) ->
    {ok, Pid} = beamtalk_actor:safe_spawn(?HIBERNATING, #{}),
    try
        Test(Pid)
    after
        stop(Pid)
    end.

parked_after_start(Start) ->
    {ok, Pid} = Start(),
    try
        parked_in(Pid)
    after
        stop(Pid)
    end.

%% Where the process waits for its next message, once it waits with an empty
%% mailbox: `hibernation` or the ordinary `loop`. The three items are one
%% consistent snapshot.
parked_in(Pid) ->
    Items = [status, message_queue_len, current_function],
    Probe = fun() ->
        case erlang:process_info(Pid, Items) of
            [{status, waiting}, {message_queue_len, 0}, {current_function, MFA}] -> {ok, MFA};
            Busy -> Busy
        end
    end,
    case beamtalk_test_wait:value(Probe, 4000) of
        {gen_server, loop_hibernate, _} -> hibernation;
        {gen_server, loop, _} -> loop
    end.

stop(Pid) ->
    unlink(Pid),
    ok = gen_server:stop(Pid).

%% The paths that take a compiled or a `native:` class: each answers
%% `{ok, Pid} | {error, _}`.
shared_paths(Module) ->
    Named = fun(Scope) ->
        fun() ->
            Name = beamtalk_test_unique:atom("bt6858_named"),
            beamtalk_actor_start:safe_spawn_named(Scope, linked, Name, Module, #{})
        end
    end,
    [
        {safe_spawn, fun() -> beamtalk_actor:safe_spawn(Module, #{}) end},
        {safe_spawn_linked, fun() -> beamtalk_actor:safe_spawn_linked(Module, #{}) end},
        {safe_spawn_named_local, Named(local)},
        {safe_spawn_named_global, Named(global)},
        {supervisor_child, fun() -> beamtalk_supervisor:start_actor_child(Module, #{}) end}
    ].

%% Also the starts of a host application's own supervision tree.
start_paths(Module) ->
    Named = fun(Start) ->
        fun() -> Start({local, beamtalk_test_unique:atom("bt6858_host")}) end
    end,
    shared_paths(Module) ++
        [
            {start_link_2, fun() -> beamtalk_actor:start_link(Module, #{}) end},
            {start_link_3, Named(fun(N) -> beamtalk_actor:start_link(N, Module, #{}) end)},
            {generated_start_link_1, fun() -> Module:start_link(#{}) end},
            {generated_start_link_2, Named(fun(N) -> Module:start_link(N, #{}) end)}
        ].

monitored_paths(Module) ->
    [
        {F, fun() ->
            {ok, {Pid, MonRef}} = beamtalk_actor:F(Module, #{}),
            true = erlang:demonitor(MonRef, [flush]),
            %% The asynchronous start may not have entered the loop yet.
            ok = beamtalk_test_wait:sync(Pid),
            {ok, Pid}
        end}
     || F <- [safe_spawn_monitored, safe_spawn_monitored_async]
    ].
