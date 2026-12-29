%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

%%% **DDD Context:** Actor System Context

-module(beamtalk_named_while_starting_tests).

-moduledoc """
BT-7380: an actor or a supervisor has its name before its `init/1` says what class it
is. A lookup by name in between finds it. A process that ended during the lookup is
`name_not_registered`, and one that isn't Beamtalk's stays `wrong_class`.

This module stands in for a compiled class module. Its `init/1` stops where a
generated one has not marked the process yet, and goes on when the test says so.
""".

-behaviour(gen_server).

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").

-export([init/1, handle_call/3, handle_cast/2]).

-define(CLASS, 'Bt7380Starting').
-define(OTHER, 'Bt7380Other').
-define(NAME, bt7380_starting).

init({Test, Answer}) ->
    Test ! {in_init, self()},
    ?awaitMessage(go_on),
    Answer.

handle_call(ping, _From, State) -> {reply, pong, State}.

handle_cast(_Msg, State) -> {noreply, State}.

%%% ---------------------------------------------------------------------
%%% Helpers
%%% ---------------------------------------------------------------------

%% Run `Fun(Pid)` while the process that `Start` starts is in its `init/1`.
while_starting(Start, Fun) ->
    beamtalk_test_boot:registry(),
    beamtalk_test_boot:lock_table(),
    beamtalk_class_metadata:new(),
    beamtalk_test_class:start(?CLASS, #{superclass => none, module => ?MODULE}),
    beamtalk_test_class:start(?OTHER, #{superclass => none, module => bt7380_other}),
    beamtalk_test_class:with_class([?CLASS, ?OTHER], fun() ->
        %% The start answers when `init/1` has, so it needs a process of its own.
        Starter = spawn(fun() ->
            _ = Start(),
            ?awaitMessage(stop, infinity)
        end),
        ?awaitMessage({in_init, Pid}),
        try
            Fun(Pid)
        after
            beamtalk_test_proc:kill_and_wait(Pid),
            beamtalk_test_proc:kill_and_wait(Starter)
        end
    end).

while_actor_starts(ServerName, Fun) ->
    Test = self(),
    while_starting(
        fun() -> gen_server:start(ServerName, ?MODULE, {Test, {ok, #{}}}, []) end, Fun
    ).

while_supervisor_starts(Fun) ->
    Test = self(),
    while_starting(
        fun() ->
            supervisor:start_link({local, ?NAME}, ?MODULE, {Test, {ok, {#{}, []}}})
        end,
        Fun
    ).

%% Whether `Actor allRegistered` has the actor under its (local) name.
is_listed() ->
    Listed = beamtalk_actor_ffi:allRegistered(beamtalk_class_object:new(?CLASS)),
    lists:member(
        {?CLASS, {registered, ?NAME}},
        [{Class, Ref} || #beamtalk_object{class = Class, pid = Ref} <- Listed]
    ).

named(Scope, Class) ->
    beamtalk_actor_ffi:named_lookup(Scope, Class, ?NAME, 'named:').

%%% ---------------------------------------------------------------------
%%% Actors
%%% ---------------------------------------------------------------------

actor_is_found_while_it_starts_test_() ->
    [
        {atom_to_list(Scope), fun() ->
            while_actor_starts({Scope, ?NAME}, fun(Pid) ->
                {ok, Found} = named(Scope, ?CLASS),
                ?assertMatch(#beamtalk_object{class = ?CLASS, class_mod = ?MODULE}, Found),
                ?assertEqual(Ref, Found#beamtalk_object.pid),
                ?assertEqual([?CLASS], beamtalk_actor_registry:pid_class_candidates(Pid)),
                ?assertEqual(Scope =:= local, is_listed()),
                %% What is sent to it now is answered once it has started.
                Request = gen_server:send_request(Pid, ping),
                Pid ! go_on,
                ?assertEqual({reply, pong}, gen_server:receive_response(Request, 5000))
            end)
        end}
     || {Scope, Ref} <- [{local, {registered, ?NAME}}, {global, {global, ?NAME}}]
    ].

actor_of_another_class_is_wrong_class_while_it_starts_test() ->
    while_actor_starts({local, ?NAME}, fun(_Pid) ->
        ?assertMatch({error, #beamtalk_error{kind = wrong_class}}, named(local, ?OTHER))
    end).

process_that_is_not_an_actor_is_wrong_class_test() ->
    Pid = beamtalk_test_proc:spawn_idle(),
    true = register(?NAME, Pid),
    try
        ?assertMatch({error, #beamtalk_error{kind = wrong_class}}, named(local, ?CLASS)),
        ?assertNot(is_listed()),
        ?assertMatch(
            #beamtalk_error{kind = wrong_class},
            beamtalk_actor_ffi:no_class_error(Pid, ?CLASS, ?NAME, 'named:')
        )
    after
        beamtalk_test_proc:kill_and_wait(Pid)
    end.

actor_that_ended_during_the_lookup_is_not_registered_test() ->
    Pid = spawn(fun() -> ok end),
    beamtalk_test_proc:kill_and_wait(Pid),
    ?assertMatch(
        #beamtalk_error{kind = name_not_registered, class = ?CLASS, selector = 'named:'},
        beamtalk_actor_ffi:no_class_error(Pid, ?CLASS, ?NAME, 'named:')
    ).

%% The actor may still run there, so the error doesn't say that the name is free or that
%% the process is somebody else's.
actor_on_a_node_that_does_not_answer_is_reported_as_such_test() ->
    Pid = beamtalk_dist_test_helper:unreachable_pid(bt7380_ghost),
    ?assertEqual(unknown, beamtalk_actor_registry:pid_class_candidates_remote_safe(Pid)),
    #beamtalk_error{kind = name_not_registered, hint = Hint} =
        beamtalk_actor_ffi:no_class_error(Pid, ?CLASS, ?NAME, 'named:'),
    ?assert(beamtalk_test_assert:contains(Hint, <<"did not answer">>)).

%%% ---------------------------------------------------------------------
%%% Supervisors
%%% ---------------------------------------------------------------------

supervisor_is_found_while_it_starts_test() ->
    while_supervisor_starts(fun(Pid) ->
        ?assertEqual(
            {ok, {beamtalk_supervisor, ?CLASS, ?MODULE, Pid}},
            beamtalk_supervisor:named(beamtalk_class_object:new(?CLASS), ?NAME)
        ),
        ?assertMatch(
            {error, #beamtalk_error{kind = wrong_class}},
            beamtalk_supervisor:named(beamtalk_class_object:new(?OTHER), ?NAME)
        ),
        %% A supervisor isn't an actor, starting or not.
        ?assertMatch({error, #beamtalk_error{kind = wrong_class}}, named(local, ?CLASS))
    end).

actor_is_not_a_supervisor_while_it_starts_test() ->
    while_actor_starts({local, ?NAME}, fun(_Pid) ->
        ?assertMatch(
            {error, #beamtalk_error{kind = wrong_class}},
            beamtalk_supervisor:named(beamtalk_class_object:new(?CLASS), ?NAME)
        )
    end).

supervisor_that_ended_during_the_lookup_is_not_registered_test() ->
    Pid = spawn(fun() -> ok end),
    beamtalk_test_proc:kill_and_wait(Pid),
    ?assertMatch(
        {error, #beamtalk_error{kind = name_not_registered, class = ?CLASS}},
        beamtalk_supervisor:named_process(?CLASS, ?NAME, Pid)
    ).
