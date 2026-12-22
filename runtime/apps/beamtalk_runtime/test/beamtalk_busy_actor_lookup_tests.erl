%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

%%% **DDD Context:** Actor System Context

-module(beamtalk_busy_actor_lookup_tests).

-moduledoc """
BT-6848: a lookup of an actor that is running a method must not copy the
actor's state. While a method runs, the state is in the actor's process
dictionary, so a reader that asks for the whole dictionary copies all of it.

Each lookup runs in a process whose heap limit is far below the size of the
actor's state: a lookup that copies the state gets its caller killed. Nothing
here depends on timing. `whole_dictionary_read_is_killed_test_` is the control
that shows the limit does catch such a copy.
""".

-behaviour(gen_server).

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").

-export([init/1, handle_call/3, handle_cast/2]).

-define(CLASS, 'Bt6848Busy').
-define(NAME, bt6848_busy_actor).
%% The state is a list of this many integers: two words each.
-define(STATE_ELEMENTS, 1000000).
-define(CALLER_MAX_WORDS, 500000).

%%% ---------------------------------------------------------------------
%%% An actor held in the middle of a method
%%% ---------------------------------------------------------------------

%% White-box: plants the process-dictionary markers a generated `init/1` leaves behind; `native` plants none, like a `native:` backing module.
init(Kind) ->
    case Kind of
        marked ->
            erlang:put('$beamtalk_actor', ?CLASS),
            erlang:put('$beamtalk_actor_started_at', 42);
        native ->
            ok
    end,
    {ok, #{items => lists:seq(1, ?STATE_ELEMENTS)}}.

%% As a generated `handle_call/3` does: the state is installed for the method.
handle_call({hold, Notify}, _From, State) ->
    Old = beamtalk_actor_state:install(State),
    try
        Notify ! {in_method, self()},
        ?awaitMessage(release, 30000),
        {reply, ok, beamtalk_actor_state:take()}
    after
        beamtalk_actor_state:uninstall(Old)
    end.

handle_cast(_Msg, State) ->
    {noreply, State}.

with_busy(Kind, Fun) ->
    {ok, Pid} = gen_server:start({local, ?NAME}, ?MODULE, Kind, []),
    try
        _ = gen_server:send_request(Pid, {hold, self()}),
        ?awaitMessage({in_method, Pid}),
        Fun(Pid)
    after
        beamtalk_test_proc:kill_and_wait(Pid)
    end.

%% Run `Fun` in a process that is killed once its heap passes the limit.
%% The limit is checked at a garbage collection, so force one while the
%% process still holds whatever `Fun` copied.
limited(Fun) ->
    {Pid, Ref} = spawn_opt(
        fun() ->
            Result = Fun(),
            erlang:garbage_collect(),
            exit({answer, Result})
        end,
        [
            monitor,
            {max_heap_size, #{size => ?CALLER_MAX_WORDS, kill => true, error_logger => false}}
        ]
    ),
    ?awaitMessage({'DOWN', Ref, process, Pid, Reason}),
    Reason.

%%% ---------------------------------------------------------------------
%%% Tests
%%% ---------------------------------------------------------------------

%% White-box: the control reads the whole dictionary on purpose, which is what runtime code must not do.
whole_dictionary_read_is_killed_test() ->
    with_busy(marked, fun(Pid) ->
        ?assertEqual(killed, limited(fun() -> erlang:process_info(Pid, dictionary) end))
    end).

lookups_do_not_copy_the_state_test_() ->
    [
        {atom_to_list(Name), fun() ->
            with_busy(marked, fun(Pid) ->
                ?assertEqual({answer, Expected}, limited(fun() -> Lookup(Pid) end))
            end)
        end}
     || {Name, Expected, Lookup} <- [
            {pid_class_candidates, [?CLASS], fun beamtalk_actor_registry:pid_class_candidates/1},
            {pid_class_candidates_wire, [?CLASS], fun beamtalk_actor:pid_class_candidates/1},
            {pid_class_name, ?CLASS, fun beamtalk_actor_registry:pid_class_name/1},
            {is_beamtalk_actor, true, fun beamtalk_actor_registry:is_beamtalk_actor/1},
            {started_at, 42, fun beamtalk_actor_registry:started_at_from_dictionary/1},
            {all_registered, true, fun(_) ->
                lists:member(?NAME, beamtalk_actor_registry:all_registered())
            end},
            {named, wrong_class, fun(_) ->
                {error, #beamtalk_error{kind = Kind}} =
                    beamtalk_actor_ffi:named_lookup(local, 'Bt6848Other', ?NAME, 'named:'),
                Kind
            end}
        ]
    ].

%% The marker is missing, so these fall through to `'$initial_call'`.
unmarked_process_lookups_do_not_copy_the_state_test_() ->
    [
        {atom_to_list(Name), fun() ->
            with_busy(native, fun(Pid) ->
                ?assertEqual({answer, Expected}, limited(fun() -> Lookup(Pid) end))
            end)
        end}
     || {Name, Expected, Lookup} <- [
            {pid_class_candidates, [], fun beamtalk_actor_registry:pid_class_candidates/1},
            {is_beamtalk_actor, false, fun beamtalk_actor_registry:is_beamtalk_actor/1},
            {process_navigation, otpProcess, fun(Pid) ->
                {ok, [#{kind := Kind}]} = beamtalk_process_navigation:from(Pid),
                Kind
            end}
        ]
    ].

dead_and_missing_keys_test() ->
    with_busy(native, fun(Pid) ->
        ?assertEqual(undefined, beamtalk_process_dictionary:read(Pid, no_such_key)),
        ?assertMatch(
            {ok, {?MODULE, init, 1}}, beamtalk_process_dictionary:read(Pid, '$initial_call')
        ),
        beamtalk_test_proc:kill_and_wait(Pid),
        ?assertEqual(dead, beamtalk_process_dictionary:read(Pid, '$initial_call')),
        ?assertEqual([], beamtalk_actor_registry:pid_class_candidates(Pid)),
        ?assertEqual(undefined, beamtalk_actor_registry:started_at_from_dictionary(Pid)),
        ?assertNot(beamtalk_actor_registry:is_beamtalk_actor(Pid))
    end).
