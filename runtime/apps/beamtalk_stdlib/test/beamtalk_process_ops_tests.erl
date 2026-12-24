%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_process_ops_tests).

%%% **DDD Context:** Runtime Context

-moduledoc "EUnit tests for beamtalk_process_ops (BT-4049).".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").

send_delivers_raw_term_and_answers_nil_test() ->
    ?assertEqual(nil, beamtalk_process_ops:send(self(), {ok, 1})),
    ?awaitMessage(Msg, 1000),
    ?assertEqual({ok, 1}, Msg).

send_to_dead_pid_is_noop_test() ->
    {Pid, Ref} = spawn_monitor(fun() -> ok end),
    ?awaitMessage({'DOWN', Ref, process, Pid, _}),
    ?assertEqual(nil, beamtalk_process_ops:send(Pid, hello)).

make_ref_is_unique_test() ->
    A = beamtalk_process_ops:makeRef(),
    B = beamtalk_process_ops:makeRef(),
    ?assert(is_reference(A)),
    ?assertNotEqual(A, B).

label_round_trip_test() ->
    Parent = self(),
    Pid = spawn(fun() ->
        nil = beamtalk_process_ops:setLabel({ok, 1}),
        Parent ! labelled,
        receive
            stop -> ok
        end
    end),
    receive
        labelled -> ok
    end,
    ?assertEqual({ok, 1}, beamtalk_process_ops:labelOf(Pid)),
    Pid ! stop.

unlabelled_process_answers_nil_test() ->
    Pid = spawn(fun() ->
        receive
            stop -> ok
        end
    end),
    ?assertEqual(nil, beamtalk_process_ops:labelOf(Pid)),
    Pid ! stop.

raw_results_marker_test() ->
    ?assert(beamtalk_process_ops:beamtalk_ffi_raw_results()).

%% BT-6527: the dictionary ops store and answer terms untouched, so a tagged
%% String keeps its tag and a Binary stays a Binary.
dict_round_trips_tagged_string_test() ->
    Key = {beamtalk_process_ops_tests, dict_string},
    Str = {beamtalk_string, <<"ab">>},
    try
        ?assertEqual(undefined, beamtalk_process_ops:dictPut(Key, Str)),
        ?assertEqual(Str, beamtalk_process_ops:dictGet(Key)),
        ?assertEqual(Str, beamtalk_process_ops:dictPut(Key, <<"raw">>)),
        ?assertEqual(<<"raw">>, beamtalk_process_ops:dictErase(Key)),
        ?assertEqual(undefined, beamtalk_process_ops:dictGet(Key))
    after
        erlang:erase(Key)
    end.

%%% ============================================================================
%%% A registration is in place when it returns (BT-7067)
%%% ============================================================================

%% Every way of asking for a process's exit reason reports the real one for an
%% exit that another process causes afterwards, never `noproc'. A flooded
%% off-heap target handles signals from different senders out of order often
%% enough (1% of registrations) for 200 of them to show a monitor that is only
%% sent, not established.
registration_is_established_on_return_test_() ->
    Ways = [
        {"Pid>>monitor", fun(Pid) -> down_of(beamtalk_process_ops:monitor(Pid)) end},
        {"Actor>>monitor", fun(Pid) ->
            down_of(beamtalk_actor_send:sync_send_pid(Pid, monitor, [], undefined))
        end},
        {"Actor>>onExit:", fun(Pid) ->
            Tag = make_ref(),
            Self = self(),
            Block = fun(Why) -> Self ! {Tag, Why} end,
            ok = beamtalk_actor_send:sync_send_pid(Pid, 'onExit:', [Block], undefined),
            fun() ->
                receive
                    {Tag, Why} -> Why
                end
            end
        end}
    ],
    [
        {Name, fun() -> ?assertEqual([], wrong_reasons(Register, 200)) end}
     || {Name, Register} <- Ways
    ].

down_of(Ref) ->
    fun() ->
        receive
            {'DOWN', Ref, process, _, Why} -> Why
        end
    end.

wrong_reasons(Register, Runs) ->
    Killer = spawn_link(fun killer/0),
    Wrong = [
        Why
     || _ <- lists:seq(1, Runs), Why <- [exit_reason(Register, Killer)], Why =/= killed
    ],
    unlink(Killer),
    exit(Killer, kill),
    Wrong.

exit_reason(Register, Killer) ->
    Target = spawn_opt(fun discard/0, [{message_queue_data, off_heap}]),
    Self = self(),
    Flooders = [spawn(fun() -> flood(Target, Self) end) || _ <- [1, 2]],
    [
        receive
            {flooding, F} -> ok
        end
     || F <- Flooders
    ],
    Await = Register(Target),
    %% The kill comes from a third process, told only after the registration.
    Killer ! {kill, Target},
    Why = Await(),
    lists:foreach(fun(F) -> exit(F, kill) end, Flooders),
    Why.

killer() ->
    receive
        {kill, Pid} -> exit(Pid, kill)
    end,
    killer().

discard() ->
    receive
        _ -> discard()
    end.

flood(Target, Owner) ->
    Target ! noise,
    Owner ! {flooding, self()},
    flood_on(Target).

flood_on(Target) ->
    Target ! noise,
    flood_on(Target).
