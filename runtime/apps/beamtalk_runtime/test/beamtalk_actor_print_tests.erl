%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

%%% **DDD Context:** Object System Context

-module(beamtalk_actor_print_tests).

-moduledoc """
EUnit tests for `beamtalk_actor_print` (BT-5894): the budget and fallback
rules, against stand-in processes. The rendered override text itself is
covered end to end by `actor_transcript_print_override.btscript`.
""".
-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

wedged() ->
    Pid = spawn(fun() ->
        receive
            stop -> ok
        end
    end),
    {Pid, #beamtalk_object{class = 'WedgedCounter', class_mod = bt@wedged, pid = Pid}}.

dead() ->
    Pid = spawn(fun() -> ok end),
    Ref = erlang:monitor(process, Pid),
    receive
        {'DOWN', Ref, process, Pid, _} -> ok
    end,
    #beamtalk_object{class = 'GoneCounter', class_mod = bt@gone, pid = Pid}.

wedged_actor_shows_label_within_budget_test() ->
    {Pid, Obj} = wedged(),
    Start = erlang:monotonic_time(millisecond),
    Text = beamtalk_primitive:display_string(Obj),
    Elapsed = erlang:monotonic_time(millisecond) - Start,
    ?assertMatch(<<"Actor(WedgedCounter, ", _/binary>>, Text),
    ?assert(Elapsed < 1000),
    Pid ! stop.

%% White-box: reads the `'$beamtalk_actor_print_deadline'` process-dictionary key to check the print budget is cleared after the call.
wedged_actors_in_a_list_share_one_budget_test() ->
    {Pids, Objs} = lists:unzip([wedged() || _ <- lists:seq(1, 40)]),
    Start = erlang:monotonic_time(millisecond),
    Text = beamtalk_primitive:display_string(Objs),
    Elapsed = erlang:monotonic_time(millisecond) - Start,
    ?assertMatch(<<"#(Actor(WedgedCounter, ", _/binary>>, Text),
    ?assert(Elapsed < 1500),
    %% Only the first actor was messaged; the spent budget sends no more.
    Queued = [element(2, erlang:process_info(P, message_queue_len)) || P <- Pids],
    ?assertEqual(1, lists:sum(Queued)),
    %% The budget does not leak into the next render.
    ?assertEqual(undefined, erlang:get('$beamtalk_actor_print_deadline')),
    [P ! stop || P <- Pids].

dead_actor_shows_label_without_message_test() ->
    Obj = dead(),
    ?assertMatch(<<"Actor(GoneCounter, ", _/binary>>, beamtalk_actor_print:render(Obj)).

non_pid_identity_shows_label_test() ->
    Obj = #beamtalk_object{class = 'Remote', class_mod = bt@remote, pid = {registered, nobody}},
    ?assertEqual(<<"Actor(Remote, registered, nobody)">>, beamtalk_actor_print:render(Obj)).

self_without_installed_state_shows_label_test() ->
    %% The pid is this process but no callback of it is running: nothing to
    %% run the override on, and a self send would deadlock. Label, at once.
    Obj = #beamtalk_object{class = 'Selfish', class_mod = bt@selfish, pid = self()},
    ?assertMatch(<<"Actor(Selfish, ", _/binary>>, beamtalk_actor_print:render(Obj)).

reply_text_test() ->
    ?assertEqual({ok, <<"a">>}, beamtalk_actor_print:reply_text({beamtalk_string, <<"a">>})),
    ?assertEqual({ok, <<"b">>}, beamtalk_actor_print:reply_text(<<"b">>)),
    ?assertEqual(error, beamtalk_actor_print:reply_text(42)).
