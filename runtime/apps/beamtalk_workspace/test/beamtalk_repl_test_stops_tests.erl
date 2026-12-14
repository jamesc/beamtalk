%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_repl_test_stops_tests).

-moduledoc """
EUnit tests for `beamtalk_repl_test_stops` (BT-5826): the one process that
holds the stops recorded for stoppable test runs.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

run_id() ->
    list_to_binary("bt5826-run-" ++ beamtalk_test_unique:id()).

stops_test_() ->
    {foreach, fun setup/0, fun cleanup/1, [
        fun a_stop_is_seen_until_consumed/0,
        fun a_stop_is_consumed_once/0,
        fun stops_are_per_run_id/0,
        fun a_stop_expires/0,
        fun a_repeated_stop_restarts_its_period/0,
        fun the_sweep_drops_expired_stops/0,
        fun stops_from_many_cancels_live_in_one_process/0,
        fun a_server_that_ends_during_a_call_answers_the_default/0
    ]}.

%% A short period and sweep, so expiry is observable.
-define(TTL_MS, 600).
-define(SWEEP_MS, 50).

setup() ->
    ok = beamtalk_test_proc:stop_registered(beamtalk_repl_test_stops),
    {ok, _} = beamtalk_repl_test_stops:start_link(#{ttl_ms => ?TTL_MS, sweep_ms => ?SWEEP_MS}),
    ok.

cleanup(_) ->
    beamtalk_test_proc:stop_registered(beamtalk_repl_test_stops).

%% White-box: reads the stop registry's gen_server state to count tracked stops; the registry has no public counter.
stop_count() ->
    #{stops := Stops} = sys:get_state(beamtalk_repl_test_stops),
    map_size(Stops).

a_stop_is_seen_until_consumed() ->
    RunId = run_id(),
    ?assertNot(beamtalk_repl_test_stops:is_stopped(RunId)),
    ok = beamtalk_repl_test_stops:mark(RunId),
    ?assert(beamtalk_repl_test_stops:is_stopped(RunId)),
    ?assert(beamtalk_repl_test_stops:is_stopped(RunId)).

a_stop_is_consumed_once() ->
    RunId = run_id(),
    ok = beamtalk_repl_test_stops:mark(RunId),
    ?assert(beamtalk_repl_test_stops:consume(RunId)),
    ?assertNot(beamtalk_repl_test_stops:consume(RunId)),
    ?assertNot(beamtalk_repl_test_stops:is_stopped(RunId)).

stops_are_per_run_id() ->
    A = run_id(),
    ok = beamtalk_repl_test_stops:mark(A),
    ?assertNot(beamtalk_repl_test_stops:is_stopped(run_id())),
    ?assertNot(beamtalk_repl_test_stops:consume(run_id())),
    ?assert(beamtalk_repl_test_stops:is_stopped(A)).

a_stop_expires() ->
    RunId = run_id(),
    ok = beamtalk_repl_test_stops:mark(RunId),
    %% sleep: let the stop's period (?TTL_MS) run out
    timer:sleep(?TTL_MS + 50),
    ?assertNot(beamtalk_repl_test_stops:is_stopped(RunId)),
    ?assertNot(beamtalk_repl_test_stops:consume(RunId)).

a_repeated_stop_restarts_its_period() ->
    RunId = run_id(),
    ok = beamtalk_repl_test_stops:mark(RunId),
    %% sleep: most of the first period passes before the second stop
    timer:sleep(?TTL_MS - 200),
    ok = beamtalk_repl_test_stops:mark(RunId),
    %% sleep: past the first period's end, well inside the second's
    timer:sleep(300),
    ?assert(beamtalk_repl_test_stops:is_stopped(RunId)),
    ?assertEqual(1, stop_count()).

the_sweep_drops_expired_stops() ->
    lists:foreach(fun(_) -> ok = beamtalk_repl_test_stops:mark(run_id()) end, lists:seq(1, 3)),
    ?assertEqual(3, stop_count()),
    %% sleep: the period runs out and at least one sweep follows
    timer:sleep(?TTL_MS + 3 * ?SWEEP_MS),
    ?assertEqual(0, stop_count()).

%% The point of BT-5826: no process per stop.
stops_from_many_cancels_live_in_one_process() ->
    Before = erlang:system_info(process_count),
    lists:foreach(
        fun(_) -> {value, _} = beamtalk_repl_test_runs:cancel(run_id()) end, lists:seq(1, 50)
    ),
    ?assertEqual(50, stop_count()),
    ?assert(erlang:system_info(process_count) < Before + 50).

%% The callers are a request process and a run: a server that ends while they
%% wait answers the default rather than taking them down.
a_server_that_ends_during_a_call_answers_the_default() ->
    ok = beamtalk_test_proc:stop_registered(beamtalk_repl_test_stops),
    register_ending_server(),
    ?assertNot(beamtalk_repl_test_stops:is_stopped(run_id())),
    register_ending_server(),
    ?assertEqual({error, not_running}, beamtalk_repl_test_stops:mark(run_id())),
    %% Killed, or shut down by its supervisor, mid-call: the same.
    register_ending_server(kill),
    ?assertNot(beamtalk_repl_test_stops:consume(run_id())),
    register_ending_server({shutdown, restart}),
    ?assertNot(beamtalk_repl_test_stops:is_stopped(run_id())).

%% Register, under the server's name, a process that ends when it is called.
register_ending_server() ->
    register_ending_server(normal).

register_ending_server(Reason) ->
    Ending = spawn(fun() ->
        receive
            {'$gen_call', _, _} -> exit(Reason)
        end
    end),
    true = register(beamtalk_repl_test_stops, Ending).

%% BT-5830: a server with a small cap, so the cap is reached in a test.
capped_test_() ->
    {foreach, fun setup_capped/0, fun cleanup/1, [
        fun past_the_cap_a_new_stop_is_refused/0,
        fun at_the_cap_a_recorded_stop_can_still_be_renewed/0,
        fun expired_stops_do_not_count_towards_the_cap/0,
        fun past_the_cap_cancel_tests_still_stops_a_registered_run/0,
        fun past_the_cap_a_stop_before_the_run_is_a_stop_not_recorded_error/0
    ]}.

-define(MAX_STOPS, 3).

setup_capped() ->
    ok = beamtalk_test_proc:stop_registered(beamtalk_repl_test_stops),
    {ok, _} = beamtalk_repl_test_stops:start_link(#{
        ttl_ms => ?TTL_MS, sweep_ms => 60000, max_stops => ?MAX_STOPS
    }),
    ok.

fill_to_the_cap() ->
    [
        begin
            RunId = run_id(),
            ok = beamtalk_repl_test_stops:mark(RunId),
            RunId
        end
     || _ <- lists:seq(1, ?MAX_STOPS)
    ].

past_the_cap_a_new_stop_is_refused() ->
    _ = fill_to_the_cap(),
    Over = run_id(),
    ?assertEqual({error, full}, beamtalk_repl_test_stops:mark(Over)),
    ?assertNot(beamtalk_repl_test_stops:is_stopped(Over)),
    ?assertEqual(?MAX_STOPS, stop_count()).

at_the_cap_a_recorded_stop_can_still_be_renewed() ->
    [First | _] = fill_to_the_cap(),
    ?assertEqual(ok, beamtalk_repl_test_stops:mark(First)),
    %% A consumed stop frees its place.
    ?assert(beamtalk_repl_test_stops:consume(First)),
    ?assertEqual(ok, beamtalk_repl_test_stops:mark(run_id())).

expired_stops_do_not_count_towards_the_cap() ->
    _ = fill_to_the_cap(),
    %% sleep: let every recorded stop's period (?TTL_MS) run out; the sweep
    %% (every 60 s here) has not dropped them yet
    timer:sleep(?TTL_MS + 50),
    ?assertEqual(ok, beamtalk_repl_test_stops:mark(run_id())),
    ?assertEqual(1, stop_count()).

%% Past the cap, a run already registered still has its stop recorded: it is
%% killed and answers a Stop, not a failure.
past_the_cap_cancel_tests_still_stops_a_registered_run() ->
    Test = self(),
    RunId = run_id(),
    {Worker, Result} = start_blocking_run(Test, RunId),
    WRef = monitor(process, Worker),
    _ = fill_to_the_cap(),
    ?assertEqual({value, #{<<"stopped">> => 1}}, beamtalk_repl_test_runs:cancel(RunId)),
    receive
        {'DOWN', WRef, process, Worker, killed} -> ok
    after 5000 -> error(run_not_killed)
    end,
    ?assertMatch(
        {error, #beamtalk_error{kind = interrupted, class = 'TestRunner'}}, Result()
    ).

%% Past the cap, a stop for a run not registered yet cannot be recorded:
%% `cancel-tests` says so with a kind of its own, so the client sends it again.
past_the_cap_a_stop_before_the_run_is_a_stop_not_recorded_error() ->
    _ = fill_to_the_cap(),
    ?assertMatch(
        {error, #beamtalk_error{kind = stop_not_recorded, class = 'TestRunner'}},
        beamtalk_repl_test_runs:cancel(run_id())
    ).

%% Start a run that blocks; answer its worker pid and a fun that waits for the
%% run's result.
start_blocking_run(Test, RunId) ->
    Tag = make_ref(),
    spawn(fun() ->
        Test !
            {Tag,
                beamtalk_repl_test_runs:run(RunId, fun() ->
                    Test ! {Tag, started, self()},
                    receive
                        release -> {value, done}
                    end
                end)}
    end),
    Worker =
        receive
            {Tag, started, W} -> W
        after 5000 -> error(work_never_started)
        end,
    Result = fun() ->
        receive
            {Tag, R} -> R
        after 5000 -> error(no_result)
        end
    end,
    {Worker, Result}.
