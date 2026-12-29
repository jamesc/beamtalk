%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_repl_test_runs_tests).

-moduledoc """
EUnit tests for `beamtalk_repl_test_runs` and the `cancel-tests` op (BT-5728):
a test run started with a `run` id can be stopped through an operation, and a
stop that arrives before the run keeps it from starting.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

%% Every test needs the owner of the recorded stops (BT-5826), which the
%% workspace supervisor starts on a real node.
test_runs_test_() ->
    {setup, fun setup/0, fun cleanup/1, [
        fun without_a_run_id_the_work_runs_in_the_caller/0,
        fun with_a_run_id_the_work_runs_in_its_own_process/0,
        fun an_invalid_run_id_is_refused_and_the_work_does_not_run/0,
        fun cancel_stops_a_running_run/0,
        fun cancel_names_only_its_own_run/0,
        fun a_stop_before_the_run_keeps_it_from_starting/0,
        fun repeated_stops_keep_one_marker/0,
        fun a_crashing_run_is_a_structured_error/0,
        fun cancel_needs_a_run_id/0,
        fun load_project_takes_a_run_id/0,
        fun cancel_tests_is_a_change_op_routed_through_request/0,
        fun test_all_with_a_stopped_run_id_does_not_run/0,
        fun the_id_is_free_again_after_a_stop_ends_a_run/0,
        fun a_run_killed_without_a_stop_is_a_failure/0,
        fun the_run_dies_with_its_request_process/0,
        fun the_run_is_watched_before_its_work_starts/0,
        fun without_the_owner_a_stop_is_refused/0
    ]}.

setup() ->
    ok = beamtalk_test_proc:stop_registered(beamtalk_repl_test_stops),
    start_stops().

%% Start the owner unlinked, or keep one a running workspace supervisor has
%% just restarted.
start_stops() ->
    case beamtalk_repl_test_stops:start_link() of
        {ok, Pid} ->
            unlink(Pid),
            ok;
        {error, {already_started, _}} ->
            ok
    end.

cleanup(_) ->
    beamtalk_test_proc:stop_registered(beamtalk_repl_test_stops).

run_id() ->
    list_to_binary("bt5728-run-" ++ beamtalk_test_unique:id()).

%% Work that reports its pid to the test, then blocks until released.
blocking_work(Test) ->
    fun() ->
        Test ! {work_started, self()},
        receive
            release -> {value, done}
        end
    end.

without_a_run_id_the_work_runs_in_the_caller() ->
    Self = self(),
    ?assertEqual(
        {value, Self}, beamtalk_repl_test_runs:run(undefined, fun() -> {value, self()} end)
    ).

with_a_run_id_the_work_runs_in_its_own_process() ->
    Self = self(),
    {value, Pid} = beamtalk_repl_test_runs:run(
        run_id(), fun() -> {value, self()} end
    ),
    ?assertNotEqual(Self, Pid).

an_invalid_run_id_is_refused_and_the_work_does_not_run() ->
    Fail = fun() -> error(must_not_run) end,
    lists:foreach(
        fun(Bad) ->
            ?assertMatch(
                {error, #beamtalk_error{kind = invalid_argument}},
                beamtalk_repl_test_runs:run(Bad, Fail)
            )
        end,
        [<<>>, 42, binary:copy(<<"x">>, 257)]
    ).

await_work() ->
    receive
        {work_started, Worker} -> Worker
    after 5000 -> error(work_never_started)
    end.

cancel_stops_a_running_run() ->
    Test = self(),
    RunId = run_id(),
    Caller = spawn(fun() ->
        Test ! {result, beamtalk_repl_test_runs:run(RunId, blocking_work(Test))}
    end),
    Worker = await_work(),
    WRef = monitor(process, Worker),
    ?assertEqual(
        {value, #{<<"stopped">> => 1}}, beamtalk_repl_test_runs:cancel(RunId)
    ),
    receive
        {'DOWN', WRef, process, Worker, Reason} -> ?assertEqual(killed, Reason)
    after 5000 -> error(worker_not_stopped)
    end,
    receive
        {result, Result} ->
            ?assertMatch(
                {error, #beamtalk_error{kind = interrupted, class = 'TestRunner'}}, Result
            )
    after 5000 -> error(no_result)
    end,
    %% The process serving the request was not the one stopped: it answered.
    ?assertNotEqual(Caller, Worker).

cancel_names_only_its_own_run() ->
    Test = self(),
    RunId = run_id(),
    spawn(fun() ->
        Test ! {result, beamtalk_repl_test_runs:run(RunId, blocking_work(Test))}
    end),
    Worker = await_work(),
    ?assertEqual(
        {value, #{<<"stopped">> => 0}},
        beamtalk_repl_test_runs:cancel(run_id())
    ),
    ?assert(is_process_alive(Worker)),
    Worker ! release,
    receive
        {result, Result} -> ?assertEqual({value, done}, Result)
    after 5000 -> error(no_result)
    end.

a_stop_before_the_run_keeps_it_from_starting() ->
    RunId = run_id(),
    ?assertEqual(
        {value, #{<<"stopped">> => 0}}, beamtalk_repl_test_runs:cancel(RunId)
    ),
    ?assertMatch(
        {error, #beamtalk_error{kind = interrupted}},
        beamtalk_repl_test_runs:run(RunId, fun() -> error(must_not_run) end)
    ).

%% Repeated stops of one id keep one stop, not one entry (or process) each.
repeated_stops_keep_one_marker() ->
    RunId = run_id(),
    Before = stop_count(),
    lists:foreach(
        fun(_) -> {value, _} = beamtalk_repl_test_runs:cancel(RunId) end, lists:seq(1, 5)
    ),
    ?assertEqual(Before + 1, stop_count()),
    ?assertMatch(
        {error, #beamtalk_error{kind = interrupted}},
        beamtalk_repl_test_runs:run(RunId, fun() -> error(must_not_run) end)
    ),
    ?assertEqual(Before, stop_count()).

%% How many stops the owner holds.
%% White-box: reads the stop registry's gen_server state to count tracked stops; the registry has no public counter.
stop_count() ->
    #{stops := Stops} = sys:get_state(beamtalk_repl_test_stops),
    map_size(Stops).

a_crashing_run_is_a_structured_error() ->
    ?assertMatch(
        {error, #beamtalk_error{kind = runtime_error, class = 'TestRunner'}},
        beamtalk_repl_test_runs:run(run_id(), fun() -> exit(boom) end)
    ).

%% BT-7358: a stop that is recorded first keeps the load from starting.
load_project_takes_a_run_id() ->
    RunId = run_id(),
    {value, _} = beamtalk_repl_test_runs:cancel(RunId),
    ?assertMatch(
        {error, #beamtalk_error{kind = interrupted}},
        beamtalk_repl_ops_load:handle_term(
            <<"load-project">>, #{<<"run">> => RunId}, undefined, self()
        )
    ),
    ?assertMatch(
        {error, #beamtalk_error{kind = invalid_argument}},
        beamtalk_repl_ops_load:handle_term(
            <<"load-project">>, #{<<"run">> => <<>>}, undefined, self()
        )
    ).

cancel_needs_a_run_id() ->
    ?assertMatch(
        {error, #beamtalk_error{kind = invalid_argument}}, beamtalk_repl_test_runs:cancel(undefined)
    ),
    ?assertMatch(
        {error, #beamtalk_error{kind = invalid_argument}},
        beamtalk_repl_test_runs:cancel(7)
    ).

%% The op is routed by the table and needs the `change` grant, like `test`.
cancel_tests_is_a_change_op_routed_through_request() ->
    ?assertEqual({ok, change}, beamtalk_repl_op_table:access(<<"cancel-tests">>)),
    ?assertEqual(
        {value, #{<<"stopped">> => 0}},
        beamtalk_repl_ops:request(<<"cancel-tests">>, #{<<"run">> => run_id()}, self())
    ),
    ?assertMatch(
        {error, #beamtalk_error{kind = permission_denied}},
        beamtalk_repl_ops:request(<<"cancel-tests">>, #{<<"run">> => run_id()}, self(), [read])
    ).

%% `test-all` with a `run` id goes through the stoppable path: a stop recorded
%% first means the request answers `interrupted` without running anything.
test_all_with_a_stopped_run_id_does_not_run() ->
    RunId = run_id(),
    {value, _} = beamtalk_repl_ops:request(<<"cancel-tests">>, #{<<"run">> => RunId}, self()),
    ?assertMatch(
        {error, #beamtalk_error{kind = interrupted}},
        beamtalk_repl_ops:request(<<"test-all">>, #{<<"run">> => RunId}, self())
    ).

%% A stop that ended a run is consumed: the id can start a new run.
the_id_is_free_again_after_a_stop_ends_a_run() ->
    Test = self(),
    RunId = run_id(),
    spawn(fun() -> Test ! {result, beamtalk_repl_test_runs:run(RunId, blocking_work(Test))} end),
    _Worker = await_work(),
    {value, #{<<"stopped">> := 1}} = beamtalk_repl_test_runs:cancel(RunId),
    receive
        {result, {error, #beamtalk_error{kind = interrupted}}} -> ok
    after 5000 -> error(no_result)
    end,
    ?assertEqual({value, again}, beamtalk_repl_test_runs:run(RunId, fun() -> {value, again} end)).

%% A run killed by something other than a stop is a failure, not a Stop.
a_run_killed_without_a_stop_is_a_failure() ->
    Test = self(),
    RunId = run_id(),
    spawn(fun() -> Test ! {result, beamtalk_repl_test_runs:run(RunId, blocking_work(Test))} end),
    Worker = await_work(),
    exit(Worker, kill),
    receive
        {result, Result} ->
            ?assertMatch({error, #beamtalk_error{kind = runtime_error}}, Result)
    after 5000 -> error(no_result)
    end.

%% The run does not outlive the process serving its request.
the_run_dies_with_its_request_process() ->
    Test = self(),
    RunId = run_id(),
    Caller = spawn(fun() -> beamtalk_repl_test_runs:run(RunId, blocking_work(Test)) end),
    Worker = await_work(),
    WRef = monitor(process, Worker),
    exit(Caller, kill),
    receive
        {'DOWN', WRef, process, Worker, _} -> ok
    after 5000 -> error(run_outlived_its_request)
    end.

%% BT-5828: the run starts the watcher that kills it when its request process
%% goes, and does no work until that watcher monitors the request process.
%% Started by the request process after the run, it left a gap in which the
%% request could die with nothing watching it. The gap is too narrow to hit on
%% demand, so this checks the invariant that closes it: by the time the work
%% runs, a watcher the run itself started already monitors the requester.
the_run_is_watched_before_its_work_starts() ->
    Test = self(),
    RunId = run_id(),
    Caller = spawn(fun() ->
        Requester = self(),
        Test ! {caller, Requester},
        Test !
            {result,
                beamtalk_repl_test_runs:run(RunId, fun() -> {value, watchers_of(Requester)} end)}
    end),
    receive
        {result, Result} ->
            %% One watcher, started by the run, monitoring the requester.
            ?assertMatch({value, [_]}, Result),
            {value, [Watcher]} = Result,
            ?assertEqual({process, Caller}, Watcher)
    after 5000 -> error(no_result)
    end.

%% For the calling run: the processes it started that monitor it, each listed
%% by what it monitors other than the run (the requester, when it is a watcher).
watchers_of(Requester) ->
    Run = self(),
    {monitored_by, By} = process_info(Run, monitored_by),
    [
        Watched
     || P <- By,
        is_pid(P),
        process_info(P, parent) =:= {parent, Run},
        {monitors, Monitors} <- [process_info(P, monitors)],
        Watched <- Monitors,
        Watched =:= {process, Requester}
    ].

%% BT-5826: with nothing to record a stop in, `cancel-tests` still kills a
%% registered run, but says the stop was not recorded rather than answer one a
%% run about to register would not see.
without_the_owner_a_stop_is_refused() ->
    Test = self(),
    RunId = run_id(),
    spawn(fun() -> Test ! {result, beamtalk_repl_test_runs:run(RunId, blocking_work(Test))} end),
    Worker = await_work(),
    WRef = monitor(process, Worker),
    ok = beamtalk_test_proc:stop_registered(beamtalk_repl_test_stops),
    try
        ?assertMatch(
            {error, #beamtalk_error{kind = stop_not_recorded, class = 'TestRunner'}},
            beamtalk_repl_test_runs:cancel(RunId)
        ),
        receive
            {'DOWN', WRef, process, Worker, killed} -> ok
        after 5000 -> error(run_not_killed)
        end
    after
        start_stops()
    end.
