%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_edit_executor_tests).

%%% **DDD Context:** Workspace Context

-moduledoc """
BT-5952 (ADR 0157, stage A2): the edit executor. One writer, first come first
served, each edit in an install job; submitters are monitored; `no_wait` and
`{deadline, Ms}` refuse instead of waiting; a nested edit, a lock holder and a
class process never queue; with no executor the edit runs as before.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

executor_test_() ->
    {foreach, fun start/0, fun stop/1, [
        fun key_normalises_atoms_binaries_and_strings/1,
        fun an_edit_runs_in_an_install_job/1,
        fun edits_run_one_at_a_time_in_submission_order/1,
        fun a_raise_comes_back_unchanged/1,
        fun a_killed_job_is_reported_and_the_queue_goes_on/1,
        fun a_dead_submitters_unstarted_edit_is_dropped/1,
        fun a_dead_submitters_started_edit_finishes/1,
        fun no_wait_is_refused_while_busy_and_runs_when_idle/1,
        fun a_deadline_removes_the_edit_from_the_queue/1,
        fun a_nested_edit_runs_inline/1,
        fun a_caller_holding_a_lock_runs_inline/1,
        fun a_class_process_never_queues_and_refuses_its_own_class/1,
        fun an_interrupt_cancels_a_queued_edit/1,
        fun a_restarted_executor_waits_for_a_surviving_job/1,
        fun with_no_executor_the_edit_runs_as_before/1
    ]}.

start() ->
    stop(ok),
    {ok, Lock} = beamtalk_workspace_class_lock:start_link(),
    {ok, Sup} = beamtalk_workspace_install_job_sup:start_link(),
    {ok, Exec} = beamtalk_workspace_edit_executor:start_link(),
    #{lock => Lock, sup => Sup, exec => Exec}.

stop(_) ->
    application:unset_env(beamtalk_workspace, install_job_deadline_ms),
    beamtalk_test_proc:stop_registered(beamtalk_workspace_edit_executor),
    beamtalk_test_proc:stop_registered(beamtalk_workspace_install_job_sup),
    beamtalk_test_proc:stop_registered(beamtalk_workspace_class_lock).

edit(Keys) ->
    #{keys => Keys}.

key_normalises_atoms_binaries_and_strings(_) ->
    fun() ->
        ?assertEqual(<<"Foo">>, beamtalk_workspace_edit_executor:key('Foo')),
        ?assertEqual(<<"Foo">>, beamtalk_workspace_edit_executor:key(<<"Foo">>)),
        ?assertEqual(<<"Foo">>, beamtalk_workspace_edit_executor:key("Foo")),
        ?assertEqual(
            <<"Fö"/utf8>>, beamtalk_workspace_edit_executor:key([$F, 246])
        )
    end.

an_edit_runs_in_an_install_job(_) ->
    fun() ->
        Caller = self(),
        {ok, {Pid, InJob, Ctx}} = beamtalk_workspace_edit_executor:run(
            #{keys => ["Foo", 'Bar', <<"Foo">>]},
            fun(Ctx) -> {self(), beamtalk_workspace_install_job:in_job(), Ctx} end
        ),
        ?assertNotEqual(Caller, Pid),
        ?assert(InJob),
        %% Keys are normalised and de-duplicated; `wait` is filled in.
        ?assertEqual([<<"Bar">>, <<"Foo">>], maps:get(keys, Ctx)),
        ?assertEqual(infinity, maps:get(wait, Ctx))
    end.

edits_run_one_at_a_time_in_submission_order(_) ->
    fun() ->
        Test = self(),
        First = submit_async(Test, blocker(Test, first)),
        FirstJob = await_started(first),
        Second = submit_async(Test, marker(Test, second)),
        ok = wait_queued(1),
        Third = submit_async(Test, marker(Test, third)),
        ok = wait_queued(2),
        ?assertEqual([Second, Third], beamtalk_workspace_edit_executor:queued()),
        %% Neither queued edit starts while the first runs.
        ok = refute_started(second),
        ok = refute_started(third),
        FirstJob ! release,
        ?assertEqual({ok, first}, await_result(First)),
        ?assertEqual({ok, second}, await_result(Second)),
        ?assertEqual({ok, third}, await_result(Third)),
        ?assertEqual([{finished, first}, {started, second}, {started, third}], collect_events())
    end.

a_raise_comes_back_unchanged(_) ->
    fun() ->
        ?assertError(
            boom,
            beamtalk_workspace_edit_executor:run(edit([<<"Foo">>]), fun(_) -> erlang:error(boom) end)
        ),
        %% The executor is free again.
        ?assertEqual(
            {ok, ok}, beamtalk_workspace_edit_executor:run(edit([<<"Foo">>]), fun(_) -> ok end)
        )
    end.

%% Crash in the job: a job killed mid-edit answers its submitter with the
%% structured error, and the next queued edit runs.
a_killed_job_is_reported_and_the_queue_goes_on(_) ->
    fun() ->
        Test = self(),
        Doomed = submit_async(Test, blocker(Test, doomed)),
        JobPid = await_started(doomed),
        Next = submit_async(Test, marker(Test, next)),
        ok = wait_queued(1),
        exit(JobPid, kill),
        ?assertMatch({raised, #beamtalk_error{kind = load_error}}, await_result(Doomed)),
        ?assertEqual({ok, next}, await_result(Next))
    end.

a_dead_submitters_unstarted_edit_is_dropped(_) ->
    fun() ->
        Test = self(),
        Running = submit_async(Test, blocker(Test, running)),
        RunningJob = await_started(running),
        Dropped = submit_async(Test, marker(Test, dropped)),
        ok = wait_queued(1),
        exit(Dropped, kill),
        ok = wait_queued(0),
        RunningJob ! release,
        ?assertEqual({ok, running}, await_result(Running)),
        ok = refute_started(dropped),
        ?assertEqual(
            {ok, again},
            beamtalk_workspace_edit_executor:run(edit([<<"Foo">>]), fun(_) -> again end)
        )
    end.

%% An edit that has started is past the point where its submitter's death
%% matters: it finishes, and the next edit runs after it.
a_dead_submitters_started_edit_finishes(_) ->
    fun() ->
        Test = self(),
        Started = submit_async(Test, blocker(Test, started)),
        StartedJob = await_started(started),
        exit(Started, kill),
        Next = submit_async(Test, marker(Test, next)),
        ok = wait_queued(1),
        StartedJob ! release,
        ?assertEqual({ok, next}, await_result(Next)),
        ?assertEqual([{finished, started}, {started, next}], collect_events())
    end.

no_wait_is_refused_while_busy_and_runs_when_idle(_) ->
    fun() ->
        Test = self(),
        NoWait = #{keys => [<<"Foo">>], wait => no_wait},
        ?assertEqual({ok, idle}, beamtalk_workspace_edit_executor:run(NoWait, fun(_) -> idle end)),
        Running = submit_async(Test, blocker(Test, running)),
        RunningJob = await_started(running),
        {error, Error} = beamtalk_workspace_edit_executor:run(NoWait, fun(_) ->
            Test ! {started, refused, self()},
            ran
        end),
        ?assertMatch(#beamtalk_error{kind = load_error}, Error),
        ?assertNotEqual(nomatch, string:find(message_text(Error), "Foo")),
        ?assertEqual([], beamtalk_workspace_edit_executor:queued()),
        RunningJob ! release,
        ?assertEqual({ok, running}, await_result(Running)),
        ok = refute_started(refused)
    end.

a_deadline_removes_the_edit_from_the_queue(_) ->
    fun() ->
        Test = self(),
        Running = submit_async(Test, blocker(Test, running)),
        RunningJob = await_started(running),
        Edit = #{keys => [<<"Foo">>], wait => {deadline, 100}},
        {error, Error} = beamtalk_workspace_edit_executor:run(Edit, marker(Test, expired_edit)),
        ?assertMatch(#beamtalk_error{kind = load_error}, Error),
        ?assertEqual([], beamtalk_workspace_edit_executor:queued()),
        RunningJob ! release,
        ?assertEqual({ok, running}, await_result(Running)),
        ok = refute_started(expired_edit),
        %% A deadline that is not reached does not refuse.
        ?assertEqual(
            {ok, fine},
            beamtalk_workspace_edit_executor:run(
                #{keys => [<<"Foo">>], wait => {deadline, 5000}}, fun(_) -> fine end
            )
        )
    end.

a_nested_edit_runs_inline(_) ->
    fun() ->
        {ok, {Outer, Inner}} = beamtalk_workspace_edit_executor:run(edit([<<"Foo">>]), fun(_) ->
            {ok, InnerPid} = beamtalk_workspace_edit_executor:run(
                edit([<<"Bar">>]), fun(_) -> self() end
            ),
            {self(), InnerPid}
        end),
        ?assertEqual(Outer, Inner)
    end.

a_caller_holding_a_lock_runs_inline(_) ->
    fun() ->
        Self = self(),
        beamtalk_workspace_class_lock:with_class(<<"Foo">>, fun() ->
            ?assertEqual(
                {ok, Self},
                beamtalk_workspace_edit_executor:run(edit([<<"Bar">>]), fun(_) -> self() end)
            )
        end)
    end.

%% BT-5942: a class process cannot wait for a job that calls back into it, so it
%% never queues, even while the executor is busy; its own class is refused.
a_class_process_never_queues_and_refuses_its_own_class(_) ->
    fun() ->
        Test = self(),
        Name = 'Bt5952ExecClass',
        Running = submit_async(Test, blocker(Test, running)),
        RunningJob = await_started(running),
        Pid = spawn_link(fun() ->
            beamtalk_class_registry:record_class_pid(self(), Name),
            receive
                go ->
                    Result =
                        try
                            {ok, RanIn} = beamtalk_workspace_edit_executor:run(
                                edit([<<"Other">>]), fun(_) -> self() end
                            ),
                            ?assertEqual(self(), RanIn),
                            ?assertBtError(
                                load_error,
                                Name,
                                beamtalk_workspace_edit_executor:run(
                                    edit([Name]), fun(_) -> ran end
                                )
                            ),
                            ok
                        catch
                            Class:Reason -> {Class, Reason}
                        end,
                    Test ! {done, self(), Result}
            end
        end),
        Pid ! go,
        receive
            {done, Pid, Result} -> ?assertEqual(ok, Result)
        after 5000 -> ?assert(false)
        end,
        RunningJob ! release,
        ?assertEqual({ok, running}, await_result(Running))
    end.

an_interrupt_cancels_a_queued_edit(_) ->
    fun() ->
        Test = self(),
        Running = submit_async(Test, blocker(Test, running)),
        RunningJob = await_started(running),
        Queued = submit_async(Test, marker(Test, queued)),
        ok = wait_queued(1),
        ?assertEqual(cancelled, beamtalk_workspace_install_job:interrupt(Queued)),
        %% The shell kills the interrupted worker next: the edit never starts.
        exit(Queued, kill),
        ok = wait_queued(0),
        RunningJob ! release,
        ?assertEqual({ok, running}, await_result(Running)),
        ok = refute_started(queued),
        ?assertEqual(none, beamtalk_workspace_install_job:interrupt(Queued))
    end.

%% A new executor does not overlap a job a previous one left running.
a_restarted_executor_waits_for_a_surviving_job(#{exec := Exec}) ->
    fun() ->
        Test = self(),
        Survivor = submit_async(Test, blocker(Test, survivor)),
        SurvivorJob = await_started(survivor),
        ok = gen_server:stop(Exec),
        %% The survivor's submitter lost its queue, but its edit goes on.
        ?assertMatch({raised, #beamtalk_error{kind = load_error}}, await_result(Survivor)),
        {ok, _} = beamtalk_workspace_edit_executor:start_link(),
        Next = submit_async(Test, marker(Test, next)),
        ok = wait_queued(1),
        ok = refute_started(next),
        SurvivorJob ! release,
        ?assertEqual({ok, next}, await_result(Next)),
        ?assertEqual([{finished, survivor}, {started, next}], collect_events())
    end.

with_no_executor_the_edit_runs_as_before(_) ->
    fun() ->
        beamtalk_test_proc:stop_registered(beamtalk_workspace_edit_executor),
        Self = self(),
        {ok, RanIn} = beamtalk_workspace_edit_executor:run(edit([<<"Foo">>]), fun(_) -> self() end),
        %% With the lock server and job supervisor up, the job wrapper runs it.
        ?assertNotEqual(Self, RanIn),
        beamtalk_test_proc:stop_registered(beamtalk_workspace_install_job_sup),
        beamtalk_test_proc:stop_registered(beamtalk_workspace_class_lock),
        %% With nothing running at all, the caller runs it.
        ?assertEqual(
            {ok, Self},
            beamtalk_workspace_edit_executor:run(edit([<<"Foo">>]), fun(_) -> self() end)
        )
    end.

%%% Helpers

%% Submit an edit from a fresh process: `{result, Pid, Outcome}` goes to `Test`
%% with the `run/2` answer, or `{raised, Reason}` for what it raised.
submit_async(Test, Fun) ->
    spawn(fun() ->
        Outcome =
            try
                beamtalk_workspace_edit_executor:run(#{keys => [<<"Foo">>]}, fun(_) -> Fun() end)
            catch
                _:Reason -> {raised, Reason}
            end,
        Test ! {result, self(), Outcome}
    end).

await_result(Pid) ->
    receive
        {result, Pid, Outcome} -> Outcome
    after 10000 -> error({no_result, Pid})
    end.

%% An edit body that announces its job, waits to be released, and says so.
blocker(Test, Tag) ->
    fun() ->
        Test ! {started, Tag, self()},
        receive
            release -> ok
        end,
        Test ! {finished, Tag},
        Tag
    end.

%% An edit body that only announces itself.
marker(Test, Tag) ->
    fun() ->
        Test ! {started, Tag, self()},
        Tag
    end.

%% The job pid of the edit `Tag`, once it has started.
await_started(Tag) ->
    receive
        {started, Tag, Job} -> Job
    after 5000 -> error({not_started, Tag})
    end.

wait_queued(N) ->
    wait_queued(N, 500).

wait_queued(N, 0) ->
    error({queue_length, N, beamtalk_workspace_edit_executor:queued()});
wait_queued(N, Tries) ->
    case length(beamtalk_workspace_edit_executor:queued()) of
        N ->
            ok;
        _ ->
            %% sleep: polling the executor's queue for the submitters to arrive.
            timer:sleep(10),
            wait_queued(N, Tries - 1)
    end.

%% The `started`/`finished` events left in the mailbox, in order.
collect_events() ->
    receive
        {started, Tag, _} -> [{started, Tag} | collect_events()];
        {finished, Tag} -> [{finished, Tag} | collect_events()]
    after 100 -> []
    end.

message_text(#beamtalk_error{message = {beamtalk_string, Text}}) -> Text;
message_text(#beamtalk_error{message = Text}) -> Text.

refute_started(Tag) ->
    receive
        {started, Tag, _} -> error({ran, Tag})
    after 200 -> ok
    end.
