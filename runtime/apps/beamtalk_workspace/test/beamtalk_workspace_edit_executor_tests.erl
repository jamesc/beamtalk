%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_edit_executor_tests).

%%% **DDD Context:** Workspace Context

-moduledoc """
BT-5952 (ADR 0157, stage A2): the edit executor. One writer, first come first
served, each edit in an install job; submitters are monitored; `no_wait` and
`{deadline, Ms}` refuse instead of waiting; a nested edit runs inline; a class
process takes the slot and runs its edit itself (BT-5942); with no executor the
edit runs as before. BT-5957: the executor is the only exclusion (the class lock
is gone), so installs and source writes go only through the chokepoints that
run as an edit.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

executor_test_() ->
    {foreach, fun start/0, fun stop/1, [
        fun key_normalises_atoms_binaries_and_strings/1,
        fun an_edit_runs_in_an_install_job/1,
        fun keys_are_normalised_and_wait_defaults_to_infinity/1,
        fun edits_run_one_at_a_time_in_submission_order/1,
        fun a_raise_comes_back_unchanged/1,
        fun a_killed_job_is_reported_and_the_queue_goes_on/1,
        fun a_killed_wrapper_is_reported_when_its_job_has_ended/1,
        fun a_killed_wrappers_edit_is_finished_once_there_is_room/1,
        fun a_dead_submitters_unstarted_edit_is_dropped/1,
        fun a_dead_submitters_started_edit_finishes/1,
        fun no_wait_is_refused_while_busy_and_runs_when_idle/1,
        fun a_deadline_removes_the_edit_from_the_queue/1,
        fun a_nested_edit_runs_inline/1,
        fun a_constructors_edit_starts_while_the_outer_edit_waits/1,
        fun a_constructors_edit_queues_once_the_outer_edit_is_over/1,
        fun a_constructors_edit_is_recovered/1,
        fun a_constructors_killed_wrapper_is_answered_for_at_once/1,
        fun an_interrupt_of_the_outer_edit_reaches_the_constructors_edit/1,
        fun a_constructors_edit_leaves_the_outer_callers_next_edit_alone/1,
        fun an_edit_from_constructors_that_call_each_other_is_nobodys/1,
        fun a_restarted_executor_starts_a_constructors_edit/1,
        fun a_class_process_takes_the_slot_and_refuses_its_own_class/1,
        fun a_class_process_excludes_other_edits_while_it_runs/1,
        fun a_class_process_releases_the_slot_when_its_edit_raises/1,
        fun a_class_process_releases_the_slot_when_it_dies/1,
        fun a_class_process_nested_edit_runs_inline/1,
        fun a_class_process_deadline_is_refused_while_the_executor_is_busy/1,
        fun a_class_process_defaults_to_a_deadline/1,
        fun an_interrupt_cancels_a_queued_edit/1,
        fun a_recovery_that_is_always_killed_is_given_up/1,
        fun a_restarted_executor_waits_for_a_surviving_job/1,
        fun a_restarted_executor_recovers_what_a_dead_job_left/1,
        fun a_restarted_executor_waits_for_a_recovery/1,
        fun while_the_executor_restarts_an_edit_is_refused/1,
        fun with_no_executor_the_edit_runs_as_before/1
    ]}.

start() ->
    stop(ok),
    {ok, Sup} = beamtalk_workspace_install_job_sup:start_link(),
    {ok, Exec} = beamtalk_workspace_edit_executor:start_link(),
    #{sup => Sup, exec => Exec}.

stop(_) ->
    application:unset_env(beamtalk_workspace, install_job_deadline_ms),
    beamtalk_test_proc:stop_registered(beamtalk_workspace_edit_executor),
    beamtalk_test_proc:stop_registered(beamtalk_workspace_install_job_sup).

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
        {ok, {Pid, InJob}} = beamtalk_workspace_edit_executor:run(
            #{keys => ["Foo", 'Bar', <<"Foo">>]},
            fun() -> {self(), beamtalk_workspace_install_job:in_job()} end
        ),
        ?assertNotEqual(Caller, Pid),
        ?assert(InJob)
    end.

%% What the edit's context held, seen from outside now that the body is not
%% handed it: keys are normalised and de-duplicated (the refusal names the first,
%% in order), and `wait` is `infinity` unless set (an edit queues behind a busy
%% executor instead of being refused).
keys_are_normalised_and_wait_defaults_to_infinity(_) ->
    fun() ->
        Test = self(),
        Running = submit_async(Test, blocker(Test, running)),
        RunningJob = await_started(running),
        {error, Error} = beamtalk_workspace_edit_executor:run(
            #{keys => ["Foo", 'Bar', <<"Foo">>], wait => no_wait}, marker(Test, refused)
        ),
        ?assertNotEqual(nomatch, string:find(message_text(Error), "Bar")),
        ?assertEqual(nomatch, string:find(message_text(Error), "Foo")),
        Waiting = submit_async(Test, marker(Test, queued)),
        ok = wait_queued(1),
        RunningJob ! release,
        ?assertEqual({ok, running}, await_result(Running)),
        ?assertEqual({ok, queued}, await_result(Waiting))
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
            beamtalk_workspace_edit_executor:run(edit([<<"Foo">>]), fun() -> erlang:error(boom) end)
        ),
        %% The executor is free again.
        ?assertEqual(
            {ok, ok}, beamtalk_workspace_edit_executor:run(edit([<<"Foo">>]), fun() -> ok end)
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

%% BT-6965: the job outlives its wrapper, so the queue still waits for it, and then
%% the submitter is told. Nothing answered it before.
a_killed_wrapper_is_reported_when_its_job_has_ended(_) ->
    fun() ->
        Test = self(),
        Doomed = submit_async(Test, blocker(Test, doomed)),
        JobPid = await_started(doomed),
        Next = submit_async(Test, marker(Test, next)),
        ok = wait_queued(1),
        _ = beamtalk_test_proc:kill_and_wait(beamtalk_test_repl:install_wrapper(JobPid)),
        %% The next edit is held back while the job runs.
        ?assertEqual([Next], beamtalk_workspace_edit_executor:queued()),
        JobPid ! release,
        {raised, #beamtalk_error{kind = load_error} = Error} = await_result(Doomed),
        ?assertNotEqual(nomatch, string:find(hint_text(Error), "not known whether")),
        ?assertEqual({ok, next}, await_result(Next)),
        ?assertEqual([{finished, doomed}, {started, next}], collect_events())
    end.

%% On a full node the process that takes the wrapper's place cannot be started at once.
a_killed_wrappers_edit_is_finished_once_there_is_room(_) ->
    fun() ->
        Test = self(),
        Refusals = counters:new(1, []),
        ok = meck:new(beamtalk_workspace_install_job, [passthrough, no_link]),
        try
            ok = meck:expect(beamtalk_workspace_install_job, start_recovery, fun(Job, Reason) ->
                ok = counters:add(Refusals, 1, 1),
                case counters:get(Refusals, 1) of
                    N when N =< 2 -> erlang:error(system_limit);
                    _ -> meck:passthrough([Job, Reason])
                end
            end),
            Doomed = submit_async(Test, blocker(Test, doomed)),
            JobPid = await_started(doomed),
            Next = submit_async(Test, marker(Test, next)),
            ok = wait_queued(1),
            _ = beamtalk_test_proc:kill_and_wait(beamtalk_test_repl:install_wrapper(JobPid)),
            JobPid ! release,
            ?assertMatch({raised, #beamtalk_error{kind = load_error}}, await_result(Doomed)),
            ?assertEqual({ok, next}, await_result(Next)),
            ?assertEqual(3, counters:get(Refusals, 1))
        after
            meck:unload(beamtalk_workspace_install_job)
        end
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
            beamtalk_workspace_edit_executor:run(edit([<<"Foo">>]), fun() -> again end)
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
        ?assertEqual({ok, idle}, beamtalk_workspace_edit_executor:run(NoWait, fun() -> idle end)),
        Running = submit_async(Test, blocker(Test, running)),
        RunningJob = await_started(running),
        {error, Error} = beamtalk_workspace_edit_executor:run(NoWait, fun() ->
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
                #{keys => [<<"Foo">>], wait => {deadline, 5000}}, fun() -> fine end
            )
        )
    end.

a_nested_edit_runs_inline(_) ->
    fun() ->
        {ok, {Outer, Inner}} = beamtalk_workspace_edit_executor:run(edit([<<"Foo">>]), fun() ->
            {ok, InnerPid} = beamtalk_workspace_edit_executor:run(
                edit([<<"Bar">>]), fun() -> self() end
            ),
            {self(), InnerPid}
        end),
        ?assertEqual(Outer, Inner)
    end.

%% BT-6714: an edit made by a constructor, which runs in the class's constructor owner, while an
%% outer edit waits for that constructor. It cannot wait for the queue; it has its own job, and
%% the queue goes on when both are over, whichever ends first.
a_constructors_edit_starts_while_the_outer_edit_waits(_) ->
    fun() ->
        Test = self(),
        Outer = submit_async(Test, blocker(Test, outer)),
        OuterJob = await_started(outer),
        Next = submit_async(Test, marker(Test, next)),
        ok = wait_queued(1),
        Inner = submit_from_constructor(Test, OuterJob, blocker(Test, inner)),
        InnerJob = await_started(inner),
        %% A constructor that the inner edit waits for in turn.
        Innermost = submit_from_constructor(Test, InnerJob, marker(Test, innermost)),
        ?assertEqual({ok, innermost}, await_result(Innermost)),
        ?assertNotEqual(OuterJob, InnerJob),
        %% The outer edit gives up its wait, as when the constructor's timeout runs out.
        OuterJob ! release,
        ?assertEqual({ok, outer}, await_result(Outer)),
        ?assertEqual([Next], beamtalk_workspace_edit_executor:queued()),
        InnerJob ! release,
        ?assertEqual({ok, inner}, await_result(Inner)),
        ?assertEqual({ok, next}, await_result(Next)),
        ?assertEqual(
            [
                {started, innermost},
                {finished, outer},
                {finished, inner},
                {started, next}
            ],
            collect_events()
        )
    end.

a_constructors_edit_queues_once_the_outer_edit_is_over(_) ->
    fun() ->
        Test = self(),
        Over = submit_async(Test, blocker(Test, over)),
        OverJob = await_started(over),
        %% The constructor still runs, for a caller that is gone.
        Late = submit_from_constructor(
            Test,
            OverJob,
            fun() ->
                receive
                    go -> ok
                end
            end,
            marker(Test, late)
        ),
        OverJob ! release,
        ?assertEqual({ok, over}, await_result(Over)),
        ok = beamtalk_test_wait:dead(OverJob),
        Running = submit_async(Test, blocker(Test, running)),
        RunningJob = await_started(running),
        Late ! go,
        ok = wait_queued(1),
        RunningJob ! release,
        ?assertEqual({ok, running}, await_result(Running)),
        ?assertEqual({ok, late}, await_result(Late)),
        ?assertEqual(
            [{finished, over}, {finished, running}, {started, late}], collect_events()
        )
    end.

a_constructors_edit_is_recovered(_) ->
    fun() ->
        Test = self(),
        Outer = submit_async(Test, blocker(Test, outer)),
        OuterJob = await_started(outer),
        Recovered = fun() ->
            Test ! {recovered, self()},
            ok
        end,
        Inner = submit_from_constructor(Test, OuterJob, installer(Test, Recovered)),
        ok = beamtalk_test_proc:kill_and_wait(await_started(installer)),
        ?awaitMessage({recovered, _}),
        ?assertMatch({raised, #beamtalk_error{kind = load_error}}, await_result(Inner)),
        OuterJob ! release,
        ?assertEqual({ok, outer}, await_result(Outer)),
        ?assertEqual({ok, []}, journal_seen_by_next_edit())
    end.

%% The outer edit waits for this answer, so it cannot come after the outer edit.
a_constructors_killed_wrapper_is_answered_for_at_once(_) ->
    fun() ->
        Test = self(),
        Outer = submit_async(Test, blocker(Test, outer)),
        OuterJob = await_started(outer),
        Recovered = fun() ->
            Test ! {recovered, self()},
            ok
        end,
        Inner = submit_from_constructor(Test, OuterJob, installer(Test, Recovered)),
        InnerJob = await_started(installer),
        ok = beamtalk_test_proc:kill_and_wait(beamtalk_test_repl:install_wrapper(InnerJob)),
        ?assertMatch({raised, #beamtalk_error{kind = load_error}}, await_result(Inner)),
        ok = beamtalk_test_proc:kill_and_wait(InnerJob),
        OuterJob ! release,
        ?assertEqual({ok, outer}, await_result(Outer)),
        ?assertEqual({ok, []}, journal_seen_by_next_edit()),
        ?awaitMessage({recovered, _})
    end.

%% To interrupt the outer edit cancels both edits or neither.
an_interrupt_of_the_outer_edit_reaches_the_constructors_edit(_) ->
    fun() ->
        Test = self(),
        Claim = fun() ->
            receive
                claim -> beamtalk_workspace_install_job:claim_commit()
            end
        end,
        [
            begin
                Outer = submit_async(Test, blocker(Test, outer)),
                OuterJob = await_started(outer),
                Inner = submit_from_constructor(Test, OuterJob, fun() ->
                    Test ! {started, inner, self()},
                    Claim()
                end),
                InnerJob = await_started(inner),
                Expected =
                    case Order of
                        interrupt_first ->
                            ?assertEqual(
                                cancelled, beamtalk_workspace_install_job:interrupt(Outer)
                            ),
                            InnerJob ! claim,
                            {raised, install_interrupted};
                        claim_first ->
                            InnerJob ! claim,
                            {ok, ok}
                    end,
                ?assertEqual(Expected, await_result(Inner)),
                ?assertEqual(
                    Order =:= claim_first,
                    beamtalk_workspace_install_job:interrupt(Outer) =:= committed
                ),
                OuterJob ! release,
                ?assertEqual({ok, outer}, await_result(Outer))
            end
         || Order <- [interrupt_first, claim_first]
        ]
    end.

%% The outer edit is over (its wait for the constructor ran out) and its caller waits for a next
%% edit. The constructor's edit does not claim that one, and is not cancelled with it.
a_constructors_edit_leaves_the_outer_callers_next_edit_alone(_) ->
    fun() ->
        Test = self(),
        Caller = spawn(fun() ->
            submit(Test, blocker(Test, outer)),
            submit(Test, marker(Test, next))
        end),
        OuterJob = await_started(outer),
        Inner = submit_from_constructor(Test, OuterJob, fun() ->
            Claim = blocker(Test, inner),
            inner = Claim(),
            ok = beamtalk_workspace_install_job:claim_commit(),
            Again = blocker(Test, claimed),
            claimed = Again(),
            beamtalk_workspace_install_job:claim_commit()
        end),
        InnerJob = await_started(inner),
        OuterJob ! release,
        ?assertEqual({ok, outer}, await_result(Caller)),
        ok = wait_queued(1),
        InnerJob ! release,
        InnerJob = await_started(claimed),
        ?assertEqual(cancelled, beamtalk_workspace_install_job:interrupt(Caller)),
        %% The next edit is cancelled now; a second claim is not its business either.
        InnerJob ! release,
        ?assertEqual({ok, ok}, await_result(Inner)),
        _ = await_result(Caller)
    end.

%% Two constructor owners that each took a constructor of the other are each other's caller, and
%% neither is in an edit: there is no outer edit to find, and the search for it ends.
an_edit_from_constructors_that_call_each_other_is_nobodys(_) ->
    fun() ->
        Test = self(),
        Owner = fun() ->
            receive
                {caller, Caller, Fun} -> beamtalk_class_session:with_caller(Caller, no_context, Fun)
            end
        end,
        A = spawn_link(Owner),
        B = spawn_link(Owner),
        B !
            {caller, A, fun() ->
                Test ! b_called,
                receive
                    stop -> ok
                end
            end},
        receive
            b_called -> ok
        end,
        A ! {caller, B, fun() -> Test ! {found, beamtalk_workspace_install_job:waiting_edit()} end},
        Found =
            receive
                {found, Answer} -> Answer
            after 2000 ->
                unlink(A),
                exit(A, kill),
                endless
            end,
        B ! stop,
        ?assertEqual(none, Found)
    end.

%% The new executor waits for the outer edit's job, which waits for the constructor.
a_restarted_executor_starts_a_constructors_edit(#{exec := Exec}) ->
    fun() ->
        Test = self(),
        _ = submit_async(Test, blocker(Test, outer)),
        OuterJob = await_started(outer),
        ok = gen_server:stop(Exec),
        {ok, _} = beamtalk_workspace_edit_executor:start_link(),
        Inner = submit_from_constructor(Test, OuterJob, marker(Test, inner)),
        ?assertEqual({ok, inner}, await_result(Inner)),
        OuterJob ! release,
        ?assertEqual({ok, []}, journal_seen_by_next_edit())
    end.

%% BT-5942: a class process cannot wait for a job that calls back into it, so
%% it takes the executor's slot (queuing behind a running edit) and runs the edit
%% in its own process; an edit of its own class is refused at once.
a_class_process_takes_the_slot_and_refuses_its_own_class(_) ->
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
                                edit([<<"Other">>]), fun() -> self() end
                            ),
                            ?assertEqual(self(), RanIn),
                            ?assertBtError(
                                load_error,
                                Name,
                                beamtalk_workspace_edit_executor:run(
                                    edit([Name]), fun() -> ran end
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
        %% It waits its turn, as any edit does; the running edit is not overlapped.
        ok = wait_queued(1),
        ?assertEqual([Pid], beamtalk_workspace_edit_executor:queued()),
        RunningJob ! release,
        receive
            {done, Pid, Result} -> ?assertEqual(ok, Result)
        after 5000 -> ?assert(false)
        end,
        ?assertEqual({ok, running}, await_result(Running))
    end.

%% While a class process runs its edit, no other edit runs: the next one starts
%% only after the class process has finished.
a_class_process_excludes_other_edits_while_it_runs(_) ->
    fun() ->
        Test = self(),
        Class = spawn_class_process('Bt5957SlotClass', Test, fun() ->
            Test ! {started, class_edit, self()},
            receive
                release -> ok
            end,
            Test ! {finished, class_edit},
            class_edit
        end),
        ClassJob = await_started(class_edit),
        ?assertEqual(Class, ClassJob),
        Next = submit_async(Test, marker(Test, next)),
        ok = wait_queued(1),
        ok = refute_started(next),
        ClassJob ! release,
        ?assertEqual({ok, class_edit}, await_result(Class)),
        ?assertEqual({ok, next}, await_result(Next)),
        ?assertEqual([{finished, class_edit}, {started, next}], collect_events())
    end.

a_class_process_releases_the_slot_when_its_edit_raises(_) ->
    fun() ->
        Test = self(),
        Class = spawn_class_process('Bt5957RaiseClass', Test, fun() -> erlang:error(boom) end),
        ?assertEqual({raised, boom}, await_result(Class)),
        ?assertEqual(
            {ok, free}, beamtalk_workspace_edit_executor:run(edit([<<"Foo">>]), fun() -> free end)
        )
    end.

%% A class process killed inside its edit frees the slot, so a queued edit runs.
a_class_process_releases_the_slot_when_it_dies(_) ->
    fun() ->
        Test = self(),
        Class = spawn_class_process('Bt5957DieClass', Test, fun() ->
            Test ! {started, class_edit, self()},
            receive
                never -> ok
            end
        end),
        _ = await_started(class_edit),
        Next = submit_async(Test, marker(Test, next)),
        ok = wait_queued(1),
        exit(Class, kill),
        ?assertEqual({ok, next}, await_result(Next))
    end.

%% A nested edit of a class process, inside its slot, runs inline.
a_class_process_nested_edit_runs_inline(_) ->
    fun() ->
        Test = self(),
        Class = spawn_class_process('Bt5957NestedClass', Test, fun() ->
            {ok, Inner} = beamtalk_workspace_edit_executor:run(
                edit([<<"Bar">>]), fun() -> self() end
            ),
            {self(), Inner}
        end),
        {ok, {Outer, Inner}} = await_result(Class),
        ?assertEqual(Outer, Inner)
    end.

%% A class process with a deadline is refused, nothing run, when the executor
%% stays busy past it.
a_class_process_deadline_is_refused_while_the_executor_is_busy(_) ->
    fun() ->
        Test = self(),
        Running = submit_async(Test, blocker(Test, running)),
        RunningJob = await_started(running),
        Class = spawn_class_process(
            'Bt5957DeadlineClass',
            Test,
            #{keys => [<<"Foo">>], wait => {deadline, 100}},
            marker(Test, expired_class_edit)
        ),
        ?assertMatch({error, #beamtalk_error{kind = load_error}}, await_result(Class)),
        ?assertEqual([], beamtalk_workspace_edit_executor:queued()),
        RunningJob ! release,
        ?assertEqual({ok, running}, await_result(Running)),
        ok = refute_started(expired_class_edit)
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

%% The wrapper, the executor and the job all die: the new executor has the job's journal
%% entry recovered before the next edit.
a_restarted_executor_recovers_what_a_dead_job_left(#{exec := Exec}) ->
    fun() ->
        Test = self(),
        Recovered = fun() ->
            Test ! {recovered, self()},
            ok
        end,
        _ = submit_async(Test, installer(Test, Recovered)),
        JobPid = await_started(installer),
        ok = gen_server:stop(Exec),
        ok = beamtalk_test_proc:kill_and_wait(beamtalk_test_repl:install_wrapper(JobPid)),
        ok = beamtalk_test_proc:kill_and_wait(JobPid),
        {ok, _} = beamtalk_workspace_edit_executor:start_link(),
        ?assertEqual({ok, []}, journal_seen_by_next_edit()),
        ?awaitMessage({recovered, _})
    end.

%% The wrapper of a job that died recovers it while the executor is replaced.
a_restarted_executor_waits_for_a_recovery(#{exec := Exec}) ->
    fun() ->
        Test = self(),
        Recovering = fun() ->
            Test ! {recovering, self()},
            receive
                release -> ok
            end
        end,
        _ = submit_async(Test, installer(Test, Recovering)),
        ok = beamtalk_test_proc:kill_and_wait(await_started(installer)),
        ?awaitMessage({recovering, Wrapper}),
        ok = gen_server:stop(Exec),
        {ok, _} = beamtalk_workspace_edit_executor:start_link(),
        Next = submit_async(Test, marker(Test, next)),
        ok = wait_queued(1),
        ok = refute_started(next),
        Wrapper ! release,
        ?assertEqual({ok, next}, await_result(Next)),
        %% Recovered once.
        receive
            {recovering, Other} -> error({recovered_again, Other})
        after 0 -> ok
        end
    end.

a_recovery_that_is_always_killed_is_given_up(_) ->
    fun() ->
        Test = self(),
        Killed = counters:new(1, []),
        Doomed = submit_async(
            Test,
            installer(Test, fun() ->
                ok = counters:add(Killed, 1, 1),
                exit(self(), kill)
            end)
        ),
        ok = beamtalk_test_proc:kill_and_wait(await_started(installer)),
        {raised, #beamtalk_error{kind = load_error} = Error} = await_result(Doomed),
        ?assertNotEqual(nomatch, string:find(hint_text(Error), "not known whether")),
        ?assertEqual({ok, []}, journal_seen_by_next_edit()),
        %% The wrapper and three processes in its place.
        ?assertEqual(4, counters:get(Killed, 1))
    end.

%% With the job supervisor up but the executor gone (it crashed, its supervisor
%% has not restarted it), nothing runs unqueued: the edit is refused, and nothing
%% ran.
while_the_executor_restarts_an_edit_is_refused(_) ->
    fun() ->
        beamtalk_test_proc:stop_registered(beamtalk_workspace_edit_executor),
        Test = self(),
        ?assertMatch(
            {error, #beamtalk_error{kind = load_error}},
            beamtalk_workspace_edit_executor:run(edit([<<"Foo">>]), fun() ->
                Test ! ran,
                ran
            end)
        ),
        receive
            ran -> error(ran_unqueued)
        after 0 -> ok
        end
    end.

with_no_executor_the_edit_runs_as_before(_) ->
    fun() ->
        beamtalk_test_proc:stop_registered(beamtalk_workspace_edit_executor),
        Self = self(),
        beamtalk_test_proc:stop_registered(beamtalk_workspace_install_job_sup),
        %% With nothing running at all, the caller runs it.
        ?assertEqual(
            {ok, Self},
            beamtalk_workspace_edit_executor:run(edit([<<"Foo">>]), fun() -> self() end)
        )
    end.

%% BT-5724 (moved from the class lock's tests, BT-5957): a class's module is
%% installed, and its stored source written, only through the two chokepoints
%% that run as an edit of the executor
%% (`beamtalk_repl_loader_support:load_binary_scoped/4` and
%% `store_class_source/2`). A loader that called `code:load_binary/3` or
%% `beamtalk_workspace_meta:set_class_source/2` itself would bypass the single
%% writer.
install_goes_through_the_edit_chokepoints_test() ->
    Src = filename:join(code:lib_dir(beamtalk_workspace), "src"),
    Files = filelib:wildcard(filename:join(Src, "*.erl")),
    ?assert(length(Files) > 50),
    SourceWriters = [
        {filename:basename(F), N}
     || F <- Files,
        not lists:member(filename:basename(F), [
            "beamtalk_repl_loader_support.erl", "beamtalk_workspace_meta.erl"
        ]),
        {N, Line} <- code_lines(F),
        binary:match(Line, <<"beamtalk_workspace_meta:set_class_source(">>) =/= nomatch
    ],
    ?assertEqual([], SourceWriters),
    Loaders = [
        {filename:basename(F), N}
     || F <- filelib:wildcard(filename:join(Src, "beamtalk_repl_loader*.erl")),
        filename:basename(F) =/= "beamtalk_repl_loader_support.erl",
        {N, Line} <- code_lines(F),
        binary:match(Line, <<"code:load_binary(">>) =/= nomatch
    ],
    ?assertEqual([], Loaders).

%% `{LineNumber, Line}` for every line of `File` that is not a comment.
code_lines(File) ->
    {ok, Bin} = file:read_file(File),
    Lines = binary:split(Bin, <<"\n">>, [global]),
    [
        {N, L}
     || {N, L} <- lists:zip(lists:seq(1, length(Lines)), Lines),
        not is_comment(string:trim(L, leading))
    ].

is_comment(<<"%", _/binary>>) -> true;
is_comment(_) -> false.

%% ADR 0157 "Re-entrant edits", case 2: a running edit that calls the class
%% process waiting for the slot cannot be answered, so a class process that sets
%% no `wait` is refused at its default deadline instead of waiting for good.
a_class_process_defaults_to_a_deadline(_) ->
    fun() ->
        application:set_env(beamtalk_workspace, class_process_edit_deadline_ms, 150),
        try
            Test = self(),
            Running = submit_async(Test, blocker(Test, running)),
            RunningJob = await_started(running),
            Class = spawn_class_process(
                'Bt5957DefaultDeadlineClass',
                Test,
                #{keys => [<<"Foo">>]},
                marker(Test, expired_default)
            ),
            ?assertMatch({error, #beamtalk_error{kind = load_error}}, await_result(Class)),
            ?assertEqual([], beamtalk_workspace_edit_executor:queued()),
            RunningJob ! release,
            ?assertEqual({ok, running}, await_result(Running)),
            ok = refute_started(expired_default)
        after
            application:unset_env(beamtalk_workspace, class_process_edit_deadline_ms)
        end
    end.

%%% Helpers

%% A process that is a class process (registered as `Name`'s) and runs `Fun` as
%% an edit; `{result, Pid, Outcome}` goes to `Test` like `submit_async/2`.
spawn_class_process(Name, Test, Fun) ->
    spawn_class_process(Name, Test, #{keys => [<<"Foo">>]}, Fun).

spawn_class_process(Name, Test, Edit, Fun) ->
    spawn(fun() ->
        beamtalk_class_registry:record_class_pid(self(), Name),
        Outcome =
            try
                beamtalk_workspace_edit_executor:run(Edit, fun() -> Fun() end)
            catch
                _:Reason -> {raised, Reason}
            end,
        Test ! {result, self(), Outcome}
    end).

%% Submit an edit from a fresh process: `{result, Pid, Outcome}` goes to `Test`
%% with the `run/2` answer, or `{raised, Reason}` for what it raised.
submit_async(Test, Fun) ->
    spawn(fun() -> submit(Test, Fun) end).

%% The same from a process that runs a constructor for the edit's job `OuterJob`, as a
%% constructor owner does.
submit_from_constructor(Test, OuterJob, Fun) ->
    submit_from_constructor(Test, OuterJob, fun() -> ok end, Fun).

%% `Before` is what the constructor does first.
submit_from_constructor(Test, OuterJob, Before, Fun) ->
    spawn(fun() ->
        beamtalk_class_session:with_caller(OuterJob, no_context, fun() ->
            Before(),
            submit(Test, Fun)
        end)
    end).

submit(Test, Fun) ->
    Outcome =
        try
            beamtalk_workspace_edit_executor:run(#{keys => [<<"Foo">>]}, fun() -> Fun() end)
        catch
            _:Reason -> {raised, Reason}
        end,
    Test ! {result, self(), Outcome}.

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

%% An edit body that has stored an install and waits. Its recovery runs `Recover`, as the
%% step that is left: the ChangeLog entry.
installer(Test, Recover) ->
    fun() ->
        Step = #{
            module => lists,
            classes => [],
            md5 => lists:module_info(md5),
            sources => [],
            log => #{emit => Recover, class => <<"Foo">>, kind => 'class-def'}
        },
        Id = beamtalk_workspace_install_journal:open(Step),
        ok = beamtalk_workspace_install_journal:mark(Id, stored),
        (blocker(Test, installer))()
    end.

journal_seen_by_next_edit() ->
    beamtalk_workspace_edit_executor:run(
        edit([<<"Foo">>]), fun beamtalk_workspace_install_journal:entries/0
    ).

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
    %% sleep: proves the refused edit never started
    receive
        {started, Tag, _} -> error({ran, Tag})
    after 200 -> ok
    end.

hint_text(#beamtalk_error{hint = {beamtalk_string, Text}}) -> Text;
hint_text(#beamtalk_error{hint = Text}) -> Text.
