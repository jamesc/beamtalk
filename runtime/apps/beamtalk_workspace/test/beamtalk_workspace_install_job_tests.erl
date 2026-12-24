%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_install_job_tests).

%%% **DDD Context:** Workspace Context

-moduledoc """
BT-5923 (ADR 0157, stage A1a): the install job. What the job boundary
guarantees, apart from the loader: it outlives its caller, is the edit the
executor's single writer runs (BT-5957: the class lock is gone), gets only the
caller's group leader (its ChangeLog warnings come back with the reply), raises
what it raised, and ends at its own memory bound and deadline.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

job_test_() ->
    {foreach, fun start/0, fun stop/1, [
        fun runs_in_a_supervised_job_that_holds_the_executor_slot/1,
        fun a_killed_caller_does_not_stop_the_job/1,
        fun a_raise_comes_back_unchanged/1,
        fun only_the_group_leader_reaches_the_job/1,
        fun changelog_warnings_are_dropped_when_the_caller_is_not_collecting/1,
        fun changelog_warnings_come_back/1,
        fun a_nested_edit_runs_inline/1,
        fun the_memory_bound_ends_the_job/1,
        fun the_deadline_ends_the_job/1,
        fun a_job_that_dies_at_once_is_reported_with_its_reason/1,
        fun a_job_nobody_watches_does_not_run/1,
        fun no_job_supervisor_runs_inline/1,
        fun no_job_supervisor_still_unlinks_the_job/1,
        fun interrupt_after_the_claim_reports_committed/1,
        fun interrupt_before_the_claim_cancels_the_job/1,
        fun interrupt_without_a_job_is_none/1,
        fun interrupt_while_the_job_is_starting_cancels_it/1,
        fun the_row_outlives_the_reply_until_the_job_ends/1
    ]}.

start() ->
    beamtalk_test_proc:stop_registered(beamtalk_workspace_install_job_sup),
    beamtalk_test_proc:stop_registered(beamtalk_workspace_edit_executor),
    {ok, Sup} = beamtalk_workspace_install_job_sup:start_link(),
    {ok, Exec} = beamtalk_workspace_edit_executor:start_link(),
    #{sup => Sup, exec => Exec}.

stop(_) ->
    application:unset_env(beamtalk_workspace, install_job_max_heap_mb),
    application:unset_env(beamtalk_workspace, install_job_deadline_ms),
    beamtalk_test_proc:stop_registered(beamtalk_workspace_edit_executor),
    beamtalk_test_proc:stop_registered(beamtalk_workspace_install_job_sup).

runs_in_a_supervised_job_that_holds_the_executor_slot(_) ->
    fun() ->
        Caller = self(),
        {ok, {JobPid, Queued, Children, Other}} =
            beamtalk_workspace_edit_executor:run(#{keys => [<<"Foo">>]}, fun() ->
                %% The slot is this edit's: another one waits behind it.
                Other = spawn(fun() ->
                    beamtalk_workspace_edit_executor:run(#{keys => [<<"Foo">>]}, fun() -> ok end)
                end),
                ok = wait_queued(Other),
                {
                    self(),
                    beamtalk_workspace_edit_executor:queued() =:= [Other],
                    [
                        P
                     || {_, P, _, _} <- supervisor:which_children(
                            beamtalk_workspace_install_job_sup
                        )
                    ],
                    Other
                }
            end),
        ?assertNotEqual(Caller, JobPid),
        ?assert(Queued),
        ?assert(lists:member(JobPid, Children)),
        %% The job is gone and the slot with it. The executor frees the slot when
        %% the job's wrapper process ends, which is after the job's reply, so the
        %% waiter leaves the queue asynchronously: wait for it, then assert.
        ok = wait_dequeued(Other),
        ?assertEqual([], beamtalk_workspace_edit_executor:queued()),
        ?assertEqual(
            {ok, ok}, beamtalk_workspace_edit_executor:run(#{keys => [<<"Foo">>]}, fun() -> ok end)
        )
    end.

a_killed_caller_does_not_stop_the_job(_) ->
    fun() ->
        Test = self(),
        Caller = spawn(fun() ->
            beamtalk_workspace_edit_executor:run(#{keys => [<<"Foo">>]}, fun() ->
                Test ! {in_job, self()},
                receive
                    finish -> ok
                end,
                %% The work after the kill: the part a killed caller used to lose.
                Test ! {finished, self()}
            end)
        end),
        Job =
            receive
                {in_job, J} -> J
            after 5000 -> error(job_did_not_start)
            end,
        exit(Caller, kill),
        ?assert(is_process_alive(Job)),
        %% The job still holds the executor's slot: another edit waits for it.
        Other = spawn(fun() ->
            Test !
                {other,
                    beamtalk_workspace_edit_executor:run(#{keys => [<<"Foo">>]}, fun() -> done end)}
        end),
        ok = wait_queued(Other),
        Job ! finish,
        receive
            {finished, Job} -> ok
        after 5000 -> error(job_did_not_finish)
        end,
        receive
            {other, {ok, done}} -> ok
        after 5000 -> error(next_edit_did_not_run)
        end
    end.

a_raise_comes_back_unchanged(_) ->
    fun() ->
        ?assertError(
            {raised_in_job, <<"K">>},
            run_edit(fun() ->
                erlang:error({raised_in_job, <<"K">>})
            end)
        ),
        ?assertThrow(
            thrown,
            run_edit(fun() -> throw(thrown) end)
        ),
        ?assertEqual([], beamtalk_workspace_edit_executor:queued())
    end.

%% White-box: plants the process-dictionary keys an install used to read from its
%% caller (author stamp and kind, session metadata and id, propagated author) to
%% pin that none reaches the job (ADR 0157: the author is an argument the edit's
%% body closes over); only the group leader does.
only_the_group_leader_reaches_the_job(_) ->
    fun() ->
        Keys = [
            '$beamtalk_author',
            '$beamtalk_author_kind',
            beamtalk_session_meta,
            beamtalk_session_id,
            '$beamtalk_propagated_author'
        ],
        Stamped = [{K, {stamp, K}} || K <- Keys],
        [erlang:put(K, V) || {K, V} <- Stamped],
        GroupLeader = spawn(fun() ->
            receive
                stop -> ok
            end
        end),
        erlang:group_leader(GroupLeader, self()),
        try
            Seen = run_edit(fun() ->
                {[{K, erlang:get(K)} || K <- Keys], erlang:group_leader()}
            end),
            ?assertEqual({[{K, undefined} || K <- Keys], GroupLeader}, Seen)
        after
            GroupLeader ! stop,
            [erlang:erase(K) || K <- Keys]
        end
    end.

%% A caller that is not collecting gets no warnings queued: the job's own
%% collector is not the caller's marker.
changelog_warnings_are_dropped_when_the_caller_is_not_collecting(_) ->
    fun() ->
        run_edit(fun() ->
            ok = beamtalk_refactor_support:note_changelog_result({warning, <<"one">>})
        end),
        ?assertEqual([], beamtalk_refactor_support:take_changelog_warnings())
    end.

changelog_warnings_come_back(_) ->
    fun() ->
        %% The caller collects warnings (an eval worker); the install queues them
        %% where it runs, and they reach the caller's queue, oldest last as kept.
        {Result, Warnings} = beamtalk_refactor_support:collect_changelog_warnings(fun() ->
            run_edit(fun() ->
                ok = beamtalk_refactor_support:note_changelog_result({warning, <<"one">>}),
                ok = beamtalk_refactor_support:note_changelog_result({warning, <<"two">>}),
                result
            end)
        end),
        ?assertEqual(result, Result),
        ?assertEqual([<<"one">>, <<"two">>], Warnings)
    end.

a_nested_edit_runs_inline(_) ->
    fun() ->
        run_edit(fun() ->
            Job = self(),
            ?assert(beamtalk_workspace_install_job:in_job()),
            ?assertEqual(Job, run_edit(fun() -> self() end))
        end)
    end.

the_memory_bound_ends_the_job(_) ->
    fun() ->
        application:set_env(beamtalk_workspace, install_job_max_heap_mb, 1),
        Error = try_error(fun() ->
            beamtalk_workspace_edit_executor:run(#{keys => ['Foo']}, fun() ->
                %% Grow the heap past 1 MB, keeping every term live.
                lists:foldl(fun(I, Acc) -> [{I, Acc} | Acc] end, [], lists:seq(1, 3000000))
            end)
        end),
        ?assertMatch(#beamtalk_error{kind = load_error}, Error),
        ?assertNotEqual(nomatch, string:find(message_text(Error), "memory")),
        %% BT-6764: it names the class and the limit, and says how to raise it.
        ?assertNotEqual(nomatch, string:find(message_text(Error), "The edit of Foo ")),
        ?assertNotEqual(nomatch, string:find(message_text(Error), "1 MB")),
        ?assertNotEqual(
            nomatch,
            string:find(hint_text(Error), "par: #install_job_max_heap_mb val: 2")
        ),
        %% The slot is free again.
        ?assertEqual([], beamtalk_workspace_edit_executor:queued()),
        ?assertEqual(
            {ok, ok}, beamtalk_workspace_edit_executor:run(#{keys => [<<"Foo">>]}, fun() -> ok end)
        )
    end.

%% Its wrapper is held between the job's start and the monitor on it (BT-7086). The job must
%% not run yet: a monitor on a dead process says `noproc`, not what it died of.
a_job_that_dies_at_once_is_reported_with_its_reason(_) ->
    fun() ->
        beamtalk_test_proc:stop_registered(beamtalk_workspace_install_job_sup),
        Sup = holding_supervisor(fun(Wrapper) -> true = erlang:resume_process(Wrapper) end),
        Job = beamtalk_workspace_install_job:new_job([<<"Foo">>], fun() -> exit(self(), kill) end),
        {Wrapper, Mon} = beamtalk_workspace_install_job:start_wrapper(Job),
        Error = try_error(fun() ->
            beamtalk_workspace_install_job:await(Job, Mon, Wrapper)
        end),
        ?assertMatch(<<"The edit of Foo was killed, most likely", _/binary>>, message_text(Error)),
        beamtalk_test_proc:kill_and_wait(Sup)
    end.

%% The wrapper is killed in that same moment: nothing would see how the job ends.
a_job_nobody_watches_does_not_run(_) ->
    fun() ->
        beamtalk_test_proc:stop_registered(beamtalk_workspace_install_job_sup),
        Test = self(),
        Sup = holding_supervisor(fun(Wrapper) -> exit(Wrapper, kill) end),
        Job = beamtalk_workspace_install_job:new_job([], fun() -> Test ! ran end),
        {Wrapper, Mon} = beamtalk_workspace_install_job:start_wrapper(Job),
        JobPid =
            receive
                {held, Held} -> Held
            after 4000 -> error(no_job)
            end,
        ?awaitMessage({'DOWN', Mon, process, Wrapper, killed}),
        beamtalk_test_wait:dead(JobPid),
        ?assertEqual({messages, []}, process_info(self(), messages)),
        beamtalk_test_proc:kill_and_wait(Sup)
    end.

the_deadline_ends_the_job(_) ->
    fun() ->
        application:set_env(beamtalk_workspace, install_job_deadline_ms, 200),
        Error = try_error(fun() ->
            run_edit(fun() ->
                %% sleep: the job outlasts its deadline; the watchdog ends it.
                timer:sleep(30000)
            end)
        end),
        ?assertMatch(#beamtalk_error{kind = load_error}, Error),
        ?assertNotEqual(nomatch, string:find(message_text(Error), "200 ms")),
        ?assertEqual(
            {ok, ok}, beamtalk_workspace_edit_executor:run(#{keys => [<<"Foo">>]}, fun() -> ok end)
        )
    end.

no_job_supervisor_runs_inline(_) ->
    fun() ->
        beamtalk_test_proc:stop_registered(beamtalk_workspace_edit_executor),
        beamtalk_test_proc:stop_registered(beamtalk_workspace_install_job_sup),
        Self = self(),
        ?assertEqual(Self, run_edit(fun() -> self() end))
    end.

no_job_supervisor_still_unlinks_the_job(_) ->
    fun() ->
        %% The executor still queues, so the wrapper starts the job with the
        %% supervisor down: unsupervised, and still out of the caller's reach.
        beamtalk_test_proc:stop_registered(beamtalk_workspace_install_job_sup),
        Test = self(),
        Caller = spawn(fun() ->
            beamtalk_workspace_edit_executor:run(#{keys => [<<"Foo">>]}, fun() ->
                Test ! {in_job, self()},
                receive
                    finish -> Test ! finished
                end
            end)
        end),
        Job =
            receive
                {in_job, J} -> J
            after 5000 -> error(job_did_not_start)
            end,
        exit(Caller, kill),
        ?assert(is_process_alive(Job)),
        Job ! finish,
        receive
            finished -> ok
        after 5000 -> error(job_did_not_finish)
        end
    end.

%%% Helpers

%% One edit as production runs it: through the executor (the install job is its
%% only entry), answering the edit's result and raising what it raised.
run_edit(Fun) ->
    {ok, Result} = beamtalk_workspace_edit_executor:run(#{keys => []}, Fun),
    Result.

%% The job's wrapper drops the commit row after it has replied to the caller
%% (BT-6838). The executor starts the next edit only once that wrapper has
%% ended, so an edit that has run means the row is gone.
await_edit_over() ->
    run_edit(fun() -> ok end).

%% In the place of the job supervisor: starts one job, holds its wrapper, and gives it to
%% `Then` once the job has ended or waits.
holding_supervisor(Then) ->
    Test = self(),
    Sup = spawn(fun() ->
        true = register(beamtalk_workspace_install_job_sup, self()),
        Test ! {registered, self()},
        receive
            {'$gen_call', {Wrapper, _} = From, {start_child, [Job]}} ->
                true = erlang:suspend_process(Wrapper),
                {ok, JobPid} = beamtalk_workspace_install_job:start_link(Job),
                true = unlink(JobPid),
                beamtalk_test_wait:until(fun() ->
                    lists:member(process_info(JobPid, status), [undefined, {status, waiting}])
                end),
                gen:reply(From, {ok, JobPid}),
                Test ! {held, JobPid},
                Then(Wrapper)
        end,
        receive
            stop -> ok
        end
    end),
    receive
        {registered, Sup} -> Sup
    after 4000 -> error(not_registered)
    end.

message_text(#beamtalk_error{message = {beamtalk_string, Text}}) -> Text;
message_text(#beamtalk_error{message = Text}) -> Text.

hint_text(#beamtalk_error{hint = {beamtalk_string, Text}}) -> Text;
hint_text(#beamtalk_error{hint = Text}) -> Text.

try_error(Fun) ->
    try
        Fun(),
        no_error
    catch
        error:Error -> Error
    end.

%% Poll until `Waiter`'s edit is queued behind the running one.
wait_queued(Waiter) ->
    wait_queued(Waiter, 500).

wait_queued(Waiter, 0) ->
    error({not_queued, Waiter});
wait_queued(Waiter, N) ->
    case lists:member(Waiter, beamtalk_workspace_edit_executor:queued()) of
        true ->
            ok;
        false ->
            %% sleep: polling for the other edit to queue behind the running one.
            timer:sleep(10),
            wait_queued(Waiter, N - 1)
    end.

%% Poll until `Waiter` has left the queue (the executor started its edit).
wait_dequeued(Waiter) ->
    wait_dequeued(Waiter, 500).

wait_dequeued(Waiter, 0) ->
    error({still_queued, Waiter});
wait_dequeued(Waiter, N) ->
    case lists:member(Waiter, beamtalk_workspace_edit_executor:queued()) of
        false ->
            ok;
        true ->
            %% sleep: polling for the executor to start the waiter once the job's wrapper ends.
            timer:sleep(10),
            wait_dequeued(Waiter, N - 1)
    end.

%% BT-5928: the commit claim and the interrupt are one atomic step.
interrupt_after_the_claim_reports_committed(_) ->
    fun() ->
        {Caller, Job} = park_job(claim_first),
        ?assertEqual(committed, beamtalk_workspace_install_job:interrupt(Caller)),
        Job ! release,
        ?assertEqual(done, await_done(Caller)),
        %% The row goes with the job.
        ok = await_edit_over(),
        ?assertEqual(none, beamtalk_workspace_install_job:interrupt(Caller))
    end.

interrupt_before_the_claim_cancels_the_job(_) ->
    fun() ->
        {Caller, Job} = park_job(claim_after),
        ?assertEqual(cancelled, beamtalk_workspace_install_job:interrupt(Caller)),
        %% A second interrupt finds it already cancelled, not committed.
        ?assertEqual(none, beamtalk_workspace_install_job:interrupt(Caller)),
        Job ! release,
        %% At its claim the cancelled job installs nothing.
        ?assertEqual({raised, install_interrupted}, await_done(Caller))
    end.

interrupt_without_a_job_is_none(_) ->
    fun() ->
        ?assertEqual(none, beamtalk_workspace_install_job:interrupt(self())),
        %% Outside a job the claim is a no-op.
        ?assertEqual(ok, beamtalk_workspace_install_job:claim_commit())
    end.

%% A caller waiting on a job that is parked until `release`: it claims its commit
%% before parking (`claim_first`) or when released (`claim_after`).
park_job(Claim) ->
    Test = self(),
    Caller = spawn(fun() ->
        R =
            try
                run_edit(fun() ->
                    Claim =:= claim_first andalso
                        beamtalk_workspace_install_job:claim_commit(),
                    Test ! {in_job, self()},
                    receive
                        release -> ok
                    end,
                    Claim =:= claim_after andalso
                        beamtalk_workspace_install_job:claim_commit()
                end),
                done
            catch
                error:Reason -> {raised, Reason}
            end,
        Test ! {result, self(), R}
    end),
    Job =
        receive
            {in_job, J} -> J
        after 5000 -> error(job_did_not_start)
        end,
    {Caller, Job}.

await_done(Caller) ->
    receive
        {result, Caller, R} -> R
    after 5000 -> error(caller_did_not_finish)
    end.

%% Review of BT-5928: the caller's row exists before the job runs, so an
%% interrupt that arrives while the job is still starting cancels it.
interrupt_while_the_job_is_starting_cancels_it(_) ->
    fun() ->
        Caller = self(),
        %% White-box on purpose: plants the `starting` commit row the job holds before it runs, to test an interrupt that arrives early.
        true = ets:insert(beamtalk_install_job_commits, {Caller, starting, pending}),
        ?assertEqual(cancelled, beamtalk_workspace_install_job:interrupt(Caller)),
        true = ets:delete(beamtalk_install_job_commits, Caller)
    end.

%% The job drops its row after it has sent the reply, not before: an interrupt
%% between the two still reads `committed`.
the_row_outlives_the_reply_until_the_job_ends(_) ->
    fun() ->
        {Caller, Job} = park_job(claim_first),
        ?assertEqual(committed, beamtalk_workspace_install_job:interrupt(Caller)),
        ?assertEqual(committed, beamtalk_workspace_install_job:interrupt(Caller)),
        Job ! release,
        ?assertEqual(done, await_done(Caller)),
        ok = await_edit_over(),
        ?assertEqual(none, beamtalk_workspace_install_job:interrupt(Caller))
    end.
