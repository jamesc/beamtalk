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
        fun a_dead_submitters_edit_does_not_start_before_the_executor_knows/1,
        fun a_dead_submitters_started_edit_finishes/1,
        fun no_wait_is_refused_while_busy_and_runs_when_idle/1,
        fun a_deadline_removes_the_edit_from_the_queue/1,
        fun a_nested_edit_runs_inline/1,
        fun every_edit_that_starts_is_counted/1,
        fun an_interrupt_cancels_a_queued_edit/1,
        fun a_recovery_that_is_always_killed_is_given_up/1,
        fun a_restarted_executor_waits_for_a_surviving_job/1,
        fun a_killed_executor_does_not_blame_the_edits_memory/1,
        fun an_edit_that_may_have_started_is_not_refused/1,
        fun the_job_of_a_dead_executor_does_not_start/1,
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

%% BT-7198. The running edit ends and the next one's submitter dies, and the executor hears of both
%% in that order.
a_dead_submitters_edit_does_not_start_before_the_executor_knows(#{exec := Exec}) ->
    fun() ->
        Test = self(),
        First = submit_async(Test, blocker(Test, first)),
        FirstJob = await_started(first),
        Second = submit_async(Test, marker(Test, second)),
        ok = wait_queued(1),
        Wrapper = beamtalk_test_repl:install_wrapper(FirstJob),
        ok = sys:suspend(Exec),
        Mon = erlang:monitor(process, Wrapper),
        FirstJob ! release,
        ?awaitMessage({'DOWN', Mon, process, Wrapper, _}),
        ok = beamtalk_test_proc:kill_and_wait(Second),
        ok = sys:resume(Exec),
        ?assertEqual({ok, first}, await_result(First)),
        ?assertEqual({ok, ok}, beamtalk_workspace_edit_executor:run(edit([]), fun() -> ok end)),
        ?assertEqual([{finished, first}], collect_events())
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

%% BT-7297. One that was refused is none, and neither is one inline.
every_edit_that_starts_is_counted(#{exec := Exec}) ->
    fun() ->
        Test = self(),
        Edits = fun beamtalk_workspace_edit_executor:edits/0,
        ?assertEqual({Exec, 0}, Edits()),
        First = submit_async(Test, blocker(Test, first)),
        FirstJob = await_started(first),
        ?assertEqual({Exec, 1}, Edits()),
        {error, _} = beamtalk_workspace_edit_executor:run(
            #{keys => ["Foo"], wait => no_wait}, marker(Test, refused)
        ),
        FirstJob ! release,
        ?assertEqual({ok, first}, await_result(First)),
        Expected = beamtalk_workspace_edit_executor:next_edit(Edits()),
        Nested = fun() ->
            {ok, Seen} = beamtalk_workspace_edit_executor:run(edit(["Bar"]), Edits),
            Seen
        end,
        ?assertEqual({ok, Expected}, beamtalk_workspace_edit_executor:run(edit(["Foo"]), Nested)),
        ?assertEqual({Exec, 2}, Edits()),
        beamtalk_test_proc:stop_registered(beamtalk_workspace_edit_executor),
        ?assertEqual(none, beamtalk_workspace_edit_executor:next_edit(Edits()))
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

%% BT-7198. The submitter watches the executor, not the job, so it took a kill of the first for one
%% of the second, which needed too much memory.
a_killed_executor_does_not_blame_the_edits_memory(#{exec := Exec}) ->
    fun() ->
        Test = self(),
        Killable = replace_with_killable(Exec),
        Survivor = submit_async(Test, blocker(Test, survivor)),
        SurvivorJob = await_started(survivor),
        ok = beamtalk_test_proc:kill_and_wait(Killable),
        {raised, #beamtalk_error{kind = load_error} = Error} = await_result(Survivor),
        ?assertNotEqual(nomatch, string:find(message_text(Error), "queue stopped")),
        ?assertNotEqual(nomatch, string:find(hint_text(Error), "may have started")),
        SurvivorJob ! release
    end.

%% BT-7198. The executor dies after it has started the edit and before it has said so.
an_edit_that_may_have_started_is_not_refused(#{exec := Exec}) ->
    fun() ->
        Test = self(),
        ok = gen_server:stop(Exec),
        {Dying, Mon} = spawn_monitor(fun() ->
            true = register(beamtalk_workspace_edit_executor, self()),
            Test ! {registered, self()},
            receive
                {'$gen_call', _From, {submit, Job, _Ctx}} ->
                    _ = beamtalk_workspace_install_job:start_wrapper(Job),
                    ?awaitMessage({started, handed_over, _}),
                    exit(killed)
            end
        end),
        ?awaitMessage({registered, Dying}),
        Submitter = submit_async(Test, fun() -> Dying ! {started, handed_over, self()} end),
        ?awaitMessage({'DOWN', Mon, process, Dying, killed}),
        ?assertMatch({raised, #beamtalk_error{kind = load_error}}, await_result(Submitter))
    end.

%% BT-7198. A restarted executor asks the job supervisor which jobs to wait for, so a job that the
%% dead executor asked for must not start after that.
the_job_of_a_dead_executor_does_not_start(#{sup := Sup, exec := Exec}) ->
    fun() ->
        Test = self(),
        Killable = replace_with_killable(Exec),
        ok = sys:suspend(Sup),
        Late = submit_async(Test, marker(Test, late)),
        ok = beamtalk_test_wait:until(fun() ->
            {message_queue_len, 1} =:= erlang:process_info(Sup, message_queue_len)
        end),
        ok = beamtalk_test_proc:kill_and_wait(Killable),
        ok = sys:resume(Sup),
        ?assertMatch({raised, #beamtalk_error{kind = load_error}}, await_result(Late)),
        {ok, _} = beamtalk_workspace_edit_executor:start_link(),
        Next = submit_async(Test, marker(Test, next)),
        ?assertEqual({ok, next}, await_result(Next)),
        ?assertEqual([{started, next}], collect_events())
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

%%% Helpers

%% Submit an edit from a fresh process: `{result, Pid, Outcome}` goes to `Test`
%% with the `run/2` answer, or `{raised, Reason}` for what it raised.
%% An executor that no test process is linked to.
replace_with_killable(Exec) ->
    ok = gen_server:stop(Exec),
    {ok, Killable} = beamtalk_workspace_edit_executor:start_link(),
    unlink(Killable),
    Killable.

submit_async(Test, Fun) ->
    spawn(fun() -> submit(Test, Fun) end).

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
            log => #{emit => Recover, class => <<"Foo">>}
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
