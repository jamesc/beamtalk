%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_edit_executor_model_tests).

%%% **DDD Context:** Workspace Context

-moduledoc """
Model of the queue of `beamtalk_workspace_edit_executor` (ADR 0162 decision 2c, "executor layer 1",
BT-7198). The edits are stubs: a body says that it runs, then waits until a command lets it finish.
So a case decides how long each edit runs, and nothing is compiled.

**State.** Whether an executor runs; the edits that run (`live`: one, plus those that constructors
made while it waits for them), oldest first; the edits that wait, oldest first; and which running
edits lost their submitter or their executor (`fate`).

**Commands.** `submit/2` with each `wait` mode, `construct/1` (an edit from a constructor that the
newest running edit waits for), `nested/1` (an edit from inside the newest running edit), `finish/1`
(the oldest or the newest running edit ends), `queued/0`, `kill_submitter/1`, `kill_executor/0` and
`restart_executor/0`. The last two are apart, so that a case also submits while no executor runs.

A command other than a kill returns once the queue has settled (`quiet/0`). In a sequential case it also
answers what runs and what waits then, and that must be the state of the model. A kill returns when
the process is dead, so the next command meets an executor that may not have noticed.

**After each case** everything still queued is let through, and `audit/0` checks from the log of the case,
without the model: edits did not overlap, ran at most once and in the order they were submitted, a
refused edit did not run, every submitter got its answer, and no interrupt row is left.

Kills of a job or a wrapper, interrupts and real edits are not here: a stub claims no commit and writes no journal
(executor layer 2). The model runs in the nightly only.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

-define(EXECUTOR, beamtalk_workspace_edit_executor).
-define(JOB, beamtalk_workspace_install_job).
-define(JOB_SUP, beamtalk_workspace_install_job_sup).
-define(LOG, beamtalk_edit_executor_model_log).
%% How long `run/2` waits for an executor that is being restarted: 2 s by default.
-define(RESTART_WAIT_MS, 2).

%% PropEr callbacks
-export([initial_state/0, command/1, precondition/2, next_state/3, postcondition/3]).
-export([reset/0, around_case/1, real_time_order/0, midway/3, finish/3, soak_divisor/0]).
%% Commands
-export([
    submit/2,
    construct/1,
    nested/1,
    finish/1,
    queued/0,
    kill_submitter/1,
    kill_executor/0,
    restart_executor/0
]).

%% Only when BT_MODEL_CASES is set (the nightly run and `just test-models-soak`).
%% A case takes 15 to 30 ms of processor time: it waits for processes to start and end.
soak_divisor() -> 5.

soak_test_() ->
    beamtalk_test_model:soak(?MODULE, fun setup/0, fun teardown/1).

%%% ===========================================================================
%%% Fixture
%%% ===========================================================================

setup() ->
    teardown(ok),
    ok = start_unlinked(?JOB_SUP).

teardown(_) ->
    beamtalk_test_proc:stop_registered(?EXECUTOR),
    beamtalk_test_proc:stop_registered(?JOB_SUP).

%% The log belongs to the process of the case, and is gone with it.
reset() ->
    beamtalk_test_proc:stop_registered(?EXECUTOR),
    %% Only a case that failed leaves any.
    _ = [
        beamtalk_test_proc:kill_and_wait(Job)
     || {_, Job, _, _} <- supervisor:which_children(?JOB_SUP), is_pid(Job)
    ],
    _ = [ets:delete(?LOG) || ets:whereis(?LOG) =/= undefined],
    _ = ets:new(?LOG, [named_table, public, ordered_set]),
    ets:insert(?LOG, {older, sets:from_list(erlang:processes())}),
    start_unlinked(?EXECUTOR).

%% From a process of its own: a kill of `Server` while it starts would reach a caller that is linked to it.
start_unlinked(Server) ->
    {Starter, Mon} = spawn_monitor(fun() ->
        case Server:start_link() of
            {ok, Pid} -> unlink(Pid);
            {error, {already_started, _}} -> ok
        end
    end),
    receive
        {'DOWN', Mon, process, Starter, _} -> ok
    end.

around_case(Fun) ->
    beamtalk_test_boot:with_app_env(
        beamtalk_workspace, edit_executor_restart_wait_ms, ?RESTART_WAIT_MS, fun() ->
            beamtalk_test_log:quietly(fun() -> audited(Fun()) end)
        end
    ).

audited({History, State, ok} = Passed) ->
    case audit() of
        [] -> Passed;
        Found -> {History, State, {audit, Found}}
    end;
audited({ok, History} = Passed) ->
    case audit() of
        [] -> Passed;
        Found -> {{audit, Found}, History}
    end;
audited(Failed) ->
    Failed.

%%% ===========================================================================
%%% Commands
%%% ===========================================================================

submit(Id, Wait) ->
    Called = beamtalk_test_unique:sequence(),
    ok = start_submitter(Id, fun(Run) -> Run() end, Wait),
    Answer =
        case accepted(Id, Wait) of
            at_once -> accepted;
            queued -> accepted;
            Other -> Other
        end,
    ets:insert(?LOG, {{submit, Id}, Called, beamtalk_test_unique:sequence(), Wait, Answer}),
    {Answer, view()}.

%% As a constructor owner does that runs a constructor for the job of the newest running edit.
construct(Id) ->
    ok = quiet(),
    case parked() of
        [] ->
            {none, view()};
        Parked ->
            {_, Outer, Job, _} = lists:last(Parked),
            ets:insert(?LOG, {{outer, Id}, Outer}),
            As = fun(Run) -> beamtalk_class_session:with_caller(Job, no_context, Run) end,
            ok = start_submitter(Id, As, infinity),
            How = accepted(Id, infinity),
            %% The outer edit was over before this one came: it is an edit like any other.
            _ = [ets:delete(?LOG, {outer, Id}) || How =:= queued],
            {{via, Outer, How}, view()}
    end.

nested(Wait) ->
    ok = quiet(),
    case parked() of
        [] ->
            {none, view()};
        Parked ->
            {_, _, Job, _} = lists:last(Parked),
            Mon = erlang:monitor(process, Job),
            Job ! {nested, self(), Mon, Wait},
            receive
                {Mon, Answer} ->
                    erlang:demonitor(Mon, [flush]),
                    {Answer, view()};
                %% Another branch let it finish first.
                {'DOWN', Mon, process, Job, _} ->
                    nested(Wait)
            after 3000 ->
                {no_answer, view()}
            end
    end.

finish(End) ->
    ok = quiet(),
    case parked() of
        [] ->
            {none, view()};
        Parked ->
            {_, Id, Job, _} =
                case End of
                    oldest -> hd(Parked);
                    newest -> lists:last(Parked)
                end,
            case ets:take(?LOG, {parked, Id}) of
                [_] ->
                    Job ! release,
                    Settled = settled(),
                    {{finished, Id, answer(Id)}, seen(Settled)};
                %% Another branch took it.
                [] ->
                    finish(End)
            end
    end.

queued() ->
    Waiting = waiting(),
    {{queued, Waiting}, view()}.

kill_submitter(Id) ->
    case ets:lookup(?LOG, {submitter, Id}) of
        [{_, Pid}] ->
            ets:insert(?LOG, {{killed, Id}}),
            ok = beamtalk_test_proc:kill_and_wait(Pid);
        [] ->
            ok
    end,
    {killed, unseen}.

kill_executor() ->
    case whereis(?EXECUTOR) of
        undefined ->
            ok;
        Pid ->
            ets:insert(?LOG, {executor_killed}),
            ok = beamtalk_test_proc:kill_and_wait(Pid)
    end,
    {killed, unseen}.

restart_executor() ->
    ok = start_unlinked(?EXECUTOR),
    {restarted, view()}.

%%% The processes of an edit

start_submitter(Id, As, Wait) ->
    Pid = spawn(fun() ->
        receive
            go -> ok
        end,
        Outcome =
            try
                As(fun() -> ?EXECUTOR:run(edit(Wait), fun() -> body(Id) end) end)
            catch
                _:Reason -> {raised, Reason}
            end,
        ets:insert(?LOG, {{outcome, Id}, outcome(Id, Outcome)})
    end),
    ets:insert(?LOG, {{submitter, Id}, Pid}),
    Pid ! go,
    ok.

edit(infinity) -> #{keys => [<<"Foo">>]};
edit(no_wait) -> #{keys => [<<"Foo">>], wait => no_wait};
edit(long) -> #{keys => [<<"Foo">>], wait => {deadline, 60000}};
edit(short) -> #{keys => [<<"Foo">>], wait => {deadline, 1}}.

%% Each body announces itself before it looks for others, so of two that overlap one sees the other.
body(Id) ->
    ets:insert(?LOG, {{active, Id}}),
    Others = [Other || [Other] <- ets:match(?LOG, {{active, '$1'}}), Other =/= Id],
    _ = ets:update_counter(?LOG, {runs, Id}, 1, {{runs, Id}, 0}),
    Seq = beamtalk_test_unique:sequence(),
    ets:insert(?LOG, {{started, Id}, Seq, Others}),
    ets:insert(?LOG, {{parked, Id}, Seq, self(), ?JOB:wrapper()}),
    hold(Id).

hold(Id) ->
    receive
        {nested, From, Tag, Wait} ->
            Me = self(),
            From !
                {Tag,
                    case ?EXECUTOR:run(edit(Wait), fun() -> self() end) of
                        {ok, Me} -> inline;
                        Other -> {not_inline, Other}
                    end},
            hold(Id);
        release ->
            ets:delete(?LOG, {active, Id}),
            Id
    end.

outcome(Id, {ok, Id}) ->
    ok;
outcome(_, {error, #beamtalk_error{kind = load_error, message = Text}} = Other) ->
    case {has(Text, <<"queue stopped">>), has(Text, <<"another edit">>)} of
        {true, false} -> {refused, stopped};
        {false, true} -> {refused, busy};
        _ -> {odd, Other}
    end;
outcome(_, {raised, #beamtalk_error{kind = load_error, message = Text}} = Other) ->
    case has(Text, <<"queue stopped">>) of
        true -> stopped;
        false -> {odd, Other}
    end;
outcome(_, Other) ->
    {odd, Other}.

has({beamtalk_string, Text}, Part) -> binary:match(Text, Part) =/= nomatch.

%%% What the queue does now

%% What became of the submission of `Id`. `died`: its submitter was killed, and it will not run.
%% `stopped`: the executor was killed with the edit in hand, and it will not run.
accepted(Id, Wait) ->
    wait_for(fun() ->
        Dead = not is_process_alive(submitter(Id)),
        case {outcome_of(Id), ets:member(?LOG, {started, Id})} of
            {_, true} ->
                {ok, at_once};
            {none, false} when Dead ->
                {ok, started_or(died, Id)};
            {none, false} when Wait =:= short ->
                pending;
            {none, false} ->
                case lists:member(submitter(Id), ?EXECUTOR:queued()) of
                    true -> {ok, queued};
                    false -> pending
                end;
            %% Accepted, and then the executor was killed.
            {stopped, false} ->
                {ok, started_or(stopped, Id)};
            {Refused, false} ->
                {ok, Refused}
        end
    end).

%% The executor may have started the edit just before the kill, and its body has not run yet.
started_or(Otherwise, Id) ->
    ok = quiet(),
    case ets:member(?LOG, {started, Id}) of
        true -> at_once;
        false -> Otherwise
    end.

%% What `run/2` told the submitter of an edit that has finished.
answer(Id) ->
    wait_for(fun() ->
        Dead = not is_process_alive(submitter(Id)),
        case outcome_of(Id) of
            none when Dead -> {ok, dead};
            none -> pending;
            Outcome -> {ok, Outcome}
        end
    end).

outcome_of(Id) ->
    case ets:lookup(?LOG, {outcome, Id}) of
        [{_, Outcome}] -> Outcome;
        [] -> none
    end.

submitter(Id) -> ets:lookup_element(?LOG, {submitter, Id}, 2).

%% The edits that run and have not been told to finish, oldest first.
parked() ->
    lists:sort([
        {Seq, Id, Job, Wrapper}
     || [Id, Seq, Job, Wrapper] <- ets:match(?LOG, {{parked, '$1'}, '$2', '$3', '$4'})
    ]).

%% The queue, once the executor has dropped the edits of dead submitters.
waiting() ->
    wait_for(fun() ->
        Queued = ?EXECUTOR:queued(),
        case lists:all(fun is_process_alive/1, Queued) of
            true -> {ok, ids_of(Queued)};
            false -> pending
        end
    end).

ids_of(Pids) ->
    [Id || Pid <- Pids, [Id] <- ets:match(?LOG, {{submitter, '$1'}, Pid})].

%% What runs and what waits, for a sequential case.
view() ->
    case beamtalk_test_model:concurrent() of
        true -> unseen;
        false -> settled()
    end.

seen(Settled) ->
    case beamtalk_test_model:concurrent() of
        true -> unseen;
        false -> Settled
    end.

quiet() ->
    _ = settled(),
    ok.

%% Wait until the queue has settled: each edit that has started holds, and none can start. Answers the
%% edits that hold and those that wait.
settled() ->
    wait_for(fun() ->
        Parked = parked(),
        case wrappers() -- [Wrapper || {_, _, _, Wrapper} <- Parked] of
            [_ | _] ->
                pending;
            [] ->
                Queued = ?EXECUTOR:queued(),
                Settled =
                    lists:all(fun is_process_alive/1, Queued) andalso
                        (Parked =/= [] orelse (Queued =:= [] andalso watches_nothing())),
                case Settled of
                    true -> {ok, {[Id || {_, Id, _, _} <- Parked], ids_of(Queued)}};
                    false -> pending
                end
        end
    end).

%% An executor monitors everything that it waits for.
watches_nothing() ->
    case whereis(?EXECUTOR) of
        undefined ->
            true;
        Pid ->
            case erlang:process_info(Pid, monitors) of
                {monitors, Watched} -> Watched =:= [];
                undefined -> true
            end
    end.

%% The wrappers of all edits, also those that a killed executor had just started. One that has not
%% run yet has no `$initial_call`.
wrappers() ->
    Older = ets:lookup_element(?LOG, older, 2),
    [Pid || Pid <- erlang:processes(), not sets:is_element(Pid, Older), is_wrapper(Pid)].

%% White-box: a killed executor tells nobody which wrapper it started.
is_wrapper(Pid) ->
    case erlang:process_info(Pid, [initial_call, {dictionary, '$initial_call'}]) of
        [_, {_, {?JOB, wrapper_main, 1}}] -> true;
        [_, {_, {?JOB, recovery_main, 2}}] -> true;
        [{_, {proc_lib, init_p, _}}, {_, undefined}] -> true;
        _ -> false
    end.

%% Most waits end within microseconds, and the poll interval is milliseconds.
wait_for(Probe) ->
    beamtalk_test_wait:value(
        fun() -> spin(Probe, erlang:monotonic_time(microsecond) + 4000) end, 6000
    ).

spin(Probe, Until) ->
    case Probe() of
        pending ->
            case erlang:monotonic_time(microsecond) < Until of
                true ->
                    erlang:yield(),
                    spin(Probe, Until);
                false ->
                    pending
            end;
        Found ->
            Found
    end.

%%% ===========================================================================
%%% After a case
%%% ===========================================================================

audit() ->
    _ = [restart_executor() || whereis(?EXECUTOR) =:= undefined],
    ok = drain(),
    Submitters = [{Id, Pid} || [Id, Pid] <- ets:match(?LOG, {{submitter, '$1'}, '$2'})],
    lists:append([audit(Id, Pid) || {Id, Pid} <- Submitters]) ++ overlaps() ++ out_of_order().

drain() ->
    case finish(oldest) of
        {none, _} -> ok;
        _ -> drain()
    end.

audit(Id, Pid) ->
    Killed = ets:member(?LOG, {killed, Id}),
    ExecutorKilled = ets:member(?LOG, executor_killed),
    Runs = ets:lookup_element(?LOG, {runs, Id}, 2, 0),
    Fine =
        case {answer(Id), Runs} of
            {ok, 1} -> true;
            {{refused, busy}, 0} -> true;
            {{refused, stopped}, 0} -> ExecutorKilled;
            {stopped, N} when N =< 1 -> ExecutorKilled;
            {dead, N} when N =< 1 -> Killed;
            _ -> false
        end,
    [{wrong_end, Id, answer(Id), {runs, Runs}} || not Fine] ++
        [{interrupt_row_left, Id} || ?JOB:interrupt(Pid) =/= none, not may_leave_row(Id)].

%% The executor drops the row of a dead submitter. If it was killed before it noticed, or if the
%% submitter died before it had handed over its edit, nobody does (`track_caller/1` says so).
may_leave_row(Id) ->
    ets:member(?LOG, {killed, Id}) andalso
        (ets:member(?LOG, executor_killed) orelse
            ets:match(?LOG, {{submit, Id}, '_', '_', '_', died}) =/= []).

%% Only an edit and those that its constructors made may run at the same time.
overlaps() ->
    [
        {overlap, Id, Other}
     || [Id, Others] <- ets:match(?LOG, {{started, '$1'}, '_', '$2'}),
        Other <- Others,
        outermost(Id) =/= outermost(Other)
    ].

outermost(Id) ->
    case ets:lookup(?LOG, {outer, Id}) of
        [{_, Outer}] -> outermost(Outer);
        [] -> Id
    end.

out_of_order() ->
    Ran = [
        {Id, Called, Returned, Started}
     || [Id, Called, Returned] <- ets:match(?LOG, {{submit, '$1'}, '$2', '$3', '_', '_'}),
        {_, Started, _} <- ets:lookup(?LOG, {started, Id})
    ],
    [
        {out_of_order, First, Second}
     || {First, _, Returned, Started1} <- Ran,
        {Second, Called, _, Started2} <- Ran,
        Returned < Called,
        Started1 > Started2
    ].

%%% ===========================================================================
%%% Model
%%% ===========================================================================

real_time_order() -> true.

%% `next`: the next unused id. `queue` also holds, as `{Id, leaving}`, an edit that will go without
%% having run (`midway/3`). Those behind it wait until then: it may be next, or the executor may have
%% started it and been killed before its job was there.
initial_state() ->
    #{next => 1, up => true, live => [], queue => [], fate => #{}}.

command(#{next := Next, up := Up, live := Live, queue := Queue}) ->
    M = beamtalk_test_model,
    Ids = [Id || {Id, _} <- Live ++ Queue],
    M:frequency(
        [
            {8,
                {call, ?MODULE, submit, [
                    Next, M:elements([infinity, infinity, no_wait, long, short])
                ]}},
            {5, {call, ?MODULE, finish, [M:elements([oldest, oldest, newest])]}},
            {2, {call, ?MODULE, construct, [Next]}},
            {1, {call, ?MODULE, nested, [M:elements([infinity, no_wait, short])]}},
            {1, {call, ?MODULE, queued, []}}
        ] ++
            [{3, {call, ?MODULE, kill_submitter, [M:elements(Ids)]}} || Ids =/= []] ++
            [{1, {call, ?MODULE, kill_executor, []}} || Up] ++
            [{10, {call, ?MODULE, restart_executor, []}} || not Up]
    ).

%% Every command answers something in every state.
precondition(_State, _Call) -> true.

next_state(State, Result, {call, _, submit, [Id, _]} = Call) ->
    submitted(answer_of(Result, State, Call), Id, used(Id, State));
next_state(State, Result, {call, _, construct, [Id]} = Call) ->
    constructed(answer_of(Result, State, Call), Id, used(Id, State));
next_state(State, Result, {call, _, finish, [_]} = Call) ->
    case answer_of(Result, State, Call) of
        none -> State;
        {finished, Id, _} -> over(Id, State)
    end;
next_state(#{queue := Queue} = State, _, {call, _, kill_submitter, [Id]}) ->
    case State of
        #{live := Live, fate := Fate} ->
            case lists:member({Id, holds}, Live) of
                true ->
                    State#{fate := Fate#{Id => lists:usort([dead | maps:get(Id, Fate, [])])}};
                false ->
                    State#{queue := lists:delete({Id, waits}, Queue)}
            end
    end;
next_state(#{up := true, live := Live, fate := Fate} = State, _, {call, _, kill_executor, []}) ->
    Lost = #{Id => stopped_fate(maps:get(Id, Fate, [])) || {Id, _} <- Live},
    State#{up := false, queue := [], fate := maps:merge(Fate, Lost)};
next_state(State, _, {call, _, restart_executor, []}) ->
    State#{up := true};
next_state(State, _, _) ->
    State.

%% A submitter that was dead when the executor was killed was not told. One that was killed right after
%% it may have been.
stopped_fate([]) -> [stopped];
stopped_fate(Fate) -> Fate.

used(Id, #{next := Next} = State) -> State#{next := max(Next, Id + 1)}.

%% While a case is generated a result is a variable, and the answer is what the model expects.
answer_of({var, _}, State, Call) -> expected(State, Call);
answer_of({Answer, _View}, _State, _Call) -> Answer.

expected(#{up := false}, {call, _, submit, _}) ->
    {refused, stopped};
expected(#{live := Live}, {call, _, submit, [_, Wait]}) ->
    case Live =/= [] andalso (Wait =:= no_wait orelse Wait =:= short) of
        true -> {refused, busy};
        false -> accepted
    end;
expected(#{up := Up} = State, {call, _, construct, [_]}) ->
    case holding(State) of
        [] -> none;
        Holding when Up -> {via, lists:last(Holding), at_once};
        Holding -> {via, lists:last(Holding), {refused, stopped}}
    end;
expected(State, {call, _, finish, [End]}) ->
    case {holding(State), End} of
        {[], _} -> none;
        {[Id | _], oldest} -> {finished, Id, any};
        {Holding, newest} -> {finished, lists:last(Holding), any}
    end.

holding(#{live := Live}) -> [Id || {Id, holds} <- Live].

submitted(accepted, Id, #{queue := Queue} = State) ->
    advance(State#{queue := Queue ++ [{Id, waits}]});
submitted(_, _Id, State) ->
    State.

constructed({via, _, at_once}, Id, #{live := Live} = State) ->
    State#{live := Live ++ [{Id, holds}]};
constructed({via, _, queued}, Id, #{queue := Queue} = State) ->
    advance(State#{queue := Queue ++ [{Id, waits}]});
constructed(_, _Id, State) ->
    State.

over(Id, #{live := Live} = State) ->
    advance(State#{live := lists:keydelete(Id, 1, Live)}).

advance(#{live := [], queue := [{Id, waits} | Rest]} = State) ->
    State#{live := [{Id, holds}], queue := Rest};
advance(State) ->
    State.

%%% What other branches may see of a command half done

%% An edit that is told to finish still holds the queue for a moment.
midway(#{live := Live} = State, {{finished, Id, _}, _}, {call, _, finish, _}) ->
    {midway, State#{live := lists:keyreplace(Id, 1, Live, {Id, ends})}};
%% An edit waits before its deadline refuses it, or before its submitter or the executor is killed.
midway(#{up := true} = State, {{refused, busy}, _}, {call, _, submit, [Id, short]}) ->
    {midway, leaving(Id, State)};
midway(#{up := true} = State, {Gone, _}, {call, _, submit, [Id, _]}) when
    Gone =:= died; Gone =:= stopped
->
    {midway, leaving(Id, State)};
midway(#{up := true} = State, {{via, _, Gone}, _}, {call, _, construct, [Id]}) when
    Gone =:= died; Gone =:= stopped
->
    {midway, leaving(Id, State)};
midway(_State, _Result, _Call) ->
    at_once.

leaving(Id, #{queue := Queue} = State) ->
    used(Id, State#{queue := Queue ++ [{Id, leaving}]}).

finish(State, {{finished, Id, _}, _}, _Call) ->
    over(Id, State);
finish(#{queue := Queue} = State, _Result, {call, _, _, [Id | _]}) ->
    advance(State#{queue := lists:delete({Id, leaving}, Queue)}).

%%% Postconditions

postcondition(State, Call, {Answer, View} = Result) ->
    allowed(State, Call, Answer) andalso
        (View =:= unseen orelse View =:= view_of(next_state(State, Result, Call))).

view_of(#{queue := Queue} = State) ->
    {holding(State), [Id || {Id, _} <- Queue]}.

allowed(#{up := Up}, {call, _, submit, _}, {refused, stopped}) ->
    not Up;
allowed(#{up := true, live := Live, queue := Queue}, {call, _, submit, [_, Wait]}, Answer) ->
    Busy = Live =/= [] orelse Queue =/= [],
    Concurrent = beamtalk_test_model:concurrent(),
    case Answer of
        {refused, busy} -> Busy andalso (Wait =:= no_wait orelse Wait =:= short);
        accepted when Wait =:= no_wait -> not Busy;
        accepted when Wait =:= short -> not Busy orelse Concurrent;
        accepted -> true;
        died -> Concurrent;
        stopped -> Concurrent;
        _ -> false
    end;
allowed(#{up := false}, {call, _, submit, _}, died) ->
    beamtalk_test_model:concurrent();
allowed(#{up := Up, live := Live} = State, {call, _, construct, _}, {via, Outer, How}) ->
    Concurrent = beamtalk_test_model:concurrent(),
    (Concurrent orelse Outer =:= lists:last([none | holding(State)])) andalso
        case How of
            at_once -> Up andalso (Live =:= [] orelse lists:keymember(Outer, 1, Live));
            queued -> Up andalso not lists:member({Outer, holds}, Live);
            {refused, stopped} -> not Up;
            died -> Concurrent;
            stopped -> Up andalso Concurrent;
            _ -> false
        end;
allowed(State, {call, _, nested, _}, Answer) ->
    case holding(State) of
        [] -> Answer =:= none;
        _ -> Answer =:= inline
    end;
allowed(#{fate := Fate} = State, {call, _, finish, _} = Call, {finished, Id, Told}) ->
    case expected(State, Call) of
        {finished, Id, _} -> told(Told, maps:get(Id, Fate, []));
        _ -> false
    end;
allowed(State, {call, _, Reads, _}, none) when Reads =:= finish; Reads =:= construct ->
    holding(State) =:= [];
allowed(#{queue := Queue} = State, {call, _, queued, []}, {queued, Ids}) ->
    Waiting = [Id || {Id, _} <- Queue],
    %% While an edit goes, the executor may have started the next one.
    Going = holding(State) =:= [] andalso Queue =/= [],
    Ids =:= Waiting orelse (Going andalso Ids =:= tl(Waiting));
allowed(_State, {call, _, Kill, _}, killed) ->
    Kill =:= kill_submitter orelse Kill =:= kill_executor;
allowed(_State, {call, _, restart_executor, []}, restarted) ->
    true;
allowed(_State, _Call, _Answer) ->
    false.

%% A kill while the edit finishes comes before its answer or after it. `audit/0` checks that the case
%% has such a kill.
told(Told, Fate) ->
    case beamtalk_test_model:concurrent() of
        true -> lists:member(Told, [ok, stopped, dead]);
        false when Fate =:= [] -> Told =:= ok;
        false -> lists:member(Told, Fate)
    end.
