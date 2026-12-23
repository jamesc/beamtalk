%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_edit_executor).

%%% **DDD Context:** Workspace Context

-moduledoc """
The single writer for live-image edits (ADR 0157, stage A2, BT-5952, BT-5957).

`run/2` is the one entry point an edit goes through. Edits run **one at a time,
first come first served**, each inside an install job
(`beamtalk_workspace_install_job`), so the job's unkillable commit section, its
memory bound and deadline, and the journal's roll-forward recovery all apply to
every edit. An edit that has loaded always finishes: the wrapper that watches
the job outlives both the executor and the submitter. There are no per-class
locks: the one writer is the exclusion between a read of stored source, the
compile, the load and the source store (BT-5415, BT-5724, BT-5743), and between
a `ClassBuilder` registration and a rename or removal (BT-5844, BT-5850,
BT-5858). `keys` names the classes an edit touches, for the refusal message and
the own-class rule; it locks nothing.

The executor adds the queue:

* **Submitters are monitored.** A submitter that dies drops its edits that have
  not started (an interrupted eval's queued edit must not land later). An edit
  that has started carries on and its reply is dropped.
* **`wait`.** `infinity` (the default) queues behind everything. `no_wait`
  answers `{error, #beamtalk_error{kind = load_error}}` at once when anything
  is running or queued, and `{deadline, Ms}` does the same after waiting that
  long, removing the edit from the queue in the same step (the `ClassBuilder`
  registration runs inside a 5 s call and must not wait behind a long edit,
  BT-5844).
* **A restarted executor does not overlap a surviving install job.** `init/1`
  waits for the install jobs still running under the job supervisor, and for the
  wrappers that recover dead ones, and has what is then left in the journal
  recovered (ADR 0157, "Recovery rule") before it admits an edit. A class process's
  edit (below) is not a job and is not waited for; its slot is released when it dies.
* **A killed wrapper is noticed (BT-6965).** Its job may still run, and can answer
  nobody. The queue waits for the job to end. Then a process that takes the
  wrapper's place completes what the job left in the journal, if it died too, and
  tells the submitter. After three such processes were killed as well, the executor
  drops the entry, logs it, and answers the submitter itself.

**Re-entrant edits (ADR 0157, "Re-entrant edits").** An edit submitted from a
process that is in an edit already (an install job, or the wrapper finishing a
dead job's install) runs inline: a nested edit cannot wait for the queue its
own job holds.

An edit submitted by a constructor owner, while it runs a constructor that an edit waits
for, cannot wait for the queue either (BT-6714). It starts at once, as a job of its own, so it
is recovered like any other. The queue goes on when both are over, also when the outer edit
gives up its wait for the constructor first. Only the edit that runs now is an outer edit: once
it is over, the owner's edit queues.

An edit that calls any other process, an actor say, whose method submits an edit is not
seen: that edit queues behind the one that waits for it. The outer edit's call ends it
when it times out; a call without a timeout ends with the job's deadline
(`install_job_deadline_ms`, five minutes by default). The outer edit then fails, and the
inner one runs. A class process (a process-bound selector body, BT-5942) cannot
wait for a job that calls back into it, so it takes the executor's slot for the
edit and runs the body itself, in its own process; the slot is released when the
body returns, raises, or the process dies. It waits at most
`class_process_edit_deadline_ms` (4500 ms) unless it sets `wait`, because the
running edit may be calling it. An edit of its own class is refused at
once with a structured `load_error` that raises. With no executor running (a unit
test, or a node without the workspace supervisor) the edit runs inline in the
caller.

**Restart gap.** While the executor is not registered but the job supervisor
runs (the executor crashed and is being restarted), `run/2` waits up to two
seconds for it and then refuses with the structured `load_error` ("nothing
changed, try again"), so no edit runs unqueued. A class process that held the
slot when the executor died is not waited for by the new one (its edit is not a
job); the slot dies with the process, and until it finishes a new edit can
overlap it.

**Warnings.** The ChangeLog warnings an edit queues stay on the caller's
process-dictionary queue, as with `beamtalk_workspace_install_job`. The ADR's
`{ok, Result, Warnings}` shape arrives with explicit author and warnings
(BT-5931), so `run/2` answers `{ok, Result}` for now.
""".

-behaviour(gen_server).

-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include_lib("kernel/include/logger.hrl").

-export([start_link/0, run/2, key/1, queued/0]).
-export([init/1, handle_call/3, handle_cast/2, handle_info/2]).

-export_type([edit/0, edit_ctx/0, wait/0]).

-type wait() :: infinity | {deadline, pos_integer()} | no_wait.
-type edit() :: #{
    keys := [binary() | atom() | string()],
    subject => binary(),
    wait => wait()
}.
%% The edit as the executor holds it: `keys` normalised and `wait` filled in.
-type edit_ctx() :: #{
    keys := [binary()],
    subject => binary(),
    wait := wait()
}.

-record(entry, {
    %% `job`: an edit run in an install job. `{slot, From}`: a class process
    %% waiting to run its edit itself once it holds the slot.
    kind = job :: job | {slot, gen_server:from()},
    job :: beamtalk_workspace_install_job:job() | #{ref := reference()},
    ctx :: edit_ctx(),
    submitter :: pid(),
    mon :: reference(),
    timer :: reference() | undefined
}).

%% Journal entries may have nobody to recover them: the wrapper of `entry` was killed
%% (`reason`), or, without an `entry`, this executor is a restarted one.
-record(lost, {
    entry = undefined :: #entry{} | undefined,
    reason = undefined :: term(),
    %% The recovery processes killed so far.
    killed = 0 :: non_neg_integer(),
    turn = first :: beamtalk_late_spawn:turn()
}).

%% How many recovery processes may be killed before their entries are given up.
-define(MAX_RECOVERIES, 3).

-record(state, {
    queue = queue:new() :: queue:queue(#entry{}),
    %% The edit running: its wrapper, the wrapper's monitor, and the entry to answer
    %% if the wrapper is killed. For a slot: the class process, without an entry.
    %% `#lost{}`: the process that recovers.
    running = undefined :: undefined | {pid(), reference(), #entry{} | #lost{} | undefined},
    %% The wrappers of edits that `running` waits for, with their monitors.
    nested = #{} :: #{pid() => {reference(), #entry{}}},
    %% Monitors of jobs left by a previous executor or a killed wrapper; nothing
    %% starts until gone. `room`: waiting for `recover_lost`, to try again.
    draining = [] :: [reference() | room],
    %% What to recover once `draining` is empty, before the next edit.
    lost = undefined :: undefined | #lost{}
}).

%%% Public API

-spec start_link() -> {ok, pid()} | {error, term()}.
start_link() ->
    gen_server:start_link({local, ?MODULE}, ?MODULE, [], []).

-doc """
Run `Fun()` as one edit: after every edit submitted before it, in an install
job, answering `{ok, Result}`. What `Fun` raises is raised again in the caller,
as is a job that died without answering (memory bound, deadline, killed).
`{error, #beamtalk_error{}}` is a refusal where nothing ran: the `wait` was
`no_wait` and the executor busy, the `{deadline, Ms}` passed in the queue, or
the executor was gone when the edit was submitted (or not registered yet
while its supervisor restarts it: `run/2` waits two seconds for it). An executor that stops after
accepting the edit raises the structured `load_error` of a stopped job instead:
whether the edit started is not known, and a started edit still finishes.

`Edit.keys` names the classes the edit touches (class names as atoms, binaries
or strings). They are for the queue's refusal message, for logging and for the
own-class rule above; they lock nothing. An edit that finds its classes only as
it runs has no keys, and says in `Edit.subject` what a failure message calls it.
""".
-spec run(edit(), fun(() -> T)) -> {ok, T} | {error, #beamtalk_error{}}.
run(Edit, Fun) ->
    Ctx = context(Edit),
    ok = beamtalk_workspace_install_job:refuse_own_class(maps:get(keys, Ctx)),
    case beamtalk_workspace_install_job:in_edit() of
        true ->
            {ok, Fun()};
        false ->
            case executor() of
                undefined ->
                    %% No job supervisor either (a unit test, or a node without the
                    %% workspace supervisor): nothing to hand the edit to.
                    {ok, Fun()};
                restarting ->
                    {error, stopped_error(Ctx)};
                Executor ->
                    case beamtalk_workspace_install_job:is_class_process() of
                        true -> run_in_slot(Executor, class_process_ctx(Edit, Ctx), Fun);
                        false -> submit(Executor, Ctx, Fun)
                    end
            end
    end.

-doc """
The stored-source key, for a class name given as an atom, a
binary or a string: its UTF-8 binary. The one normaliser
(`beamtalk_repl_loader_support:normalize_class_source_key/1` uses it).
""".
-spec key(binary() | atom() | string()) -> binary().
key(Name) when is_atom(Name) -> atom_to_binary(Name, utf8);
key(Name) when is_binary(Name) -> Name;
key(Name) when is_list(Name) -> unicode:characters_to_binary(Name).

-doc """
The processes whose edits wait in the queue, oldest first (the running edit is
not in it). For tests and diagnostics; `[]` while no executor runs.
""".
-spec queued() -> [pid()].
queued() ->
    try gen_server:call(?MODULE, queued) of
        Pids -> Pids
    catch
        exit:_ -> []
    end.

%%% Submitter side

-spec context(edit()) -> edit_ctx().
context(#{keys := Keys} = Edit) ->
    Edit#{
        keys := lists:usort([key(K) || K <- Keys]),
        wait => maps:get(wait, Edit, infinity)
    }.

-spec subject(edit_ctx()) -> [binary()].
subject(#{subject := Subject}) -> [Subject];
subject(#{keys := Keys}) -> Keys.

-spec submit(pid(), edit_ctx(), fun(() -> T)) -> {ok, T} | {error, #beamtalk_error{}}.
submit(Executor, Ctx, Fun) ->
    Job = beamtalk_workspace_install_job:new_job(subject(Ctx), Fun),
    %% Before the executor hears of it, so an interrupt that arrives while the
    %% edit waits already finds it and cancels it.
    ok = beamtalk_workspace_install_job:track_caller(self()),
    Mon = erlang:monitor(process, Executor),
    Answer =
        try
            gen_server:call(Executor, {submit, Job, Ctx}, infinity)
        catch
            exit:_ -> stopped
        end,
    case Answer of
        ok ->
            await(Job, Mon, Executor);
        {refused, Error} ->
            erlang:demonitor(Mon, [flush]),
            beamtalk_workspace_install_job:untrack_caller(self()),
            {error, Error};
        stopped ->
            erlang:demonitor(Mon, [flush]),
            beamtalk_workspace_install_job:untrack_caller(self()),
            {error, stopped_error(Ctx)}
    end.

%% The executor going down while the edit waits means it never started, or it
%% started and its wrapper (which the executor does not own) still finishes it:
%% either way this caller stops waiting, with the job-died error.
-spec await(beamtalk_workspace_install_job:job(), reference(), pid()) ->
    {ok, term()} | {error, #beamtalk_error{}}.
await(Job, Mon, Executor) ->
    case beamtalk_workspace_install_job:await(Job, Mon, Executor) of
        {done, Value} -> {ok, Value};
        {refused, Error} -> {error, Error}
    end.

%% The executor, `undefined` when this node runs no workspace (no job supervisor
%% either: a unit test), or `restarting` when the job supervisor runs but the
%% executor is not registered for a bounded wait: it crashed and is being
%% restarted, and an edit run unqueued meanwhile could overlap another.
-spec executor() -> pid() | undefined | restarting.
executor() ->
    executor(20).

-spec executor(non_neg_integer()) -> pid() | undefined | restarting.
executor(Tries) ->
    case whereis(?MODULE) of
        Pid when is_pid(Pid) ->
            Pid;
        undefined ->
            case whereis(beamtalk_workspace_install_job_sup) of
                undefined ->
                    undefined;
                _ when Tries =:= 0 ->
                    restarting;
                _ ->
                    %% sleep: waiting for the supervisor to register the restarted executor.
                    timer:sleep(100),
                    executor(Tries - 1)
            end
    end.

%% A class process that set no `wait` gets a deadline (ADR 0157, "Re-entrant
%% edits", case 2): the running edit may be calling this very process (a hot
%% reload or `register_class/0` asks its class), and a process that waits for the
%% slot cannot answer. Past the deadline the edit is refused with the structured
%% busy error instead of both waiting for good. `class_process_edit_deadline_ms`
%% of `beamtalk_workspace` sets it (4500 ms by default, below the 5 s class-process
%% calls of the running edit and of the caller of a process-bound selector, so
%% this process is the side that is refused, before either gives up).
-spec class_process_ctx(edit(), edit_ctx()) -> edit_ctx().
class_process_ctx(Edit, Ctx) ->
    case maps:is_key(wait, Edit) of
        true ->
            Ctx;
        false ->
            Ms = application:get_env(beamtalk_workspace, class_process_edit_deadline_ms, 4500),
            Ctx#{wait := {deadline, Ms}}
    end.

%% A class process runs its edit itself, holding the executor's slot (see the
%% module doc). The body is `Fun` called here; the slot is released after it, and
%% by the executor if this process dies first.
-spec run_in_slot(pid(), edit_ctx(), fun(() -> T)) ->
    {ok, T} | {error, #beamtalk_error{}}.
run_in_slot(Executor, Ctx, Fun) ->
    Answer =
        try
            gen_server:call(Executor, {acquire, Ctx}, infinity)
        catch
            exit:_ -> stopped
        end,
    case Answer of
        granted ->
            ok = beamtalk_workspace_install_job:mark_edit(),
            try
                {ok, Fun()}
            after
                ok = beamtalk_workspace_install_job:unmark_edit(),
                gen_server:cast(Executor, {release, self()})
            end;
        {refused, Error} ->
            {error, Error};
        stopped ->
            {error, stopped_error(Ctx)}
    end.

%%% gen_server callbacks

-spec init([]) -> {ok, #state{}}.
init([]) ->
    logger:set_process_metadata(#{domain => [beamtalk, runtime]}),
    {ok, start_next(#state{draining = orphan_monitors(), lost = #lost{}})}.

-spec handle_call(term(), gen_server:from(), #state{}) ->
    {reply, term(), #state{}}.
handle_call({submit, Job, #{wait := Wait} = Ctx}, {Submitter, _}, State) ->
    case is_nested(Job, State) of
        true ->
            Entry = #entry{job = Job, ctx = Ctx, submitter = Submitter, mon = make_ref()},
            {reply, ok, start_nested(Entry, State)};
        false ->
            case Wait =:= no_wait andalso busy(State) of
                true ->
                    {reply, {refused, busy_error(Ctx)}, State};
                false ->
                    Entry = #entry{
                        job = Job,
                        ctx = Ctx,
                        submitter = Submitter,
                        mon = erlang:monitor(process, Submitter),
                        timer = start_timer(Wait, Job)
                    },
                    Queue = queue:in(Entry, State#state.queue),
                    {reply, ok, start_next(State#state{queue = Queue})}
            end
    end;
handle_call({acquire, #{wait := Wait} = Ctx}, {Submitter, _} = From, State) ->
    case Wait =:= no_wait andalso busy(State) of
        true ->
            {reply, {refused, busy_error(Ctx)}, State};
        false ->
            Job = #{ref => make_ref()},
            Entry = #entry{
                kind = {slot, From},
                job = Job,
                ctx = Ctx,
                submitter = Submitter,
                mon = erlang:monitor(process, Submitter),
                timer = start_timer(Wait, Job)
            },
            Queue = queue:in(Entry, State#state.queue),
            {noreply, start_next(State#state{queue = Queue})}
    end;
handle_call(queued, _From, #state{queue = Queue} = State) ->
    {reply, [S || #entry{submitter = S} <- queue:to_list(Queue)], State};
handle_call(_Request, _From, State) ->
    {reply, {error, unknown_request}, State}.

-spec handle_cast(term(), #state{}) -> {noreply, #state{}}.
handle_cast({release, Holder}, #state{running = {Holder, Mon, _}} = State) ->
    erlang:demonitor(Mon, [flush]),
    {noreply, start_next(State#state{running = undefined})};
handle_cast(_Msg, State) ->
    {noreply, State}.

-spec handle_info(term(), #state{}) -> {noreply, #state{}}.
handle_info(
    {'DOWN', Mon, process, _Pid, Reason}, #state{running = {_, Mon, #entry{} = Entry}} = State
) when Reason =/= normal ->
    {noreply,
        start_next(State#state{
            running = undefined,
            draining = orphan_monitors(),
            lost = #lost{entry = Entry, reason = Reason}
        })};
handle_info(
    {'DOWN', Mon, process, _Pid, Reason},
    #state{running = {_, Mon, #lost{killed = N} = Lost}} = State
) when Reason =/= normal ->
    {noreply, start_next(State#state{running = undefined, lost = Lost#lost{killed = N + 1}})};
handle_info({'DOWN', Mon, process, _Pid, _}, #state{running = {_, Mon, _}} = State) ->
    %% The wrapper is gone: the edit, recovery included, is over.
    {noreply, start_next(State#state{running = undefined})};
handle_info({'DOWN', _Mon, process, Pid, Reason}, #state{nested = Nested} = State) when
    is_map_key(Pid, Nested)
->
    {{_, Entry}, Left} = maps:take(Pid, Nested),
    {noreply, start_next(nested_over(Entry, Reason, State#state{nested = Left}))};
handle_info({'DOWN', Mon, process, _Pid, _}, #state{draining = Draining} = State) ->
    case lists:member(Mon, Draining) of
        true ->
            {noreply, start_next(State#state{draining = lists:delete(Mon, Draining)})};
        false ->
            {noreply, drop_queued(fun(#entry{mon = M}) -> M =:= Mon end, State)}
    end;
handle_info(recover_lost, State) ->
    {noreply, start_next(State#state{draining = []})};
handle_info({deadline, Ref}, State) ->
    {noreply, expire(Ref, State)};
handle_info(_Info, State) ->
    {noreply, State}.

%%% Internal

-spec busy(#state{}) -> boolean().
busy(#state{running = Running, nested = Nested, draining = Draining, queue = Queue}) ->
    Running =/= undefined orelse map_size(Nested) > 0 orelse Draining =/= [] orelse
        not queue:is_empty(Queue).

%% Whether an edit that is not over waits for this one (`waiting_edit/0` of
%% `beamtalk_workspace_install_job`). A restarted executor knows the edits it found by their
%% jobs only: while it waits for those, a wrapper that is alive is one of them.
-spec is_nested(beamtalk_workspace_install_job:job(), #state{}) -> boolean().
is_nested(#{outer := none}, _State) ->
    false;
is_nested(#{outer := #{pid := Outer}}, #state{running = {Outer, _, _}}) ->
    true;
is_nested(#{outer := #{pid := Outer}}, #state{nested = Nested, draining = Draining}) ->
    is_map_key(Outer, Nested) orelse (Draining =/= [] andalso is_process_alive(Outer)).

-spec start_nested(#entry{}, #state{}) -> #state{}.
start_nested(Entry, #state{nested = Nested} = State) ->
    case start_wrapper(Entry) of
        {ok, {Wrapper, Mon}} -> State#state{nested = Nested#{Wrapper => {Mon, Entry}}};
        system_limit -> State
    end.

%% The outer edit waits for the submitter, so a killed wrapper is answered for at once. What
%% its job left is recovered before the next edit, as after a killed wrapper of `running`.
-spec nested_over(#entry{}, term(), #state{}) -> #state{}.
nested_over(_Entry, normal, State) ->
    State;
nested_over(#entry{job = Job}, Reason, #state{lost = Lost} = State) ->
    ok = beamtalk_workspace_install_job:answer_lost(Job, Reason, []),
    State#state{
        draining = orphan_monitors(),
        lost =
            case Lost of
                undefined -> #lost{};
                #lost{} -> Lost
            end
    }.

%% Start the job of `Entry`, or tell its submitter that the node has no room for it.
-spec start_wrapper(#entry{}) -> {ok, {pid(), reference()}} | system_limit.
start_wrapper(#entry{job = #{ref := Ref} = Job, submitter = Submitter} = Entry) ->
    Start = fun() -> beamtalk_workspace_install_job:start_wrapper(Job) end,
    case beamtalk_late_spawn:attempt(Start) of
        {ok, _} = Started ->
            Started;
        system_limit ->
            Submitter ! {Ref, beamtalk_workspace_install_job:no_room(), []},
            untrack(Entry),
            system_limit
    end.

%% Start the oldest queued edit when nothing runs. An entry whose submitter died
%% is normally already gone (its monitor fired); skip one that raced. An edit whose
%% process has no room on the node (BT-6917) is refused, and the queue goes on.
-spec start_next(#state{}) -> #state{}.
start_next(#state{running = Running, nested = Nested} = State) when
    Running =/= undefined; map_size(Nested) > 0
->
    State;
start_next(#state{draining = [_ | _]} = State) ->
    State;
start_next(#state{lost = #lost{} = Lost} = State) ->
    case beamtalk_workspace_install_journal:keepers() of
        [_ | _] = Keepers ->
            %% A wrapper started by a previous executor is still recovering.
            State#state{draining = [erlang:monitor(process, Pid) || Pid <- Keepers]};
        [] ->
            recover_lost(Lost, State#state{lost = undefined})
    end;
start_next(#state{queue = Queue} = State) ->
    case queue:out(Queue) of
        {empty, _} ->
            State;
        {{value, #entry{kind = Kind, submitter = Submitter} = Entry}, Rest} ->
            cancel_timer(Entry),
            erlang:demonitor(Entry#entry.mon, [flush]),
            case is_process_alive(Submitter) of
                false ->
                    untrack(Entry),
                    start_next(State#state{queue = Rest});
                true ->
                    case Kind of
                        job ->
                            case start_wrapper(Entry) of
                                {ok, {Wrapper, WMon}} ->
                                    State#state{queue = Rest, running = {Wrapper, WMon, Entry}};
                                system_limit ->
                                    start_next(State#state{queue = Rest})
                            end;
                        {slot, From} ->
                            SMon = erlang:monitor(process, Submitter),
                            gen_server:reply(From, granted),
                            State#state{queue = Rest, running = {Submitter, SMon, undefined}}
                    end
            end
    end.

-spec recover_lost(#lost{}, #state{}) -> #state{}.
recover_lost(#lost{killed = N} = Lost, State) when N >= ?MAX_RECOVERIES ->
    Entries = beamtalk_workspace_install_journal:entries(),
    lists:foreach(fun beamtalk_workspace_install_journal:drop/1, Entries),
    case Lost of
        #lost{entry = #entry{job = Job}, reason = Reason} ->
            ok = beamtalk_workspace_install_job:answer_lost(Job, Reason, []);
        #lost{} ->
            ok
    end,
    start_next(State);
recover_lost(#lost{entry = Entry, reason = Reason, turn = Turn} = Lost, State) ->
    Job =
        case Entry of
            #entry{job = J} -> J;
            undefined -> undefined
        end,
    case Job =:= undefined andalso beamtalk_workspace_install_journal:entries() =:= [] of
        true ->
            start_next(State);
        false ->
            Start = fun() -> beamtalk_workspace_install_job:start_recovery(Job, Reason) end,
            case beamtalk_late_spawn:attempt_or_later(Turn, Start, recover_lost) of
                {ok, {Pid, Mon}} -> State#state{running = {Pid, Mon, Lost}};
                later -> State#state{draining = [room], lost = Lost#lost{turn = again}}
            end
    end.

%% A job's caller has a pending interrupt row until the edit starts; a slot has none.
-spec untrack(#entry{}) -> ok.
untrack(#entry{kind = job, submitter = Submitter}) ->
    beamtalk_workspace_install_job:untrack_caller(Submitter);
untrack(#entry{kind = {slot, _}}) ->
    ok.

%% Remove the queued entries `Pred` selects: their submitter died. The pending
%% interrupt row of a dead submitter would otherwise stay in the table.
-spec drop_queued(fun((#entry{}) -> boolean()), #state{}) -> #state{}.
drop_queued(Pred, #state{queue = Queue} = State) ->
    {Dropped, Kept} = lists:partition(Pred, queue:to_list(Queue)),
    lists:foreach(
        fun(Entry) ->
            cancel_timer(Entry),
            untrack(Entry)
        end,
        Dropped
    ),
    State#state{queue = queue:from_list(Kept)}.

%% A `{deadline, Ms}` ran out while the edit still waited: take it out of the
%% queue and tell the submitter, in one step. An edit that has started is past
%% its deadline's reach.
-spec expire(reference(), #state{}) -> #state{}.
expire(Ref, #state{queue = Queue} = State) ->
    case [E || #entry{job = #{ref := R}} = E <- queue:to_list(Queue), R =:= Ref] of
        [#entry{submitter = Submitter, ctx = Ctx, mon = Mon, kind = Kind} = Entry] ->
            erlang:demonitor(Mon, [flush]),
            case Kind of
                job -> Submitter ! {Ref, {refused, busy_error(Ctx)}, []};
                {slot, From} -> gen_server:reply(From, {refused, busy_error(Ctx)})
            end,
            State#state{queue = queue:from_list(queue:to_list(Queue) -- [Entry])};
        [] ->
            State
    end.

-spec start_timer(wait(), #{ref := reference(), _ => _}) -> reference() | undefined.
start_timer({deadline, Ms}, #{ref := Ref}) ->
    erlang:send_after(Ms, self(), {deadline, Ref});
start_timer(_Wait, _Job) ->
    undefined.

-spec cancel_timer(#entry{}) -> ok.
cancel_timer(#entry{timer = undefined}) ->
    ok;
cancel_timer(#entry{timer = Timer}) ->
    _ = erlang:cancel_timer(Timer),
    ok.

%% The jobs a previous executor left running. They are children of the job
%% supervisor (simple_one_for_one), so a new executor waits for them to end.
-spec orphan_monitors() -> [reference()].
orphan_monitors() ->
    try supervisor:which_children(beamtalk_workspace_install_job_sup) of
        Children ->
            [erlang:monitor(process, Pid) || {_, Pid, _, _} <- Children, is_pid(Pid)]
    catch
        exit:_ -> []
    end.

-spec busy_error(edit_ctx()) -> #beamtalk_error{}.
busy_error(#{keys := [Key | _]}) ->
    beamtalk_repl_loader_support:class_busy_error(Key);
busy_error(#{keys := []}) ->
    queue_error(<<"The workspace is busy with another edit">>).

-spec stopped_error(edit_ctx()) -> #beamtalk_error{}.
stopped_error(_Ctx) ->
    queue_error(<<"The edit queue stopped before the edit finished">>).

-spec queue_error(binary()) -> #beamtalk_error{}.
queue_error(Message) ->
    beamtalk_error:with_hint(
        beamtalk_error:with_message(beamtalk_error:new(load_error, 'Workspace'), Message),
        <<"If the edit had not started, nothing changed. Try again.">>
    ).
