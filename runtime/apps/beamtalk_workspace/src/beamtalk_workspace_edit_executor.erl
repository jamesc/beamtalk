%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_edit_executor).

%%% **DDD Context:** Workspace Context

-moduledoc """
The single writer for live-image edits (ADR 0157, stage A2, BT-5952).

`run/2` is the one entry point an edit goes through. Edits run **one at a time,
first come first served**, each inside an install job
(`beamtalk_workspace_install_job`), so the job's unkillable commit section, its
memory bound and deadline, and the journal's roll-forward recovery all apply to
every edit. An edit that has loaded always finishes: the wrapper that watches
the job outlives both the executor and the submitter.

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
  waits for the install jobs still running under the job supervisor before it
  admits an edit. That covers jobs only: an edit that runs in its caller (a
  class process, a holder of class locks, no executor running) is not a job and
  can overlap, and is kept apart by the class locks.

**Re-entrant edits (ADR 0157, "Re-entrant edits").** The edit runs in the caller,
and is not queued, when the caller is an install job already, holds a class
lock, or is a class process. A nested edit cannot wait for the queue its own
job holds. A class process cannot wait for a job that calls back into it
(BT-5942), so it never queues; it runs the edit itself (the class locks the edit
takes are its exclusion), and an edit of its own class is refused at once with
a structured `load_error` that raises. With no executor running (a unit test, or
a node without the workspace supervisor) the edit runs through
`beamtalk_workspace_install_job:run/1`, which runs it in the caller or in a job
exactly as before the executor existed.

**Transition (A2.1 to A2.3).** Method save and remove (BT-5952), file load,
inline class definition and reload (BT-5953), then protocol install, the
protocol reload fan-out, the protocol source edits and the recheck (BT-5954),
and `ClassBuilder` registration (BT-5956, `{deadline, 4500}`, below the builder
actor's 5 s call) are migrated. The class locks of
`beamtalk_workspace_class_lock` stay, and the edit body still takes them:
rename/rewrite and `removeFromSystem` have not moved yet (BT-5955) and rely on
them for exclusion, against each other and against a migrated edit. A lock mode is deleted when its last caller
goes; none has yet (BT-5953 left `with_classes`, `with_available` and
`with_discovered` with callers in the unmigrated entry points, the install
journal's recovery and the migrated bodies).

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
    author => {binary(), human | agent},
    wait => wait()
}.
%% What `Fun` is called with: the edit with `keys` normalised and `wait` filled in.
-type edit_ctx() :: #{
    keys := [binary()],
    author => {binary(), human | agent},
    wait := wait()
}.

-record(entry, {
    job :: beamtalk_workspace_install_job:job(),
    ctx :: edit_ctx(),
    submitter :: pid(),
    mon :: reference(),
    timer :: reference() | undefined
}).

-record(state, {
    queue = queue:new() :: queue:queue(#entry{}),
    %% The edit running: its wrapper and the wrapper's monitor.
    running = undefined :: undefined | {pid(), reference()},
    %% Monitors of jobs left by a previous executor; nothing starts until gone.
    draining = [] :: [reference()]
}).

%%% Public API

-spec start_link() -> {ok, pid()} | {error, term()}.
start_link() ->
    gen_server:start_link({local, ?MODULE}, ?MODULE, [], []).

-doc """
Run `Fun(Ctx)` as one edit: after every edit submitted before it, in an install
job, answering `{ok, Result}`. What `Fun` raises is raised again in the caller,
as is a job that died without answering (memory bound, deadline, killed).
`{error, #beamtalk_error{}}` is a refusal where nothing ran: the `wait` was
`no_wait` and the executor busy, the `{deadline, Ms}` passed in the queue, or
the executor was gone when the edit was submitted. An executor that stops after
accepting the edit raises the structured `load_error` of a stopped job instead:
whether the edit started is not known, and a started edit still finishes.

`Edit.keys` names the classes the edit touches (class names as atoms, binaries
or strings). They are for the queue's refusal message, for logging and for the
own-class rule above; the lock keys the body takes are its own.
""".
-spec run(edit(), fun((edit_ctx()) -> T)) -> {ok, T} | {error, #beamtalk_error{}}.
run(Edit, Fun) ->
    Ctx = context(Edit),
    ok = beamtalk_workspace_install_job:refuse_own_class(maps:get(keys, Ctx)),
    case whereis(?MODULE) of
        Executor when is_pid(Executor) ->
            case beamtalk_workspace_install_job:inline() of
                true -> {ok, Fun(Ctx)};
                false -> submit(Executor, Ctx, Fun)
            end;
        undefined ->
            {ok, beamtalk_workspace_install_job:run(fun() -> Fun(Ctx) end)}
    end.

-doc """
The lock key, and stored-source key, for a class name given as an atom, a
binary or a string: its UTF-8 binary. The one normaliser
(`beamtalk_repl_loader_support:normalize_class_source_key/1` and
`beamtalk_workspace_class_lock` use it).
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

-spec submit(pid(), edit_ctx(), fun((edit_ctx()) -> T)) -> {ok, T} | {error, #beamtalk_error{}}.
submit(Executor, Ctx, Fun) ->
    Job = beamtalk_workspace_install_job:new_job(fun() -> Fun(Ctx) end),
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

%%% gen_server callbacks

-spec init([]) -> {ok, #state{}}.
init([]) ->
    logger:set_process_metadata(#{domain => [beamtalk, runtime]}),
    {ok, #state{draining = orphan_monitors()}}.

-spec handle_call(term(), gen_server:from(), #state{}) ->
    {reply, term(), #state{}}.
handle_call({submit, Job, #{wait := Wait} = Ctx}, {Submitter, _}, State) ->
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
    end;
handle_call(queued, _From, #state{queue = Queue} = State) ->
    {reply, [S || #entry{submitter = S} <- queue:to_list(Queue)], State};
handle_call(_Request, _From, State) ->
    {reply, {error, unknown_request}, State}.

-spec handle_cast(term(), #state{}) -> {noreply, #state{}}.
handle_cast(_Msg, State) ->
    {noreply, State}.

-spec handle_info(term(), #state{}) -> {noreply, #state{}}.
handle_info({'DOWN', Mon, process, _Pid, _}, #state{running = {_, Mon}} = State) ->
    %% The wrapper is gone: the edit, recovery included, is over.
    {noreply, start_next(State#state{running = undefined})};
handle_info({'DOWN', Mon, process, _Pid, _}, #state{draining = Draining} = State) ->
    case lists:member(Mon, Draining) of
        true ->
            {noreply, start_next(State#state{draining = lists:delete(Mon, Draining)})};
        false ->
            {noreply, drop_queued(fun(#entry{mon = M}) -> M =:= Mon end, State)}
    end;
handle_info({deadline, Ref}, State) ->
    {noreply, expire(Ref, State)};
handle_info(_Info, State) ->
    {noreply, State}.

%%% Internal

-spec busy(#state{}) -> boolean().
busy(#state{running = Running, draining = Draining, queue = Queue}) ->
    Running =/= undefined orelse Draining =/= [] orelse not queue:is_empty(Queue).

%% Start the oldest queued edit when nothing runs. An entry whose submitter died
%% is normally already gone (its monitor fired); skip one that raced.
-spec start_next(#state{}) -> #state{}.
start_next(#state{running = Running} = State) when Running =/= undefined ->
    State;
start_next(#state{draining = [_ | _]} = State) ->
    State;
start_next(#state{queue = Queue} = State) ->
    case queue:out(Queue) of
        {empty, _} ->
            State;
        {{value, #entry{job = Job, submitter = Submitter} = Entry}, Rest} ->
            cancel_timer(Entry),
            erlang:demonitor(Entry#entry.mon, [flush]),
            case is_process_alive(Submitter) of
                false ->
                    beamtalk_workspace_install_job:untrack_caller(Submitter),
                    start_next(State#state{queue = Rest});
                true ->
                    Wrapper = beamtalk_workspace_install_job:start_wrapper(Job),
                    WMon = erlang:monitor(process, Wrapper),
                    State#state{queue = Rest, running = {Wrapper, WMon}}
            end
    end.

%% Remove the queued entries `Pred` selects: their submitter died. The pending
%% interrupt row of a dead submitter would otherwise stay in the table.
-spec drop_queued(fun((#entry{}) -> boolean()), #state{}) -> #state{}.
drop_queued(Pred, #state{queue = Queue} = State) ->
    {Dropped, Kept} = lists:partition(Pred, queue:to_list(Queue)),
    lists:foreach(
        fun(#entry{submitter = Submitter} = Entry) ->
            cancel_timer(Entry),
            beamtalk_workspace_install_job:untrack_caller(Submitter)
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
        [#entry{submitter = Submitter, ctx = Ctx, mon = Mon, job = #{ref := Ref}} = Entry] ->
            erlang:demonitor(Mon, [flush]),
            Submitter ! {Ref, {refused, busy_error(Ctx)}, []},
            State#state{queue = queue:from_list(queue:to_list(Queue) -- [Entry])};
        [] ->
            State
    end.

-spec start_timer(wait(), beamtalk_workspace_install_job:job()) -> reference() | undefined.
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
