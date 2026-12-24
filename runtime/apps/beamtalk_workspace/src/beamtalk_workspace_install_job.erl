%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_install_job).

%%% **DDD Context:** Workspace Context

-moduledoc """
Run the critical section of an edit in a job its caller cannot kill (ADR 0157,
stage A1a, BT-5923).

An install is a sequence with no transaction: read the stored source, compile,
`code:load_binary/3`, activate, store the class source, write the ChangeLog
entry. The class is live as soon as the load returns, so a caller killed
between the load and the store (`interrupt` and the eval heap limit use
`exit(Worker, kill)`; so do `cancel-tests` and a closing shell) left loaded
code and stored source disagreeing, and the next save of another method
silently dropped the live one.

`beamtalk_workspace_edit_executor` queues edits and starts each in a job built
here (`new_job/2`, `start_wrapper/1`, `await/3`):

* The job is linked to its supervisor only, so it is not killed with the
  eval worker, WebSocket handler or class process that asked for the edit.
* The caller waits on a monitor. If the caller dies, the job carries on and
  its reply is dropped.
* The caller's group leader is snapshotted and handed to the job. No other
  caller state is copied: what the install needs of the caller (its author) is
  an argument its body closes over (ADR 0157). The job collects the ChangeLog
  warnings it queues itself; they come back with the reply and are queued in
  the caller if it is collecting. A raise in the job is raised again in the
  caller.
* The job runs outside the eval heap limit, so it has its own bounds:
  `max_heap_size` on the job (application env `install_job_max_heap_mb` of
  `beamtalk_workspace`, 512 by default, `0` unlimited) and a deadline
  (`install_job_deadline_ms`, five minutes by default, `infinity` for none),
  alongside the compiler server's own 30 s call budget. Either one ends the
  job; the caller gets a structured `#beamtalk_error{}` (kind `load_error`)
  saying so. Both fire after the load may have returned, so such a job can
  leave code and source apart. A watcher process (`wrapper_main/1`, started by
  the caller but linked to nothing) starts the job, monitors it and, when it is
  gone, applies the recovery rule of `beamtalk_workspace_install_journal` (ADR
  0157 stage A1b, BT-5927): a job that died after `code:load_binary/3` is
  rolled forward (activation, source store, ChangeLog), one that died before it
  is discarded. The journal format and the rule live in that module.

A caller that is a class process (a process-bound selector body, BT-5942) runs
the region inline, since a job would call back into it while it waits; an edit
of its own class is refused at once with a structured `load_error`. A caller
that is in an edit already (`in_edit/0`) runs it inline too.

**Interrupt after commit (BT-5928, ADR 0157 owner decision 1(b)).** A job
claims its commit with `claim_commit/0` immediately before `code:load_binary/3`.
`interrupt/1` is what the shell asks about the interrupted worker before it
kills it: a job that has not claimed is cancelled (it raises at its claim, so
nothing is installed), one that has claimed is past the point of no return and
the answer is `committed`, so the interrupt reply can say the edit landed
anyway. The claim and the cancel are one atomic ETS replace, so exactly one wins.
Only a job started under the supervisor is tracked.

With no job supervisor running (a unit test) the region runs inline in the
caller. A job started while the supervisor is restarting runs unsupervised.
""".

-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include_lib("kernel/include/logger.hrl").

-export([
    in_job/0,
    wrapper/0,
    in_edit/0,
    waiting_edit/0,
    mark_edit/0,
    unmark_edit/0,
    is_class_process/0,
    claim_commit/0,
    interrupt/1
]).
%% The pieces `beamtalk_workspace_edit_executor` queues an edit with (ADR 0157
%% A2): it builds the job in the submitter, starts the wrapper itself when the
%% edit's turn comes, and the submitter awaits the reply.
-export([
    refuse_own_class/1,
    new_job/2,
    track_caller/1,
    untrack_caller/1,
    start_wrapper/1,
    start_recovery/2,
    answer_lost/3,
    no_room/0,
    await/3
]).
-export([start_link/1, wrapper_main/1, recovery_main/2, job_main/1]).

-export_type([job/0, outer_edit/0]).

-define(IN_JOB_KEY, '$beamtalk_install_job').
-define(CALLER_KEY, '$beamtalk_install_job_caller').
-define(WRAPPER_KEY, '$beamtalk_install_job_wrapper').
%% In a job that an outer edit waits for: the rows (`?COMMITS`) of the edits around it, as
%% `{Caller, Job}`.
-define(OUTER_ROWS_KEY, '$beamtalk_install_job_outer_rows').
%% Set in a process that runs an edit's body itself, outside a job: a class
%% process the edit executor has granted its slot, or the wrapper finishing a
%% dead job's install.
-define(EDIT_KEY, '$beamtalk_edit_slot').
%% One row per running job, keyed by its caller: `{Caller, Job, pending |
%% committed | cancelled}`. Owned by `beamtalk_workspace_install_job_sup`.
-define(COMMITS, beamtalk_install_job_commits).
-define(DEFAULT_MAX_HEAP_MB, 512).
-define(DEFAULT_DEADLINE_MS, 300000).
-define(CHECK_SOURCE_HINT,
    <<"If the class had already loaded, its source may not have been stored; check it before editing it again.">>
).
-define(ROLLED_FORWARD_HINT,
    <<"The class had already loaded, so the edit was completed by recovery: it is live, its source is stored and it is in the ChangeLog.">>
).

-type job() :: #{
    caller := pid(),
    wrapper => pid(),
    ref := reference(),
    fun_ := fun(() -> term()),
    %% What a failure message calls the edit: the classes it touches, or a file.
    subject := [binary()],
    group_leader := pid(),
    max_heap_mb := non_neg_integer(),
    deadline := timeout(),
    %% The edit that waits for this one (`waiting_edit/0`).
    outer := outer_edit() | none
}.
-type outer_edit() :: #{pid := pid(), rows := [commit_row()]}.
%% The row of one job in `?COMMITS`. The caller alone does not name it: once that job is over,
%% the row under the caller is that of its next edit.
-type commit_row() :: {Caller :: pid(), Job :: pid()}.

%%% Public API

-doc "Whether the calling process is an install job.".
-spec in_job() -> boolean().
in_job() ->
    erlang:get(?IN_JOB_KEY) =:= true.

-doc "The process that watches the calling install job and recovers what it leaves.".
-spec wrapper() -> pid().
wrapper() ->
    erlang:get(?WRAPPER_KEY).

-doc """
Whether the calling process already runs inside an edit of the single writer
(`beamtalk_workspace_edit_executor`): an install job, or a process that holds the
executor's slot itself (`mark_edit/0`). An edit it submits runs inline, since
queuing it would wait for the edit the process is part of.
""".
-spec in_edit() -> boolean().
in_edit() ->
    in_job() orelse erlang:get(?EDIT_KEY) =:= true.

-doc """
The edit that waits for the calling process, or `none` (BT-6714). A constructor owner that runs
a constructor for an edit is such a process, also through another class's constructor. `pid` is
the process the edit executor knows that edit by, and `rows` are those an interrupt of it
cancels (`interrupt/1`).

The callers can form a circle: two classes whose constructors make each other wait until one call
times out, and then each owner is the other's caller. No edit waits in a circle.
""".
-spec waiting_edit() -> outer_edit() | none.
waiting_edit() ->
    waiting_edit(beamtalk_class_session:dispatch_caller_pid(), []).

-spec waiting_edit(pid() | undefined, [pid()]) -> outer_edit() | none.
waiting_edit(Pid, Seen) when is_pid(Pid), node(Pid) =:= node() ->
    %% One read: the process can die at any time.
    Keys = [?IN_JOB_KEY, ?EDIT_KEY, ?CALLER_KEY, ?WRAPPER_KEY, ?OUTER_ROWS_KEY],
    case erlang:process_info(Pid, [{dictionary, Key} || Key <- Keys]) of
        undefined ->
            none;
        Held ->
            case [Value || {_, Value} <- Held] of
                [true, _, Caller, Wrapper, OuterRows] ->
                    #{pid => Wrapper, rows => [{Caller, Pid} | OuterRows]};
                [_, true | _] ->
                    #{pid => Pid, rows => []};
                _ ->
                    case lists:member(Pid, Seen) of
                        true ->
                            none;
                        false ->
                            Caller = beamtalk_class_session:dispatch_caller_pid(Pid),
                            waiting_edit(Caller, [Pid | Seen])
                    end
            end
    end;
waiting_edit(_, _) ->
    none.

-doc "Mark the calling process as running an edit's body (see `in_edit/0`).".
-spec mark_edit() -> ok.
mark_edit() ->
    _ = erlang:put(?EDIT_KEY, true),
    ok.

-doc "Undo `mark_edit/0`.".
-spec unmark_edit() -> ok.
unmark_edit() ->
    _ = erlang:erase(?EDIT_KEY),
    ok.

-doc """
Claim the commit of the job the caller runs in: call it immediately before
`code:load_binary/3`. Answers `ok` outside a job, and for a job that already
claimed (a module of several classes loads more than once). Raises
`install_interrupted` when the caller was interrupted before the claim, so the
install stops with nothing loaded. A job that an outer edit waits for claims that edit's
commit first: to interrupt the outer edit cancels both, or neither.
""".
-spec claim_commit() -> ok.
claim_commit() ->
    case in_job() andalso ets:whereis(?COMMITS) =/= undefined of
        false ->
            ok;
        true ->
            lists:foreach(
                fun claim_commit/1,
                lists:reverse([{erlang:get(?CALLER_KEY), self()} | erlang:get(?OUTER_ROWS_KEY)])
            )
    end.

%% Only the row of that job: its caller may have gone on to another edit.
-spec claim_commit(commit_row()) -> ok.
claim_commit({Caller, Job}) ->
    Spec = [{{Caller, Job, pending}, [], [{{{const, Caller}, {const, Job}, committed}}]}],
    case ets:select_replace(?COMMITS, Spec) of
        1 ->
            ok;
        0 ->
            case ets:lookup(?COMMITS, Caller) of
                [{Caller, Job, cancelled}] -> erlang:error(install_interrupted);
                _ -> ok
            end
    end.

-doc """
Interrupt the install job `Caller` is waiting on. `cancelled`: the job had not
claimed its commit and will install nothing. `committed`: it had, so the edit
lands despite the interrupt. `none`: `Caller` waits on no tracked job.
""".
-spec interrupt(pid()) -> cancelled | committed | none.
interrupt(Caller) ->
    case ets:whereis(?COMMITS) of
        undefined ->
            none;
        _ ->
            Spec = [{{Caller, '$2', pending}, [], [{{{const, Caller}, '$2', cancelled}}]}],
            case ets:select_replace(?COMMITS, Spec) of
                1 ->
                    cancelled;
                0 ->
                    case ets:lookup(?COMMITS, Caller) of
                        [{Caller, _Job, committed}] ->
                            %% The wrapper drops the row once it has replied, so a
                            %% row that is still here is an edit that has landed.
                            committed;
                        _ ->
                            none
                    end
            end
    end.

%%% Job process

-doc false.
-spec start_link(job()) -> {ok, pid()}.
start_link(Job) ->
    {ok, proc_lib:spawn_link(?MODULE, job_main, [Job])}.

-doc false.
%% The process that watches a job (ADR 0157, A1b). Started by the caller but
%% linked to nothing, so killing the caller does not stop it; it starts the job
%% under the supervisor, outlives it, forwards its reply, and when the job is
%% gone applies the journal's recovery rule to what the job left. A job that
%% dies after the load is therefore rolled forward whether or not its caller is
%% alive.
-spec wrapper_main(job()) -> ok.
wrapper_main(#{caller := Caller, ref := Ref} = Job) ->
    %% The journal table belongs to the job supervisor (heir: the workspace
    %% supervisor). Without one there is no journal: a table owned by this
    %% short-lived process would vanish under later jobs.
    case beamtalk_late_spawn:attempt(fun() -> start_job(Job#{wrapper => self()}) end) of
        {ok, JobPid} ->
            watch_job(JobPid, Job);
        system_limit ->
            untrack_caller(Caller),
            Caller ! {Ref, no_room(), []},
            ok
    end.

-spec watch_job(pid(), job()) -> ok.
watch_job(JobPid, #{caller := Caller, ref := Ref} = Job) ->
    Mon = erlang:monitor(process, JobPid),
    Reply =
        receive
            {job_result, Ref, Result, Warnings} ->
                erlang:demonitor(Mon, [flush]),
                {result, Result, Warnings};
            {'DOWN', Mon, process, JobPid, Reason} ->
                %% The job's reply is sent before it exits (same sender: ordered).
                {died, Reason}
        end,
    Outcomes = recover_job(JobPid, Job),
    Caller ! forward(Ref, Reply, Outcomes),
    %% After the reply: an interrupt in between still finds the committed row.
    untrack_job(Caller, JobPid),
    ok.

-spec forward(reference(), {result, term(), [binary()]} | {died, term()}, [term()]) ->
    {reference(), term(), [binary()]}.
forward(Ref, {result, {raised, Class, Reason, _Stack} = Raised, Warnings}, Outcomes) ->
    %% A job that raised after the load and was rolled forward: say so, rather
    %% than hand the caller a failure for an edit that is live.
    case lists:member(rolled_forward, Outcomes) of
        true -> {Ref, {died, {raised, Class, Reason}, Outcomes}, []};
        false -> {Ref, Raised, Warnings}
    end;
forward(Ref, {result, Result, Warnings}, _Outcomes) ->
    {Ref, Result, Warnings};
forward(Ref, {died, Reason}, Outcomes) ->
    {Ref, {died, Reason, Outcomes}, []}.

-doc false.
%% The wrapper's last part, without the wrapper (`start_recovery/2`).
-spec recovery_main(job() | undefined, term()) -> ok.
recovery_main(undefined, _Reason) ->
    _ = recover_all(erlang:group_leader()),
    ok;
recovery_main(#{group_leader := GroupLeader} = Job, Reason) ->
    answer_lost(Job, Reason, recover_all(GroupLeader)).

-spec recover_all(pid()) -> [term()].
recover_all(GroupLeader) ->
    Owners = beamtalk_workspace_install_journal:adopt(),
    lists:append([recover_job(Owner, #{group_leader => GroupLeader}) || Owner <- Owners]).

-doc """
Tell the caller of `Job` that its wrapper was killed (`Reason`), and what the recovery of
the job came to.
""".
-spec answer_lost(job(), term(), [term()]) -> ok.
answer_lost(#{caller := Caller, ref := Ref}, Reason, Outcomes) ->
    untrack_caller(Caller),
    Caller ! forward(Ref, {died, {wrapper, Reason}}, Outcomes),
    ok.

%% Run the journal's rule for what `JobPid` left, as the caller of the job did:
%% same group leader, so its output goes where the caller's would. The author of
%% a ChangeLog entry the rule writes is not restored here: the journal's `emit`
%% funs close over it. The job may also have finished by raising half-way
%% through an install; the rule finishes that the same way.
-spec recover_job(pid(), #{group_leader := pid(), _ => _}) -> [term()].
recover_job(JobPid, #{group_leader := GroupLeader}) ->
    case beamtalk_workspace_install_journal:has_entries(JobPid) of
        false ->
            [];
        true ->
            logger:set_process_metadata(#{domain => [beamtalk, runtime]}),
            erlang:group_leader(GroupLeader, self()),
            %% The wrapper still holds the edit's slot: what recovery installs
            %% runs here, not in a queued edit.
            ok = mark_edit(),
            beamtalk_workspace_install_journal:recover(JobPid)
    end.

-doc false.
-spec job_main(job()) -> ok.
job_main(
    #{
        caller := Caller,
        wrapper := Wrapper,
        ref := Ref,
        fun_ := Fun,
        group_leader := GroupLeader,
        max_heap_mb := HeapMb,
        deadline := Deadline,
        outer := Outer
    }
) ->
    logger:set_process_metadata(#{domain => [beamtalk, runtime]}),
    ok = limit_heap(HeapMb),
    erlang:group_leader(GroupLeader, self()),
    erlang:put(?IN_JOB_KEY, true),
    erlang:put(?WRAPPER_KEY, Wrapper),
    %% The job collects the ChangeLog warnings it queues for the caller (its own
    %% marker, not a copy of the caller's); `await/3` hands them to the caller
    %% only if the caller is collecting.
    ok = beamtalk_refactor_support:begin_changelog_warnings(),
    erlang:put(?CALLER_KEY, Caller),
    erlang:put(?OUTER_ROWS_KEY, outer_rows(Outer)),
    track(Caller),
    Result =
        case beamtalk_late_spawn:attempt(fun() -> start_watchdog(Deadline) end) of
            {ok, ok} ->
                try
                    {ok, Fun()}
                catch
                    Class:Reason:Stack -> {raised, Class, Reason, Stack}
                end;
            system_limit ->
                no_room()
        end,
    Wrapper ! {job_result, Ref, Result, beamtalk_refactor_support:end_changelog_warnings()},
    ok.

%%% Internal

-doc """
Record `Caller`'s job as pending, before it starts (or is even admitted to the
edit queue), so an `interrupt` that arrives meanwhile already finds it and
cancels it.
""".
-spec track_caller(pid()) -> ok.
track_caller(Caller) ->
    case ets:whereis(?COMMITS) of
        undefined ->
            ok;
        _ ->
            ets:insert(?COMMITS, {Caller, starting, pending}),
            ok
    end.

%% The job fills in its own pid, for `interrupt/1`'s liveness check.
-spec track(pid()) -> ok.
track(Caller) ->
    case ets:whereis(?COMMITS) of
        undefined ->
            ok;
        _ ->
            ets:update_element(?COMMITS, Caller, {2, self()}),
            ok
    end.

%% Only this job's row: a newer job of the same caller owns its own. A row a job
%% left in `starting` (it died before `track/1`) is not touched here, so it can
%% never be a newer job's: the caller's next job overwrites it.
-spec untrack_job(pid(), pid()) -> ok.
untrack_job(Caller, JobPid) ->
    case ets:whereis(?COMMITS) of
        undefined ->
            ok;
        _ ->
            ets:match_delete(?COMMITS, {Caller, JobPid, '_'}),
            ok
    end.

-doc "Drop `Caller`'s pending row (an edit that will never start).".
-spec untrack_caller(pid()) -> ok.
untrack_caller(Caller) ->
    case ets:whereis(?COMMITS) of
        undefined ->
            ok;
        _ ->
            ets:delete(?COMMITS, Caller),
            ok
    end.

%% The caller is a class gen_server: code a process-bound selector (`new`,
%% `spawn`, ...) runs there. A job it waits for would call back into it (the
%% class's own name, module and hot reload are answered by that process), so the
%% region runs in the class process itself (ADR 0157, "Re-entrant edits", case
%% 1; BT-5942). With the executor running it first takes the executor's slot.
-doc "Whether the calling process is a class gen_server.".
-spec is_class_process() -> boolean().
is_class_process() ->
    own_class_name() =/= undefined.

-spec own_class_name() -> atom() | undefined.
own_class_name() ->
    case beamtalk_class_registry:class_name_for_pid(self()) of
        {ok, Name} -> Name;
        not_found -> undefined
    end.

%% An edit of the calling class process's own class (or of a class sharing its
%% module) cannot run: the install stops, reloads or asks the very process that
%% is running it. Refuse it at once, before anything changes, so it is a
%% structured error and not a wait for a timeout (BT-5942).
-doc """
Raise a structured `load_error` when `Keys` name the class whose process the
caller is (BT-5942); `ok` for every other caller.
""".
-spec refuse_own_class([binary()]) -> ok.
refuse_own_class(Keys) ->
    case own_class_name() of
        undefined ->
            ok;
        Name ->
            case lists:member(beamtalk_workspace_edit_executor:key(Name), Keys) of
                false -> ok;
                true -> beamtalk_error:raise(own_class_edit_error(Name))
            end
    end.

-spec own_class_edit_error(atom()) -> #beamtalk_error{}.
own_class_edit_error(Name) ->
    Error0 = beamtalk_error:new(load_error, Name),
    Error1 = beamtalk_error:with_message(
        Error0,
        iolist_to_binary([
            <<"Class ">>,
            atom_to_binary(Name, utf8),
            <<" cannot be edited from its own class process">>
        ])
    ),
    beamtalk_error:with_hint(
        Error1,
        <<"Nothing changed. Make the edit from outside the class's process-bound methods (new, spawn, startLink, ...), for example from the REPL or a request.">>
    ).

-doc """
The job record for running `Fun` on behalf of the calling process: its
group leader snapshotted, its bounds read. Nothing is started. `Subject` names
what the edit is of (its classes, or the file it reloads) in the error of a job
that dies; `[]` when that is not known.
""".
-spec new_job([binary()], fun(() -> term())) -> job().
new_job(Subject, Fun) ->
    #{
        subject => Subject,
        caller => self(),
        ref => make_ref(),
        fun_ => Fun,
        group_leader => erlang:group_leader(),
        max_heap_mb => env(install_job_max_heap_mb, ?DEFAULT_MAX_HEAP_MB),
        deadline => env_deadline(),
        outer => waiting_edit()
    }.

-spec outer_rows(outer_edit() | none) -> [commit_row()].
outer_rows(#{rows := Rows}) -> Rows;
outer_rows(none) -> [].

-doc """
Start the unlinked wrapper that runs `Job` and recovers it if it dies. Its exit
with reason `normal` means the edit is over, recovery included, and answered. The
caller of `new_job/2` (or the process queueing it) starts it, and gets a monitor on
it that sees every exit; the reply goes to the job's caller.
""".
-spec start_wrapper(job()) -> {pid(), reference()}.
start_wrapper(Job) ->
    proc_lib:spawn_opt(?MODULE, wrapper_main, [Job], [monitor]).

-doc """
Finish `Job` once its wrapper was killed (`Reason`) and nothing sees to its journal
entries any more: an unlinked process, monitored as in `start_wrapper/1`, that recovers
what dead jobs left in the journal and answers the job's caller. It can be started again
if it is killed too. `undefined`: for a restarted executor, with no caller to answer.
""".
-spec start_recovery(job() | undefined, term()) -> {pid(), reference()}.
start_recovery(Job, Reason) ->
    proc_lib:spawn_opt(?MODULE, recovery_main, [Job, Reason], [monitor]).

-doc """
The answer to an edit that never ran because the node is at its process limit
(BT-6917): it needs its wrapper, its job and the job's watchdog.
""".
-spec no_room() -> {refused, #beamtalk_error{}}.
no_room() ->
    {refused, beamtalk_late_spawn:no_room_error('Workspace', edit)}.

-doc """
Wait, in the job's caller, for the reply of `Job`. `Mon` monitors `Pid`, whatever
the caller waits on: the wrapper, or the edit executor that has queued the job.
Answers `{done, Value}` (the ChangeLog warnings the job queued are queued here
first) and re-raises what the job raised. `{refused, Error}` is an edit that never
ran: refused by the executor, or by the wrapper or the job for want of a process
(`no_room/0`). `Pid` going down before any reply raises a
structured error: for a wrapper, that the edit stopped; for the executor, that
the queue stopped.
""".
-spec await(job(), reference(), pid()) -> {done, term()} | {refused, #beamtalk_error{}}.
await(#{ref := Ref} = Job, Mon, Pid) ->
    receive
        {Ref, {refused, Error}, _} ->
            erlang:demonitor(Mon, [flush]),
            untrack_caller(self()),
            {refused, Error};
        {Ref, {died, Reason, Outcomes}, _} ->
            erlang:demonitor(Mon, [flush]),
            erlang:error(job_died_error(Job, Reason, Outcomes));
        {Ref, Result, Warnings} ->
            erlang:demonitor(Mon, [flush]),
            ok = beamtalk_refactor_support:requeue_changelog_warnings(Warnings),
            case Result of
                {ok, Value} -> {done, Value};
                {raised, Class, Reason, Stack} -> erlang:raise(Class, Reason, Stack)
            end;
        {'DOWN', Mon, process, Pid, Reason} ->
            untrack_caller(self()),
            erlang:error(job_died_error(Job, Reason, []))
    end.

-spec start_job(job()) -> pid().
start_job(Job) ->
    %% The supervisor can be down between the check and the call (its restart
    %% gap), or refuse the child: nothing has started then, so start the job
    %% unsupervised rather than crash the caller with a bare `badmatch`.
    try beamtalk_workspace_install_job_sup:start_job(Job) of
        {ok, Pid} ->
            Pid;
        _Refused ->
            {ok, Pid} = start_link_detached(Job),
            Pid
    catch
        exit:_ ->
            {ok, Pid} = start_link_detached(Job),
            Pid
    end.

%% No job supervisor (a unit test): an unlinked job, so the kill still cannot reach it.
-spec start_link_detached(job()) -> {ok, pid()}.
start_link_detached(Job) ->
    {ok, proc_lib:spawn(?MODULE, job_main, [Job])}.

%% Kill the job at its deadline. A separate process, not a timer message the
%% busy job cannot read; it ends when the job does. The exit reason is the
%% caller's evidence that the deadline, not memory, ended the job.
-spec start_watchdog(timeout()) -> ok.
start_watchdog(infinity) ->
    ok;
start_watchdog(Deadline) ->
    Job = self(),
    _ = spawn(fun() ->
        Mon = erlang:monitor(process, Job),
        receive
            {'DOWN', Mon, process, Job, _} -> ok
        after Deadline ->
            exit(Job, {install_job_deadline, Deadline})
        end
    end),
    ok.

-spec limit_heap(non_neg_integer()) -> ok.
limit_heap(0) ->
    ok;
limit_heap(Mb) ->
    Words = Mb * 1024 * 1024 div erlang:system_info(wordsize),
    _ = erlang:process_flag(max_heap_size, #{size => Words, kill => true, error_logger => true}),
    ok.

-spec env(atom(), non_neg_integer()) -> non_neg_integer().
env(Key, Default) ->
    case application:get_env(beamtalk_workspace, Key) of
        {ok, N} when is_integer(N), N >= 0 -> N;
        _ -> Default
    end.

-spec env_deadline() -> timeout().
env_deadline() ->
    case application:get_env(beamtalk_workspace, install_job_deadline_ms) of
        {ok, infinity} -> infinity;
        {ok, N} when is_integer(N), N > 0 -> N;
        _ -> ?DEFAULT_DEADLINE_MS
    end.

-spec job_died_error(job(), term(), [term()]) -> #beamtalk_error{}.
job_died_error(Job, Reason, Outcomes) ->
    Error = job_died_error(Job, Reason),
    case lists:member(rolled_forward, Outcomes) of
        true ->
            beamtalk_error:with_hint(Error, ?ROLLED_FORWARD_HINT);
        false ->
            Error
    end.

-spec job_died_error(job(), term()) -> #beamtalk_error{}.
job_died_error(Job, {install_job_deadline, Ms}) ->
    error_with(
        iolist_to_binary([
            edit_of(Job),
            <<" did not finish within ">>,
            integer_to_binary(Ms),
            <<" ms and was stopped">>
        ]),
        ?CHECK_SOURCE_HINT
    );
job_died_error(#{max_heap_mb := Mb} = Job, killed) when Mb > 0 ->
    error_with(
        iolist_to_binary([
            edit_of(Job),
            <<" was killed, most likely for needing more than the ">>,
            integer_to_binary(Mb),
            <<" MB of memory an edit may use (install_job_max_heap_mb)">>
        ]),
        iolist_to_binary([
            <<"To raise the limit in this workspace: `Erlang application set_env: #beamtalk_workspace par: #install_job_max_heap_mb val: ">>,
            integer_to_binary(2 * Mb),
            <<"`. ">>,
            ?CHECK_SOURCE_HINT
        ])
    );
job_died_error(Job, {wrapper, _}) ->
    %% Only the job's watcher is known to have died; the job itself may have finished.
    error_with(
        iolist_to_binary([
            edit_of(Job),
            <<" lost the process that reports its result">>
        ]),
        <<"It is not known whether the edit succeeded. ", ?CHECK_SOURCE_HINT/binary>>
    );
job_died_error(Job, Reason) ->
    error_with(
        iolist_to_binary([
            edit_of(Job),
            <<" stopped before it finished: ">>,
            io_lib:format("~0p", [beamtalk_value_redaction:redact(Reason)])
        ]),
        ?CHECK_SOURCE_HINT
    ).

-spec edit_of(job()) -> iodata().
edit_of(#{subject := []}) ->
    <<"The edit">>;
edit_of(#{subject := Subject}) ->
    [<<"The edit of ">>, lists:join(<<", ">>, Subject)].

-spec error_with(binary(), binary()) -> #beamtalk_error{}.
error_with(Message, Hint) ->
    beamtalk_error:with_hint(
        beamtalk_error:with_message(beamtalk_error:new(load_error, 'Workspace'), Message), Hint
    ).
