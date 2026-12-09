%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_install_job).

%%% **DDD Context:** Workspace Context

-moduledoc """
Run the class-locked critical section of an edit in a job its caller cannot
kill (ADR 0157, stage A1a, BT-5923).

An install is a sequence with no transaction: read the stored source, compile,
`code:load_binary/3`, activate, store the class source, write the ChangeLog
entry. The class is live as soon as the load returns, so a caller killed
between the load and the store (`interrupt` and the eval heap limit use
`exit(Worker, kill)`; so do `cancel-tests` and a closing shell) left loaded
code and stored source disagreeing, and the next save of another method
silently dropped the live one.

`with_classes/2`, `with_available/2`, `with_discovered/2` and
`with_discovered_payload/2` are the class-lock entry points of
`beamtalk_workspace_class_lock` with the whole of the locked region, lock
acquisition included, run in a job started by
`beamtalk_workspace_install_job_sup`:

* The job is linked to its supervisor only, so it is not killed with the
  eval worker, WebSocket handler or class process that asked for the edit. The
  class lock holder is the job.
* The caller waits on a monitor. If the caller dies, the job carries on and
  its reply is dropped.
* The caller context the install reads (author stamp, session metadata,
  propagated author, ChangeLog-warning collection) and its group leader are
  snapshotted in the caller and handed to the job (`context_keys/0`); the
  warnings the job queued come back with the reply and are queued in the
  caller. A raise in the job is raised again in the caller, so the
  `{class_lock_busy, Key}` protocol of the lock module is unchanged.
* The job runs outside the eval heap limit, so it has its own bounds:
  `max_heap_size` on the job (application env `install_job_max_heap_mb` of
  `beamtalk_workspace`, 512 by default, `0` unlimited) and a deadline
  (`install_job_deadline_ms`, five minutes by default, `infinity` for none),
  alongside the compiler server's own 30 s call budget. Either one ends the
  job and releases the class lock; the caller gets a structured
  `#beamtalk_error{}` (kind `load_error`) saying so. Both fire after the load
  may have returned, so such a job can leave code and source apart. A
  watcher process (`wrapper_main/1`, started by the caller but linked to
  nothing) starts the job, monitors it and, when it is gone, applies the
  recovery rule of `beamtalk_workspace_install_journal` (ADR 0157 stage A1b,
  BT-5927): a job that died after `code:load_binary/3` is rolled forward
  (activation, source store, ChangeLog), one that died before it is
  discarded. The journal format and the rule live in that module.

A caller that is a class process (a process-bound selector body, BT-5942) runs
the region inline too, since a job would call back into it while it waits; an
edit of its own class is refused at once with a structured `load_error`.

**Interrupt after commit (BT-5928, ADR 0157 owner decision 1(b)).** A job
claims its commit with `claim_commit/0` immediately before `code:load_binary/3`.
`interrupt/1` is what the shell asks about the interrupted worker before it
kills it: a job that has not claimed is cancelled (it raises at its claim, so
nothing is installed), one that has claimed is past the point of no return and
the answer is `committed`, so the interrupt reply can say the edit landed
anyway. The claim and the cancel are one atomic ETS replace, so exactly one wins.
Only a job started under the supervisor is tracked.

A caller that already holds class locks (a nested edit inside a job, or a
test holding a lock), holds a shared lock (`with_free/3`), or runs in a job
already, runs the region inline: the lock module keys re-entry and its
ordering rules on the calling process. With no class lock server running (a
unit test, or a node without the workspace supervisor) the region also runs
inline, as `beamtalk_workspace_class_lock` does. When the job supervisor is
not running but the lock server is, the job is started unsupervised.
""".

-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include_lib("kernel/include/logger.hrl").

-export([
    with_classes/2,
    with_available/2,
    with_discovered/2,
    with_discovered_payload/2,
    run/1,
    in_job/0,
    context_keys/0,
    claim_commit/0,
    interrupt/1
]).
%% The pieces `beamtalk_workspace_edit_executor` queues an edit with (ADR 0157
%% A2): it builds the job in the submitter, starts the wrapper itself when the
%% edit's turn comes, and the submitter awaits the reply as `run/1` does.
-export([
    inline/0,
    refuse_own_class/1,
    new_job/1,
    track_caller/1,
    untrack_caller/1,
    start_wrapper/1,
    await/3
]).
-export([start_link/1, wrapper_main/1, job_main/1]).

-export_type([job/0]).

-define(IN_JOB_KEY, '$beamtalk_install_job').
-define(CALLER_KEY, '$beamtalk_install_job_caller').
%% One row per running job, keyed by its caller: `{Caller, Job, pending |
%% committed | cancelled}`. Owned by `beamtalk_workspace_install_job_sup`.
-define(COMMITS, beamtalk_install_job_commits).
-define(WARNINGS_KEY, '$beamtalk_changelog_warnings').
-define(DEFAULT_MAX_HEAP_MB, 512).
-define(DEFAULT_DEADLINE_MS, 300000).
-define(ROLLED_FORWARD_HINT,
    <<"The class had already loaded, so the edit was completed by recovery: it is live, its source is stored and it is in the ChangeLog.">>
).

%% The caller state the install reads (ADR 0157, "Caller context, passed
%% explicitly"): author stamp and kind, session metadata and id, the author an
%% actor message or `fork` carried in, and whether the caller is collecting
%% ChangeLog warnings. The one list; `beamtalk_refactor_support` owns the
%% reads.
-define(CONTEXT_KEYS, [
    '$beamtalk_author',
    '$beamtalk_author_kind',
    beamtalk_session_meta,
    beamtalk_session_id,
    '$beamtalk_propagated_author',
    '$beamtalk_changelog_eval'
]).

-type job() :: #{
    caller := pid(),
    wrapper => pid(),
    ref := reference(),
    fun_ := fun(() -> term()),
    context := [{term(), term()}],
    group_leader := pid(),
    max_heap_mb := non_neg_integer(),
    deadline := timeout()
}.

%%% Public API

-doc "The process-dictionary keys copied from the caller into a job.".
-spec context_keys() -> [term()].
context_keys() -> ?CONTEXT_KEYS.

-doc "Whether the calling process is an install job.".
-spec in_job() -> boolean().
in_job() ->
    erlang:get(?IN_JOB_KEY) =:= true.

-doc "`beamtalk_workspace_class_lock:with_classes/2`, run in a job.".
-spec with_classes([binary() | atom() | string()], fun(() -> T)) -> T.
with_classes(ClassNames, Fun) ->
    ok = refuse_own_class([beamtalk_workspace_edit_executor:key(N) || N <- ClassNames]),
    run(fun() -> beamtalk_workspace_class_lock:with_classes(ClassNames, Fun) end).

-doc "`beamtalk_workspace_class_lock:with_available/2`, run in a job.".
-spec with_available([binary() | atom() | string()], fun(() -> T)) -> T.
with_available(ClassNames, Fun) ->
    ok = refuse_own_class([beamtalk_workspace_edit_executor:key(N) || N <- ClassNames]),
    run(fun() -> beamtalk_workspace_class_lock:with_available(ClassNames, Fun) end).

-doc "`beamtalk_workspace_class_lock:with_discovered/2`, run in a job.".
-spec with_discovered(fun(() -> [binary() | atom()]), fun(([binary()]) -> T)) -> T.
with_discovered(Discover, Fun) ->
    run(fun() ->
        beamtalk_workspace_class_lock:with_discovered(Discover, fun(Keys) ->
            ok = refuse_own_class(Keys),
            Fun(Keys)
        end)
    end).

-doc "`beamtalk_workspace_class_lock:with_discovered_payload/2`, run in a job.".
-spec with_discovered_payload(
    fun(() -> {[binary() | atom()], P}), fun(([binary()], P) -> T)
) -> T.
with_discovered_payload(Discover, Fun) ->
    run(fun() ->
        beamtalk_workspace_class_lock:with_discovered_payload(Discover, fun(Keys, Payload) ->
            ok = refuse_own_class(Keys),
            Fun(Keys, Payload)
        end)
    end).

-doc """
Run `Fun` in an install job and answer its result, or re-raise what it raised.
Runs `Fun` inline when the caller cannot hand its lock context to another
process (see the module doc). Raises a structured `#beamtalk_error{}` when the
job dies without answering (memory bound, deadline, killed).
""".
-spec run(fun(() -> T)) -> T.
run(Fun) ->
    case inline() of
        true -> Fun();
        false -> run_in_job(Fun)
    end.

-doc """
Claim the commit of the job the caller runs in: call it immediately before
`code:load_binary/3`. Answers `ok` outside a job, and for a job that already
claimed (a module of several classes loads more than once). Raises
`install_interrupted` when the caller was interrupted before the claim, so the
install stops with nothing loaded.
""".
-spec claim_commit() -> ok.
claim_commit() ->
    case in_job() andalso ets:whereis(?COMMITS) =/= undefined of
        false ->
            ok;
        true ->
            Caller = erlang:get(?CALLER_KEY),
            Spec = [{{Caller, '$2', pending}, [], [{{{const, Caller}, '$2', committed}}]}],
            case ets:select_replace(?COMMITS, Spec) of
                1 -> ok;
                0 -> claimed_or_cancelled()
            end
    end.

-spec claimed_or_cancelled() -> ok.
claimed_or_cancelled() ->
    case erlang:get(?CALLER_KEY) of
        undefined ->
            ok;
        Caller ->
            case ets:lookup(?COMMITS, Caller) of
                [{Caller, _, cancelled}] -> erlang:error(install_interrupted);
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
    JobPid = start_job(Job#{wrapper => self()}),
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

%% Run the journal's rule for what `JobPid` left, as the caller of the job did:
%% same group leader and context, so an author-stamped ChangeLog entry is
%% written under the same author. The job may also have finished by raising
%% half-way through an install; the rule finishes that the same way.
-spec recover_job(pid(), job()) -> [term()].
recover_job(JobPid, #{context := Context, group_leader := GroupLeader}) ->
    case beamtalk_workspace_install_journal:has_entries(JobPid) of
        false ->
            [];
        true ->
            logger:set_process_metadata(#{domain => [beamtalk, runtime]}),
            erlang:group_leader(GroupLeader, self()),
            lists:foreach(fun({K, V}) -> erlang:put(K, V) end, Context),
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
        context := Context,
        group_leader := GroupLeader,
        max_heap_mb := HeapMb,
        deadline := Deadline
    }
) ->
    logger:set_process_metadata(#{domain => [beamtalk, runtime]}),
    ok = limit_heap(HeapMb),
    erlang:group_leader(GroupLeader, self()),
    lists:foreach(fun({K, V}) -> erlang:put(K, V) end, Context),
    erlang:put(?IN_JOB_KEY, true),
    erlang:put(?CALLER_KEY, Caller),
    track(Caller),
    ok = start_watchdog(Deadline),
    Result =
        try
            {ok, Fun()}
        catch
            Class:Reason:Stack -> {raised, Class, Reason, Stack}
        end,
    Wrapper ! {job_result, Ref, Result, take_warnings()},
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

-doc """
Whether the calling process must run an edit's region itself, in its own
process, instead of handing it to a job (or to the edit executor's queue): it is
a job already, a class process, holds class locks, or no class lock server runs.
""".
-spec inline() -> boolean().
inline() ->
    in_job() orelse
        is_class_process() orelse
        whereis(beamtalk_workspace_class_lock) =:= undefined orelse
        beamtalk_workspace_class_lock:held() =/= [] orelse
        beamtalk_workspace_class_lock:held_shared() =/= [].

%% The caller is a class gen_server: code a process-bound selector (`new`,
%% `spawn`, ...) runs there. A job it waits for would call back into it (the
%% class's own name, module and hot reload are answered by that process), so the
%% region runs in the class process itself, which then holds the locks as the
%% job would (ADR 0157, "Re-entrant edits", case 1; BT-5942).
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

-spec run_in_job(fun(() -> T)) -> T.
run_in_job(Fun) ->
    Job = new_job(Fun),
    track_caller(self()),
    Pid = start_wrapper(Job),
    {done, Value} = await(Job, erlang:monitor(process, Pid), Pid),
    Value.

-doc """
The job record for running `Fun` on behalf of the calling process: its context
and group leader snapshotted, its bounds read. Nothing is started.
""".
-spec new_job(fun(() -> term())) -> job().
new_job(Fun) ->
    #{
        caller => self(),
        ref => make_ref(),
        fun_ => Fun,
        context => snapshot_context(),
        group_leader => erlang:group_leader(),
        max_heap_mb => env(install_job_max_heap_mb, ?DEFAULT_MAX_HEAP_MB),
        deadline => env_deadline()
    }.

-doc """
Start the unlinked wrapper that runs `Job` and recovers it if it dies. Its exit
means the edit is over, recovery included. The caller of `new_job/1` (or the
process queueing it) starts it; the reply goes to the job's caller.
""".
-spec start_wrapper(job()) -> pid().
start_wrapper(Job) ->
    proc_lib:spawn(?MODULE, wrapper_main, [Job]).

-doc """
Wait, in the job's caller, for the reply of `Job`. `Mon` monitors `Pid`, whatever
the caller waits on: the wrapper, or the edit executor that has queued the job.
Answers `{done, Value}` (the ChangeLog warnings the job queued are queued here
first) and re-raises what the job raised. `{refused, Error}` is the executor
refusing an edit it never started. `Pid` going down before any reply raises a
structured error: for a wrapper, that the edit stopped; for the executor, that
the queue stopped.
""".
-spec await(job(), reference(), pid()) -> {done, term()} | {refused, #beamtalk_error{}}.
await(#{ref := Ref}, Mon, Pid) ->
    receive
        {Ref, {refused, Error}, _} ->
            erlang:demonitor(Mon, [flush]),
            untrack_caller(self()),
            {refused, Error};
        {Ref, {died, Reason, Outcomes}, _} ->
            erlang:demonitor(Mon, [flush]),
            erlang:error(job_died_error(Reason, Outcomes));
        {Ref, Result, Warnings} ->
            erlang:demonitor(Mon, [flush]),
            requeue_warnings(Warnings),
            case Result of
                {ok, Value} -> {done, Value};
                {raised, Class, Reason, Stack} -> erlang:raise(Class, Reason, Stack)
            end;
        {'DOWN', Mon, process, Pid, Reason} ->
            untrack_caller(self()),
            erlang:error(job_died_error(Reason, []))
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

%% No job supervisor (the lock server runs without the workspace supervisor):
%% an unlinked job, so the kill still cannot reach it.
-spec start_link_detached(job()) -> {ok, pid()}.
start_link_detached(Job) ->
    {ok, proc_lib:spawn(?MODULE, job_main, [Job])}.

-spec snapshot_context() -> [{term(), term()}].
snapshot_context() ->
    [{K, V} || K <- ?CONTEXT_KEYS, V <- [erlang:get(K)], V =/= undefined].

%% The ChangeLog warnings the job queued, newest first as the queue keeps them.
-spec take_warnings() -> [binary()].
take_warnings() ->
    case erlang:erase(?WARNINGS_KEY) of
        undefined -> [];
        List -> List
    end.

-spec requeue_warnings([binary()]) -> ok.
requeue_warnings([]) ->
    ok;
requeue_warnings(Warnings) ->
    Queued =
        case erlang:get(?WARNINGS_KEY) of
            undefined -> [];
            List -> List
        end,
    _ = erlang:put(?WARNINGS_KEY, Warnings ++ Queued),
    ok.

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

-spec job_died_error(term(), [term()]) -> #beamtalk_error{}.
job_died_error(Reason, Outcomes) ->
    Error = job_died_error(Reason),
    case lists:member(rolled_forward, Outcomes) of
        true ->
            beamtalk_error:with_hint(Error, ?ROLLED_FORWARD_HINT);
        false ->
            Error
    end.

-spec job_died_error(term()) -> #beamtalk_error{}.
job_died_error({install_job_deadline, Ms}) ->
    error_with(
        iolist_to_binary([
            <<"The edit did not finish within ">>,
            integer_to_binary(Ms),
            <<" ms and was stopped">>
        ]),
        <<"If the class had already loaded, its source may not have been stored; check it before editing it again.">>
    );
job_died_error(killed) ->
    error_with(
        <<"The edit was killed, most likely for using more memory than an install may (install_job_max_heap_mb)">>,
        <<"If the class had already loaded, its source may not have been stored; check it before editing it again.">>
    );
job_died_error(Reason) ->
    error_with(
        iolist_to_binary([
            <<"The edit stopped before it finished: ">>, io_lib:format("~0p", [Reason])
        ]),
        <<"If the class had already loaded, its source may not have been stored; check it before editing it again.">>
    ).

-spec error_with(binary(), binary()) -> #beamtalk_error{}.
error_with(Message, Hint) ->
    beamtalk_error:with_hint(
        beamtalk_error:with_message(beamtalk_error:new(load_error, 'Workspace'), Message), Hint
    ).
