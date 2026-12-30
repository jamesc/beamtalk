%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_repl_jobs).

%%% **DDD Context:** REPL Session Context

-moduledoc """
Per-request jobs (ADR 0157 Part B, BT-5933).

A connection that opted in (`request_jobs` in its `auth` message) runs each
non-eval request as a job process instead of in the WebSocket process. A job is
registered under `{request_job, SessionPid, RequestId}` in the node-local `pg`
scope (`beamtalk_local_pg`), the same mechanism `beamtalk_repl_test_runs` uses
for one op family, so `interrupt {target}` finds it from any connection that
reaches the session.

The registry is the group: a job leaves it when it ends, and a request whose
`id` is already registered is refused (`duplicate_request_id`, W10). A request
with no `id` runs as a job but cannot be targeted.

The job sends its owner `{request_job_done, JobPid, Response}`; the owner monitors
the job, so a job that is killed (an interrupt) or crashes is answered by the
owner from the `'DOWN'`. An interrupt's verdict for the owner can arrive after
the reply or `'DOWN'` of a job that finished by itself; see `interrupt/2`.

A job that waits on an edit job (A1/A2) is only the waiter: killing it does not
stop the edit (`beamtalk_workspace_install_job`).
""".

-export([start/3, start/4, start/5, interrupt/2, interrupt_job/1, survives_owner/1, owner/0]).

%% In a job: the process that started it.
-define(OWNER_KEY, '$beamtalk_request_job_owner').

-doc """
Start `Work` as a job for request `Id` of session `SessionPid`, owned by the
calling process. Answers `{ok, Pid, MonRef}`: the owner receives
`{request_job_done, Ref, Result}` when `Work` returns, or `{'DOWN', MonRef,
...}` if the job dies first. `{error, duplicate}` when a job with that `id` is
live; `{error, system_limit}` when the node has no room for the job's processes
(BT-6917): `Work` did not run.
""".
-spec start(pid(), term(), fun(() -> term())) ->
    {ok, pid(), reference()} | {error, duplicate | system_limit}.
start(SessionPid, Id, Work) ->
    start(SessionPid, Id, [], Work).

-doc """
`start/3` with `Aliases`: further ids the job is also registered under, so
`interrupt/2` finds it by any of them (BT-5934: a test run's `run` id, which
`cancel-tests` names). Only `Id` is checked for a duplicate: an alias names a
job, it is not a request id of its own, and an interrupt of an alias kills
every job holding it, as `cancel-tests` kills every process of a run.
""".
-spec start(pid(), term(), [term()], fun(() -> term())) ->
    {ok, pid(), reference()} | {error, duplicate | system_limit}.
start(SessionPid, Id, Aliases, Work) ->
    start(SessionPid, Id, Aliases, Work, #{}).

-doc """
Ops whose job outlives its connection (ADR 0157 "Connection close": a job for a
read-only or cancellable op dies with its connection, a job that writes never
does). `flush` writes the workspace's source files; before request jobs it ran
synchronously in the socket process, which a socket close could not cut short
(BT-5648). Only an explicit `interrupt {target}` stops such a job.
""".
-spec survives_owner(term()) -> boolean().
survives_owner(<<"flush">>) -> true;
survives_owner(_Op) -> false.

-doc """
`start/4` with options. `#{detached => true}` leaves out the owner watcher, so
the job carries on if its owner dies (see `survives_owner/1`).
""".
-spec start(pid(), term(), [term()], fun(() -> term()), #{detached => boolean()}) ->
    {ok, pid(), reference()} | {error, duplicate | system_limit}.
start(SessionPid, Id, Aliases, Work, Opts) when
    is_function(Work, 0), is_list(Aliases), is_map(Opts)
->
    case registered(SessionPid, Id) of
        [_ | _] ->
            {error, duplicate};
        [] ->
            case beamtalk_late_spawn:attempt(fun() -> start_waiting(Work) end) of
                {ok, Job} -> release(SessionPid, [Id | Aliases], Job, Opts);
                system_limit -> {error, system_limit}
            end
    end.

-doc """
The process that serves the connection of this request: the owner of the job that calls this, or
the caller, where requests are no jobs.
""".
-spec owner() -> pid().
owner() ->
    case get(?OWNER_KEY) of
        undefined -> self();
        Owner -> Owner
    end.

%% The job's process, which runs `Work` when it gets `{Ref, go}`.
start_waiting(Work) ->
    Owner = self(),
    Ref = make_ref(),
    {Pid, MonRef} = spawn_monitor(fun() ->
        receive
            {Ref, go} -> ok
        end,
        put(?OWNER_KEY, Owner),
        Owner ! {request_job_done, self(), Work()}
    end),
    {Pid, MonRef, Ref}.

%% Register the job under `Keys` and let it run. Registered before it runs, so an
%% interrupt that follows the request on another connection always finds it. A job
%% whose owner cannot be watched (no room for the watcher) never runs.
release(SessionPid, Keys, {Pid, MonRef, Ref}, Opts) ->
    lists:foreach(
        fun
            (undefined) -> ok;
            (Key) -> ok = beamtalk_local_pg:join(group(SessionPid, Key), Pid)
        end,
        Keys
    ),
    Owner = self(),
    Watched =
        case maps:get(detached, Opts, false) of
            true -> {ok, detached};
            false -> beamtalk_late_spawn:attempt(fun() -> watch_owner(Owner, Pid) end)
        end,
    case Watched of
        {ok, _} ->
            Pid ! {Ref, go},
            {ok, Pid, MonRef};
        system_limit ->
            erlang:demonitor(MonRef, [flush]),
            exit(Pid, kill),
            {error, system_limit}
    end.

-doc """
Interrupt the job registered for `Id` on session `SessionPid`. `ok` when a job
that was live when looked up was sent the kill; `not_found` when none is live. If
the job waits on an install job that has not committed, that install is cancelled
first (BT-5928); one that has committed lands anyway, and the job's owner says so
in its `interrupted` reply (`{request_job_interrupted, Pid, Landed}`, sent to it
before the kill).

`ok` is a request that was delivered, not a promise that the job was cut short: a
job that finishes by itself while this runs has already answered its owner (or is
about to), and that reply stands. Nothing here can tell the two apart: the job
may have returned from `Work` and not yet exited when the kill lands. So an owner
must treat the verdict as follows (BT-6414):

- When the kill ends the job, the verdict is in the owner's mailbox before the
  job's `'DOWN'`: the interrupter sends it, then kills, and the signals of one
  sender arrive in order. An owner handling messages in mailbox order sees the
  verdict first and keeps it for the `'DOWN'`.
- When the job ends by itself in the meantime, the verdict can arrive after the
  job's `request_job_done` or `'DOWN'`. It is then stale: the owner drops it and
  answers from the reply or the `'DOWN'` it already has.
""".
-spec interrupt(pid(), term()) -> ok | not_found.
interrupt(_SessionPid, undefined) ->
    not_found;
interrupt(SessionPid, Id) ->
    case registered(SessionPid, Id) of
        [] ->
            not_found;
        Pids ->
            lists:foreach(fun interrupt_job/1, Pids)
    end.

-doc "`interrupt/2` for the one job `Pid`, whatever ids it is registered under.".
-spec interrupt_job(pid()) -> ok.
interrupt_job(Pid) ->
    Landed = beamtalk_workspace_install_job:interrupt(Pid) =:= committed,
    %% The owner spawned the job, so it is the job's parent. The verdict is queued
    %% before the kill, so when the kill ends the job it is in the owner's mailbox
    %% before the `'DOWN'`. A job that ended by itself before this send has already
    %% answered: the verdict is then stale and the owner drops it (see `interrupt/2`).
    case erlang:process_info(Pid, parent) of
        {parent, Owner} -> Owner ! {request_job_interrupted, Pid, Landed};
        _ -> ok
    end,
    exit(Pid, kill),
    ok.

%% A job dies with its owner however the owner dies (a crash or a brutal kill
%% runs no `terminate/3`), so it never lingers registered with no one to answer.
%% A watcher rather than a link: an interrupt kills the job and must not take
%% the owner with it.
watch_owner(Owner, Job) ->
    spawn(fun() ->
        OwnerRef = erlang:monitor(process, Owner),
        JobRef = erlang:monitor(process, Job),
        receive
            {'DOWN', OwnerRef, process, _, _} -> exit(Job, kill);
            {'DOWN', JobRef, process, _, _} -> ok
        end
    end).

registered(_SessionPid, undefined) ->
    [];
registered(SessionPid, Id) ->
    %% `pg` drops a member that died only a moment later; a dead job is not live.
    [P || P <- beamtalk_local_pg:local_members(group(SessionPid, Id)), is_process_alive(P)].

group(SessionPid, Id) -> {request_job, SessionPid, Id}.
