%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_property_cleanup).

-moduledoc """
**DDD Context:** Language Service

Stop the named actors a property-test case left behind (BT-6930, ADR 0163).

An actor started with `spawnAs:` (and a `Supervisor` started with `spawnAs:`,
or by `supervise`) is not linked to the process that started it, so killing a
case's worker leaves it running with its name taken, and the next case cannot
start it.

A process is the case's to stop when all of these hold:

- it holds a registered name, local or `global`, on this node;
- its `'$ancestors'` (set by `proc_lib`) include the case's worker, so the case
  started it, directly or through a process it started;
- it is a Beamtalk actor or supervisor.

A process that existed before the case, or that an outside process started on
the case's behalf, never has the worker among its ancestors. An unnamed actor
is left alone: it takes no name a later case needs.

A supervisor the case started is stopped instead of a named child of it, which
it would otherwise restart.
""".

-export([stop_named_left_by/1, worker_identity/1]).

-export_type([worker/0]).

%% `proc_lib` records a registered parent by its name, so both are matched.
-type worker() :: {pid(), atom() | undefined}.

%% How long one leftover process gets to stop before it is killed.
-define(STOP_TIMEOUT_MS, 5000).

-doc "What identifies `Worker` in a descendant's `'$ancestors'`; ask while it is alive.".
-spec worker_identity(pid()) -> worker().
worker_identity(Worker) ->
    case erlang:process_info(Worker, registered_name) of
        {registered_name, Name} -> {Worker, Name};
        _ -> {Worker, undefined}
    end.

-doc "Stop every named Beamtalk actor and supervisor that `Worker`'s case left running.".
-spec stop_named_left_by(worker()) -> ok.
stop_named_left_by(Worker) ->
    Held = local_names() ++ global_names(),
    Targets = lists:usort([Target || {_, Pid} <- Held, Target <- target(Pid, Worker)]),
    lists:foreach(fun stop/1, Targets),
    lists:foreach(fun release_global/1, Held).

local_names() ->
    [{{local, N}, P} || N <- erlang:registered(), P <- [erlang:whereis(N)], is_pid(P)].

global_names() ->
    [
        {{global, N}, P}
     || N <- global:registered_names(),
        P <- [global:whereis_name(N)],
        is_pid(P),
        node(P) =:= node()
    ].

%% What to stop for the named process `Pid`: nothing unless the case started it
%% and it is Beamtalk's; else the outermost supervisor between it and the
%% worker, or the process itself when there is none.
-spec target(pid(), worker()) -> [pid()].
target(Pid, Worker) ->
    case started_by(Pid, Worker) of
        {true, Between} ->
            case is_beamtalk_process(Pid) of
                true ->
                    Supervisors = [P || A <- Between, P <- [resolve(A)], is_supervisor(P)],
                    [lists:last([Pid | Supervisors])];
                false ->
                    []
            end;
        false ->
            []
    end.

%% `{true, Between}` when `Worker` is an ancestor of `Pid`, with the ancestors
%% nearer to `Pid` than the worker is (nearest first).
-spec started_by(pid(), worker()) -> {true, [pid() | atom()]} | false.
started_by(Pid, {WorkerPid, WorkerName}) ->
    case beamtalk_process_dictionary:read(Pid, '$ancestors') of
        {ok, Ancestors} ->
            IsWorker = fun(A) ->
                A =:= WorkerPid orelse (WorkerName =/= undefined andalso A =:= WorkerName)
            end,
            case lists:splitwith(fun(A) -> not IsWorker(A) end, Ancestors) of
                {_, []} -> false;
                {Between, _} -> {true, Between}
            end;
        _ ->
            false
    end.

resolve(Pid) when is_pid(Pid) -> Pid;
resolve(Name) -> erlang:whereis(Name).

is_beamtalk_process(Pid) ->
    beamtalk_actor_registry:pid_class_candidates(Pid) =/= [] orelse is_supervisor(Pid).

is_supervisor(Pid) when is_pid(Pid) ->
    case beamtalk_process_dictionary:read(Pid, '$initial_call') of
        {ok, {supervisor, Module, _}} ->
            beamtalk_class_registry:class_name_for_module(Module) =/= not_found;
        _ ->
            false
    end;
is_supervisor(_) ->
    false.

%% A clean stop, so `terminate:` runs. `normal` does not take down a process the
%% actor is linked to.
stop(Pid) ->
    try
        gen_server:stop(Pid, normal, ?STOP_TIMEOUT_MS)
    catch
        exit:noproc ->
            ok;
        exit:_ ->
            Mon = erlang:monitor(process, Pid),
            exit(Pid, kill),
            receive
                {'DOWN', Mon, process, Pid, _} -> ok
            end
    end.

%% `global` drops a dead process's name some time after it dies; the next case
%% needs it free now.
release_global({{global, Name}, Pid}) ->
    case is_process_alive(Pid) orelse global:whereis_name(Name) =/= Pid of
        true -> ok;
        false -> global:unregister_name(Name)
    end;
release_global({{local, _}, _}) ->
    ok.
