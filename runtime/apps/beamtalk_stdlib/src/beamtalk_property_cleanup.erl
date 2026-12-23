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

## The mark of a case

The case's worker takes a group leader of its own, the *mark*. Every process
inherits the group leader of the process that spawns it, however it is spawned
(`Parallel`, `fork`, `erlang:spawn`, `gen_server:start`), so the processes with
this group leader are exactly the ones the case started, directly or through one
of its own. A process that was already running keeps its group leader, and so
does what it starts, except while it runs on the case's behalf under the
caller's group leader (a class method in the class's process).

The mark forwards I/O requests to the group leader it replaces. It is released
by `release/1`, or by itself when the process that made it dies (a test killed
at its deadline). A released mark keeps forwarding, for a write already on its
way to it and for an announcement handler that runs under it later, and ends
once it has been idle and no process carries it.

## What is released

A process of the case that holds a registered name, local or `global`, and is a
Beamtalk actor or supervisor, is stopped. A supervisor of the case is stopped
instead of a named child of it, which it would otherwise restart. Every other
process of the case is left running, with the group leader the mark replaced,
on this node and on connected ones.
""".

-export([new_mark/0, release/1]).
%% Called on connected nodes.
-export([hand_back/2]).

%% How long one leftover process gets to stop before it is killed.
-define(STOP_TIMEOUT_MS, 5000).
%% How long a released mark waits for another write before it ends.
-define(DEFAULT_IDLE_MS, 5000).
%% How long a connected node gets to hand back its processes.
-define(REMOTE_TIMEOUT_MS, 1000).
%% A process of the case may spawn while the others are handed back.
-define(HAND_BACK_PASSES, 10).

-doc """
A new mark, forwarding to the caller's group leader. The case's worker takes it
with `group_leader(Mark, self())` before it runs any user code.
""".
-spec new_mark() -> pid().
new_mark() ->
    Owner = self(),
    Original = group_leader(),
    Idle = application:get_env(beamtalk_stdlib, property_mark_idle_ms, ?DEFAULT_IDLE_MS),
    spawn(fun() ->
        Ref = erlang:monitor(process, Owner),
        forward(Original, Ref, Idle)
    end).

-doc "Stop what `Mark`'s case left under a name, and release the mark.".
-spec release(pid()) -> ok.
release(Mark) ->
    case erlang:process_info(Mark, group_leader) of
        {group_leader, Original} ->
            release(Mark, Original),
            Mark ! released,
            ok;
        %% Already ended.
        undefined ->
            ok
    end.

forward(Original, OwnerRef, Idle) ->
    receive
        {io_request, _, _, _} = Request ->
            Original ! Request,
            forward(Original, OwnerRef, Idle);
        released ->
            erlang:demonitor(OwnerRef, [flush]),
            linger(Original, Idle);
        {'DOWN', OwnerRef, process, _, _} ->
            %% Released from another process: a stopping actor may still write
            %% through this one.
            Mark = self(),
            _ = spawn(fun() -> release(Mark) end),
            forward(Original, OwnerRef, Idle);
        _ ->
            forward(Original, OwnerRef, Idle)
    end.

linger(Original, Idle) ->
    receive
        {io_request, _, _, _} = Request ->
            Original ! Request,
            linger(Original, Idle);
        _ ->
            linger(Original, Idle)
    after Idle ->
        %% A handler that ran under the mark since the release may have started
        %% a process with it.
        case hand_back(self(), Original) of
            0 -> ok;
            _ -> linger(Original, Idle)
        end
    end.

-spec release(pid(), pid()) -> ok.
release(Mark, Original) ->
    Held = [{Name, Pid} || {Name, Pid} <- local_names() ++ global_names(), marked(Pid, Mark)],
    Targets = lists:usort([target(Pid, Mark) || {_, Pid} <- Held, is_beamtalk_process(Pid)]),
    lists:foreach(fun stop/1, Targets),
    lists:foreach(fun release_global/1, Held),
    _ = hand_back(Mark, Original),
    %% A process started on another node (`spawnOn:`) carries the mark too.
    _ = erpc:multicall(nodes(), ?MODULE, hand_back, [Mark, Original], ?REMOTE_TIMEOUT_MS),
    ok.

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

marked(Pid, Mark) ->
    erlang:process_info(Pid, group_leader) =:= {group_leader, Mark}.

%% What to stop for the named process `Pid` of the case: the outermost
%% supervisor of the case above it, or the process itself when there is none.
-spec target(pid(), pid()) -> pid().
target(Pid, Mark) ->
    Ancestors =
        case beamtalk_process_dictionary:read(Pid, '$ancestors') of
            {ok, List} -> List;
            _ -> []
        end,
    Supervisors = [
        P
     || A <- Ancestors, P <- [resolve(A)], is_pid(P), marked(P, Mark), is_supervisor(P)
    ],
    lists:last([Pid | Supervisors]).

%% `proc_lib` records a registered ancestor by its name.
resolve(Pid) when is_pid(Pid) -> Pid;
resolve(Name) -> erlang:whereis(Name).

is_beamtalk_process(Pid) ->
    beamtalk_actor_registry:pid_class_candidates(Pid) =/= [] orelse is_supervisor(Pid).

is_supervisor(Pid) ->
    case beamtalk_process_dictionary:read(Pid, '$initial_call') of
        {ok, {supervisor, Module, _}} ->
            beamtalk_class_registry:class_name_for_module(Module) =/= not_found;
        _ ->
            false
    end.

%% A clean stop, so `terminate:` runs. `normal` does not take down a process the
%% actor is linked to.
stop(Pid) ->
    try
        beamtalk_stop:stop(Pid, normal, ?STOP_TIMEOUT_MS)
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

-doc """
Give the processes of this node that carry `Mark` the group leader it replaced,
so that they can still write once the mark is gone. Answers how many there were.
""".
-spec hand_back(pid(), pid()) -> non_neg_integer().
hand_back(Mark, Original) ->
    hand_back(Mark, Original, ?HAND_BACK_PASSES, 0).

hand_back(_Mark, _Original, 0, Count) ->
    Count;
hand_back(Mark, Original, Passes, Count) ->
    case [P || P <- erlang:processes(), marked(P, Mark)] of
        [] ->
            Count;
        Left ->
            lists:foreach(
                fun(P) ->
                    %% It may have ended since it was listed.
                    try
                        group_leader(Original, P)
                    catch
                        error:badarg -> ok
                    end
                end,
                Left
            ),
            hand_back(Mark, Original, Passes - 1, Count + length(Left))
    end.
