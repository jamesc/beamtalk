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

## The mark of a property

The workers of a property's cases take a group leader of their own, the *mark*. Every process
inherits the group leader of the process that spawns it, however it is spawned
(`Parallel`, `fork`, `erlang:spawn`, `gen_server:start`), so the processes with
this group leader are exactly the ones its cases started, directly or through one
of their own. A process that was already running keeps its group leader, and so
does what it starts.

The mark forwards I/O requests to the group leader it replaces. It is released
by `release/1`, or by itself when the process that made it dies (a test killed
at its deadline). A released mark keeps forwarding, for a write already on its
way to it, and ends once it has been idle and no process carries it. What is
started after the release is not stopped.

## After each case, and at the end

After each case (`stop_named/1`), a process with the mark that holds a
registered name, local or `global`, and is a Beamtalk actor or supervisor, is
stopped. A supervisor with the mark is stopped instead of a named child of it,
which it would otherwise restart.

Every other process is left running. The release, at the end of the property,
gives it the group leader the mark replaced, on this node and on connected ones.
That scans all processes of the node, and one that is running or waits for its
turn answers only then: on a busy node with many processes a scan takes tens of
milliseconds, far more than most cases. So it must not be done for each case
(BT-7468).
""".

-export([new_mark/0, stop_named/1, release/1]).
%% Called on connected nodes.
-export([hand_back/2]).

%% How long one leftover process gets to stop before it is killed.
-define(STOP_TIMEOUT_MS, 5000).
%% How long a released mark waits for another write before it ends.
-define(DEFAULT_IDLE_MS, 200).
%% A process of the case may spawn while the others are handed back.
-define(HAND_BACK_PASSES, 10).

-doc """
A new mark, forwarding to the caller's group leader. A case's worker takes it
with `group_leader(Mark, self())` before it runs any user code.
""".
-spec new_mark() -> pid().
new_mark() ->
    Owner = self(),
    Idle = application:get_env(beamtalk_stdlib, property_mark_idle_ms, ?DEFAULT_IDLE_MS),
    spawn(fun() ->
        Ref = erlang:monitor(process, Owner),
        forward(Ref, Idle)
    end).

-doc "Stop what the cases of `Mark` have left under a name. The mark stays in use.".
-spec stop_named(pid()) -> ok.
stop_named(Mark) ->
    Held = [{Name, Pid} || {Name, Pid} <- local_names() ++ global_names(), marked(Pid, Mark)],
    Targets = lists:usort([target(Pid, Mark) || {_, Pid} <- Held, is_beamtalk_process(Pid)]),
    lists:foreach(fun stop/1, Targets),
    lists:foreach(fun release_global/1, Held).

-doc "Stop what the cases of `Mark` have left under a name, and release the mark.".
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

%% The mark's own group leader is the one it forwards to. It is read at each
%% write: the end of an output capture resets it, and the capture process it
%% replaced then exits.
forward(OwnerRef, Idle) ->
    receive
        {io_request, _, _, _} = Request ->
            group_leader() ! Request,
            forward(OwnerRef, Idle);
        released ->
            erlang:demonitor(OwnerRef, [flush]),
            linger(Idle);
        {'DOWN', OwnerRef, process, _, _} ->
            %% Released from another process: a stopping actor may still write
            %% through this one.
            Mark = self(),
            _ = spawn(fun() -> release(Mark) end),
            forward(OwnerRef, Idle);
        _ ->
            forward(OwnerRef, Idle)
    end.

linger(Idle) ->
    receive
        {io_request, _, _, _} = Request ->
            group_leader() ! Request,
            linger(Idle);
        _ ->
            linger(Idle)
    after Idle ->
        %% A process may have been given the mark since the release.
        case hand_back(self(), group_leader()) of
            0 -> ok;
            _ -> linger(Idle)
        end
    end.

-spec release(pid(), pid()) -> ok.
release(Mark, Original) ->
    ok = stop_named(Mark),
    _ = hand_back(Mark, Original),
    %% A process started on another node (`spawnOn:`) carries the mark too. Not
    %% waited for: a node that does not answer must not slow the property.
    ok = erpc:multicast(nodes(), ?MODULE, hand_back, [Mark, Original]),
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
