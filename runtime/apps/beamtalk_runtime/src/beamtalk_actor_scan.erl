%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_actor_scan).

%%% **DDD Context:** Actor System Context

-moduledoc """
Enumerate live actors by scanning the node's processes (ADR 0150, option D).

Under ADR 0150 actor start stops registering the actor anywhere. The readers
that need to enumerate actors (`allInstances`, hot reload,
`stop_class_actors`, the actor lists) scan with this module instead, once each
has been moved onto it. They scan with `erlang:processes_iterator/0` and one
`erlang:process_info/2` call per process reading the `'$beamtalk_actor'`
class marker and the `'$beamtalk_actor_started_at'` start time that an
actor's `init/1` writes. Cost is O(processes in the node), about 2.5-4.5 µs
per process, whatever fraction are actors.

An entry is `{Pid, Class, StartedAt}`; `StartedAt` is microseconds since the
epoch, or `undefined` when the process never wrote it (a `native:` actor, or an
actor whose `init/1` has not reached the write).

An actor that a renamed class started carries the old name in its marker. Its entry
has the class whose module it runs, so it is listed, migrated and stopped with the
renamed class, and never with a new class under the old name.

## Native actors

A `native:` backing gen_server (ADR 0056) plants no marker. The scan matches
its `'$initial_call'` through the backing-module index, via
`beamtalk_actor_registry:native_class_candidates/1` (the one implementation;
`pid_class_candidates/1` reads a pid through `info/1`). A backing module shared by several
classes yields one entry per live class, so `scan_class/1` finds the pid under
each of them while `scan_actors/0` lists the pid once per class.

## Guarantees

- A process that exits mid-scan is skipped (`process_info/2` answers
  `undefined`); the scan never crashes on one.
- A scan is not a snapshot: actors starting or stopping during it may or may
  not appear.
- Read-your-writes is weaker than a registry's. An actor is visible once its
  `init/1` has written the marker. A synchronous spawn returns after that, so
  its actor is in the next scan. An asynchronous spawn
  (`safe_spawn_monitored_async/2`) returns before `init/1` runs, so an
  immediate scan may miss it.
- Local node only (`process_info/2` raises `badarg` for a remote pid).
""".

-export([
    info/1,
    scan_actors/0,
    scan_actors_by_pid/0,
    one_per_pid/1,
    scan_class/1,
    scan_classes/1,
    scan_marked_classes/1,
    is_running/1
]).

-export_type([entry/0]).

-type entry() :: {pid(), Class :: atom(), StartedAt :: integer() | undefined}.

-define(INFO_ITEMS, [
    {dictionary, '$beamtalk_actor'},
    {dictionary, '$beamtalk_actor_started_at'},
    {dictionary, '$initial_call'}
]).

-doc "Every live actor on this node, as `{Pid, Class, StartedAt}`.".
-spec scan_actors() -> [entry()].
scan_actors() ->
    scan(fun(Entry, Acc) -> [Entry | Acc] end, []).

-doc """
Every live actor on this node, one entry per pid (`scan_actors/0` through
`one_per_pid/1`). The lists a user reads (`Node current actors`, the workspace
`actors` op) use this so they agree on which class a pid is shown under.
""".
-spec scan_actors_by_pid() -> [entry()].
scan_actors_by_pid() ->
    one_per_pid(scan_actors()).

-doc """
Reduce entries to one per pid. A `native:` backing module shared by several
classes yields one entry per class for the same pid; the class shown is the
alphabetically first, so the choice is deterministic and every reader of the
list picks the same one. A marked actor has exactly one entry already.
""".
-spec one_per_pid([entry()]) -> [entry()].
one_per_pid(Entries) ->
    Best = lists:foldl(
        fun({Pid, Class, _} = Entry, Acc) ->
            case Acc of
                #{Pid := {_, Kept, _}} when Kept =< Class -> Acc;
                _ -> Acc#{Pid => Entry}
            end
        end,
        #{},
        Entries
    ),
    maps:values(Best).

-doc "The live instances of `Class` (exactly that class, no descendants) as `{Pid, StartedAt}`.".
-spec scan_class(atom()) -> [{pid(), integer() | undefined}].
scan_class(Class) when is_atom(Class) ->
    maps:get(Class, scan_classes([Class])).

-doc """
One pass over the node for several classes at once (hot reload). Every
requested class is a key of the result, with `[]` when it has no instances.
""".
-spec scan_classes([atom()]) -> #{atom() => [{pid(), integer() | undefined}]}.
scan_classes(Classes) when is_list(Classes) ->
    scan_classes(Classes, any).

-doc """
Like `scan_classes/1`, but only processes that carry the `'$beamtalk_actor'`
marker: the `native:` `'$initial_call'` fallback is not applied. For readers
that kill or migrate what they find (`removeFromSystem`, hot reload): the
fallback matches every process running a shared backing module, including
another class's instances and processes Beamtalk never started, which a
destructive reader must not touch.
""".
-spec scan_marked_classes([atom()]) -> #{atom() => [{pid(), integer() | undefined}]}.
scan_marked_classes(Classes) when is_list(Classes) ->
    scan_classes(Classes, marked).

-spec scan_classes([atom()], any | marked) -> #{atom() => [{pid(), integer() | undefined}]}.
scan_classes(Classes, Mode) ->
    Wanted = maps:from_keys(Classes, []),
    scan(
        fun({Pid, Class, StartedAt}, Acc) ->
            case Acc of
                #{Class := Instances} -> Acc#{Class := [{Pid, StartedAt} | Instances]};
                _ -> Acc
            end
        end,
        Wanted,
        Mode
    ).

-doc "Whether a live actor runs `Module`, the module of a class.".
-spec is_running(module()) -> boolean().
is_running(Module) ->
    is_running(Module, erlang:processes_iterator()).

is_running(Module, Iter0) ->
    case erlang:processes_next(Iter0) of
        none ->
            false;
        {Pid, Iter} ->
            case erlang:process_info(Pid, ?INFO_ITEMS) of
                [{_, Class}, _, {_, {Module, init, 1}}] when is_atom(Class), Class =/= undefined ->
                    true;
                _ ->
                    is_running(Module, Iter)
            end
    end.

-doc """
The entries of one local pid, without a scan: `process_info/2` on the pid plus
the marker check. `[]` for a dead process or a non-actor; more than one entry
only for a `native:` backing module shared by several classes. A remote pid
is a caller error (`function_clause`).
""".
-spec info(pid()) -> [entry()].
info(Pid) when is_pid(Pid), node(Pid) =:= node() ->
    entries(Pid).

%%% ---------------------------------------------------------------------
%%% Internal
%%% ---------------------------------------------------------------------

-spec scan(fun((entry(), Acc) -> Acc), Acc) -> Acc when Acc :: term().
scan(Fun, Acc0) ->
    scan(Fun, Acc0, any).

-spec scan(fun((entry(), Acc) -> Acc), Acc, any | marked) -> Acc when Acc :: term().
scan(Fun, Acc0, Mode) ->
    scan_loop(erlang:processes_iterator(), Fun, Acc0, Mode).

scan_loop(Iter0, Fun, Acc, Mode) ->
    case erlang:processes_next(Iter0) of
        none ->
            Acc;
        {Pid, Iter} ->
            scan_loop(Iter, Fun, lists:foldl(Fun, Acc, entries(Pid, Mode)), Mode)
    end.

%% A process that exited between the iterator and here answers `undefined`.
-spec entries(pid()) -> [entry()].
entries(Pid) ->
    entries(Pid, any).

-spec entries(pid(), any | marked) -> [entry()].
entries(Pid, Mode) ->
    case erlang:process_info(Pid, ?INFO_ITEMS) of
        [{_, Class}, {_, StartedAt}, {_, InitialCall}] when is_atom(Class), Class =/= undefined ->
            [{Pid, current_class(Class, InitialCall), started_at(StartedAt)}];
        [_, {_, StartedAt}, {_, InitialCall}] when Mode =:= any ->
            [
                {Pid, Class, started_at(StartedAt)}
             || Class <- beamtalk_actor_registry:native_class_candidates(InitialCall)
            ];
        _ ->
            []
    end.

%% The class of an actor that was started as a `Class`. A rename leaves the class in its
%% module, and the actor runs that module, so the module says which class it is now: after
%% `Foo renameTo: #Bar` the old name is free, or a new class that has another module.
-spec current_class(atom(), term()) -> atom().
current_class(Class, {Module, init, 1}) ->
    case beamtalk_class_metadata:lookup_module(Class) of
        {ok, Module} ->
            Class;
        Row ->
            Moved =
                beamtalk_module_name:is_class_module(Module) andalso
                    (Row =:= not_found orelse
                        beamtalk_module_name:is_class_module(element(2, Row))),
            case Moved andalso beamtalk_class_registry:class_name_for_module(Module) of
                {ok, Current} -> Current;
                _ -> Class
            end
    end;
current_class(Class, _InitialCall) ->
    Class.

started_at(T) when is_integer(T) -> T;
started_at(_) -> undefined.
