%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_object_class_teardown).

%%% **DDD Context:** Runtime Context

-moduledoc """
Registration teardown for a class process, split out of `beamtalk_object_class` (BT-5047).

What `beamtalk_object_class:terminate/2` runs, and what the registry runs for
a class process that died without terminating: removing the class's registry
rows and indexes, and announcing the removal. `terminate/2` itself stays in
`beamtalk_object_class` because it is the gen_server callback.
""".

-include("beamtalk.hrl").
-include_lib("kernel/include/logger.hrl").
-export([
    remove_registration_of/2,
    remove_dead_class_registration/2,
    remove_dead_class_registration/3,
    announce_dead_class_removed/2
]).

-doc """
The removal teardown of the class process `Pid`: announce `ClassRemoved`, then drop the
class's name, metadata, reverse-index and backing-module entries
(`beamtalk_class_registrar:remove/2`). `terminate/2` runs it for a deliberate stop
(`beamtalk_class_registry:is_deliberate_stop/1`). `removeFromSystem` runs it for a class
that died before the stop reached it (BT-6420): owner-scoped, so a class defined again under
the name keeps its rows. It does not run the registry purge or the workspace notification,
which `removeFromSystem` runs afterwards.
""".
-spec remove_registration_of(beamtalk_object_class:class_name(), pid()) -> ok.
remove_registration_of(ClassName, Pid) ->
    %% ADR 0093 §2: the event carries only the class name, so it does not need the row.
    beamtalk_class_publish:announce_class_lifecycle('ClassRemoved', ClassName),
    ok = beamtalk_class_registrar:remove(ClassName, Pid),
    %% The class's constructor owner goes with it, or follows a rename.
    beamtalk_constructor_owner:class_gone(ClassName).

-doc """
The same teardown as `remove_registration_of/2` for a class whose process
is already dead and cannot be restarted (BT-4646: a crashed module-less
`ClassBuilder` class). Also runs the registry purge
(`beamtalk_class_lifecycle:class_removed/2`), tells the workspace layer as
`removeFromSystem` does, and flushes the derived-fact cache.
""".
-spec remove_dead_class_registration(beamtalk_object_class:class_name(), module()) ->
    ok | gone | {alive, pid()} | {error, term()}.
remove_dead_class_registration(ClassName, Module) ->
    remove_dead_class_registration(ClassName, Module, announce).

-doc """
`remove_dead_class_registration/2`, with the announcement optional (BT-6480). With `silent`
the rows and the restart history are removed and nothing is announced: the caller then
runs `announce_dead_class_removed/2` itself, once the rest of its removal has succeeded.
`removeFromSystem` of a down class unloads the BEAM module in between.
""".
-spec remove_dead_class_registration(
    beamtalk_object_class:class_name(), module(), announce | silent
) -> ok | gone | {alive, pid()} | {error, term()}.
remove_dead_class_registration(ClassName, Module, Announce) ->
    case beamtalk_class_registrar:remove_dead(ClassName) of
        ok ->
            ok = beamtalk_constructor_owner:class_gone(ClassName),
            case Announce of
                announce -> announce_dead_class_removed(ClassName, Module);
                silent -> ok
            end;
        %% `gone`: removed by someone else, who announced it.
        Other ->
            Other
    end.

-spec announce_dead_class_removed(beamtalk_object_class:class_name(), module()) -> ok.
announce_dead_class_removed(ClassName, Module) ->
    _ =
        (try
            beamtalk_class_lifecycle:class_removed(ClassName, Module)
        catch
            _:_ -> ok
        end),
    _ =
        (try
            beamtalk_behaviour_intrinsics:publish_class_removed(ClassName, Module)
        catch
            _:_ -> ok
        end),
    _ =
        (try
            beamtalk_class_metadata:flush_derived()
        catch
            _:_ -> ok
        end),
    beamtalk_class_publish:announce_class_lifecycle('ClassRemoved', ClassName),
    ok.
