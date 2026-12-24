%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_repl_modules).

%%% **DDD Context:** REPL Session Context

-moduledoc """
Read-time views of loaded-module state for the REPL ops (ADR 0157).

The REPL session keeps no module state of its own. Which modules are loaded,
and from which source file, is the workspace's fact and lives in
`beamtalk_workspace_meta` (written by `beamtalk_repl_loader_activate`,
removed by class removal). This module derives what the ops display from
that one owner at read time, so there is no per-session copy to keep in sync
or to lose to an eval worker's returned snapshot.
""".

-export([
    loaded/0,
    get_actor_count/2,
    resolve_source_path/1
]).

-export_type([loaded/0]).

-type loaded() :: #{atom() => string() | undefined}.

-doc """
The workspace's loaded modules (module name to source path), read from
`beamtalk_workspace_meta`. Empty when workspace metadata is not running.
""".
-spec loaded() -> loaded().
loaded() ->
    case beamtalk_workspace_meta:loaded_modules() of
        {ok, Modules} -> maps:from_list(Modules);
        {error, not_started} -> #{}
    end.

-doc """
Get the current actor count for a module: one actor scan, `0` for a module
that is not in the loaded set.
""".
-spec get_actor_count(atom(), loaded()) -> non_neg_integer().
get_actor_count(ModuleName, Loaded) ->
    case maps:is_key(ModuleName, Loaded) of
        true -> beamtalk_workspace_actors:count_for_module(ModuleName);
        false -> 0
    end.

-doc """
Resolve source path for a loaded module when workspace_meta has none.
Reads the beamtalk_source module attribute embedded by the compiler.
""".
-spec resolve_source_path(atom()) -> file:filename_all().
resolve_source_path(ModName) ->
    try
        Attrs = erlang:get_module_info(ModName, attributes),
        case proplists:get_value(beamtalk_source, Attrs) of
            [Path] when is_list(Path), Path =/= "" ->
                %% The attribute holds UTF-8 bytes, not a native string.
                case beamtalk_reflection:source_file_bytes_from_module(ModName) of
                    nil -> "unknown";
                    Resolved -> beamtalk_native_text:to_path(Resolved)
                end;
            _ ->
                "unknown"
        end
    catch
        _:_ -> "unknown"
    end.
