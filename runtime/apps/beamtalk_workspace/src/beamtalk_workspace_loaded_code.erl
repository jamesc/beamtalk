%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_loaded_code).

%%% **DDD Context:** Workspace Context

-moduledoc """
The compiled code of the modules that the workspace loaded from memory (BT-7485): a class with an
edit that is not saved, a test class, a class typed into the REPL. None of them has a `.beam` file,
and the VM doesn't give a loaded module's code back, so it is kept here for a second node that is to
run the same program (`beamtalk_workspace_test_node`).
""".

-export([ensure_table/0, keep/2, kept/0]).

-define(TABLE, beamtalk_workspace_loaded_code).

-doc "Create the table, owned by the caller. Without it nothing is kept.".
-spec ensure_table() -> ok.
ensure_table() ->
    case ets:whereis(?TABLE) of
        undefined ->
            _ = ets:new(?TABLE, [named_table, public, set]),
            ok;
        _ ->
            ok
    end.

-doc "`Module` was loaded from `Binary`.".
-spec keep(module(), binary()) -> ok.
keep(Module, Binary) ->
    try ets:insert(?TABLE, {Module, Binary}) of
        true -> ok
    catch
        %% No table: not a workspace.
        error:badarg -> ok
    end.

-doc """
The code of each module that is loaded as it was kept. A module that was removed or loaded from a
file since is not among them.
""".
-spec kept() -> [{module(), binary()}].
kept() ->
    case ets:whereis(?TABLE) of
        undefined -> [];
        _ -> [Row || {Module, Binary} = Row <- ets:tab2list(?TABLE), is_loaded(Module, Binary)]
    end.

-spec is_loaded(module(), binary()) -> boolean().
is_loaded(Module, Binary) ->
    erlang:module_loaded(Module) andalso
        try
            erlang:get_module_info(Module, md5) =:= code:module_md5(Binary)
        catch
            %% Removed just now.
            error:badarg -> false
        end.
