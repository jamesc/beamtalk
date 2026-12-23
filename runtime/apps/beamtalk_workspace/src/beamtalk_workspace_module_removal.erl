%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_module_removal).

%%% **DDD Context:** Workspace Context

-moduledoc """
Take a module out of the running workspace because its source is gone: a deleted
file of the project (`beamtalk_workspace_project_sync`) or a module a dependency no
longer has (`beamtalk_workspace_dependency_sync`).
""".

-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include_lib("kernel/include/logger.hrl").

-export([module_to_class_name_map/0, remove_class/2, remove_native/1]).

-doc """
Build a map from the module that defines a class or protocol to its name.
Queries all registered class processes in a single pass.
""".
-spec module_to_class_name_map() -> #{atom() => binary()}.
module_to_class_name_map() ->
    Pids =
        try
            beamtalk_runtime_api:all_classes()
        catch
            _:_ -> []
        end,
    lists:foldl(
        fun(Pid, Acc) ->
            try
                ClassName = beamtalk_runtime_api:class_name(Pid),
                ModAtom = beamtalk_protocol_registry:defining_module(
                    ClassName, beamtalk_runtime_api:module_name(Pid)
                ),
                Acc#{ModAtom => atom_to_binary(ClassName, utf8)}
            catch
                _:_ -> Acc
            end
        end,
        #{},
        Pids
    ).

-doc """
Remove the class `Module` defines from the system, and forget the module.
`ModToClass` is `module_to_class_name_map/0`, made once per batch.

This is no edit of the user, so the ChangeLog gets no entry (BT-6970). Edits of the class
that are not written yet stay pending.

A refusal (BT-4936, e.g. the class is supervised) leaves the class loaded and the
module registered.
""".
-spec remove_class(module(), #{atom() => binary()}) -> ok | {refused, binary(), #beamtalk_error{}}.
remove_class(Module, ModToClass) ->
    Removed =
        maybe
            {ok, ClassNameBin} ?= maps:find(Module, ModToClass),
            {ok, ClassName} ?= beamtalk_repl_errors:safe_to_existing_atom(ClassNameBin),
            {error, #beamtalk_error{kind = Kind} = Reason} ?=
                beamtalk_runtime_api:remove_class_unrecorded(ClassName),
            %% Already gone: nothing left to keep registered.
            true ?= Kind =/= class_not_found,
            ?LOG_WARNING(
                "Class removal refused during sync; the class stays loaded until removed by hand",
                #{class => ClassName, reason => Reason, domain => [beamtalk, runtime]}
            ),
            {refused, ClassNameBin, Reason}
        else
            _ -> ok
        end,
    case Removed of
        ok -> beamtalk_repl_loader_support:forget_module_protocols(Module);
        {refused, _, _} -> ok
    end,
    Removed.

-doc "Unload a native Erlang module and forget when it was compiled.".
-spec remove_native(module()) -> ok.
remove_native(Module) ->
    case code:is_loaded(Module) of
        false ->
            ok;
        {file, _} ->
            code:purge(Module),
            beamtalk_class_derived_cache:delete_module_code(Module),
            code:purge(Module)
    end,
    %% Erase the compile-time mtime persistent_term entry along with the module —
    %% otherwise it outlives the module forever (one entry per ever-deleted native
    %% module, each `put` also scanning every scheduler for global GC).
    beamtalk_workspace_native_build:erase_native_compile_mtime(Module),
    ok.
