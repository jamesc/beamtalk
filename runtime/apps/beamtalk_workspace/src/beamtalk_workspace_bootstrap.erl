%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_bootstrap).
-behaviour(gen_server).

%%% **DDD Context:** Workspace Context

-moduledoc """
Bootstrap worker for the workspace (ADR 0019 Phase 2).

Owns the `bind:as:` user-bindings ETS table and activates compiled project
modules at startup. When a project path is provided, first activates dependency classes from `_build/deps/*/ebin/`
and native code paths, then scans `_build/dev/ebin/` for `bt@*.beam` modules
(excluding `bt@stdlib@*`) and calls `register_class/0` on each, making them
visible in the class registry without requiring `:load`.
""".

-export([start_link/0, start_link/1]).
-export([init/1, handle_info/2, handle_call/3, handle_cast/2, terminate/2]).
-export([activate_project_modules/1, activate_dependency_modules/1]).

-include_lib("kernel/include/logger.hrl").

-record(state, {}).

-doc "Start the bootstrap worker without project module activation.".
-spec start_link() -> {ok, pid()} | {error, term()}.
start_link() ->
    start_link(undefined).

-doc """
Start the bootstrap worker.
When ProjectPath is a binary path to a project root, compiled modules from
`{ProjectPath}/_build/dev/ebin/` matching `bt@*` (excluding `bt@stdlib@*`)
are activated during init. Pass `undefined` to skip activation.
""".
-spec start_link(binary() | undefined) -> {ok, pid()} | {error, term()}.
start_link(ProjectPath) ->
    gen_server:start_link({local, ?MODULE}, ?MODULE, [ProjectPath], []).

init([ProjectPath]) ->
    beamtalk_logging_config:set_domain(runtime),
    %% Create the user-bindings ETS table here so that this long-lived process
    %% owns it. If created inside a short-lived eval worker instead, the table
    %% would be deleted when that worker exits (ETS tables are deleted on owner
    %% process exit unless an heir is specified).
    beamtalk_workspace_interface_primitives:create_bindings_table(),
    %% Ensure beamtalk_interface is loaded so that all its exported
    %% function names (e.g. classNamed, allClasses) are in the atom table.
    %% The sealed-Object Beamtalk dispatches via beamtalk_message_dispatch
    %% which uses list_to_existing_atom to resolve selector→function name; if
    %% the module is not yet loaded, the atom won't exist and dispatch fails.
    _ = code:ensure_loaded(beamtalk_interface),
    %% Activate project modules synchronously before returning so that
    %% beamtalk_repl_server (the next child) does not write the port file
    %% until all compiled project classes are registered and visible.
    activate_project_modules(ProjectPath),
    {ok, #state{}}.

handle_info(_Msg, State) ->
    {noreply, State}.

handle_call(_Msg, _From, State) ->
    {reply, ok, State}.

handle_cast(_Msg, State) ->
    {noreply, State}.

terminate(_Reason, _State) ->
    ok.

%%% Internal functions

-doc """
Activate compiled project modules from _build/dev/ebin/.

Delegates to `beamtalk_module_activation:activate_ebin/2` with a callback
that registers modules in workspace_meta and stores source text for
`ClassName >> method => body` support.
""".
-spec activate_project_modules(binary() | undefined) -> ok.
activate_project_modules(undefined) ->
    ok;
activate_project_modules(ProjectPath) when is_binary(ProjectPath), byte_size(ProjectPath) > 0 ->
    AbsPath = beamtalk_native_text:to_native(ProjectPath),
    %% Activate dependency classes BEFORE project classes so that project code
    %% (e.g. Orchestrator.initialize calling config on a dependency class) can
    %% reference them immediately at startup, not only after :sync.
    _ = activate_dependency_modules(AbsPath),
    EbinDir = filename:absname(
        filename:join([beamtalk_module_activation:build_dir(AbsPath), "dev", "ebin"])
    ),
    %% Seed the `:sync` baseline only from artifacts this toolchain built
    %% (one stamp read for the whole ebin, not one per module).
    SyncBaseline =
        case beamtalk_workspace_build_provenance:project_provenance_fresh(AbsPath) of
            true -> {seed, filename:join(filename:absname(AbsPath), "src")};
            false -> no_seed
        end,
    {ok, Errors} = beamtalk_module_activation:activate_ebin(EbinDir, #{
        on_activate => fun(Activated) ->
            on_project_module_activated(Activated, SyncBaseline)
        end
    }),
    case Errors of
        [] ->
            ok;
        _ ->
            ?LOG_WARNING(
                "Bootstrap: ~b project module(s) failed to activate",
                [length(Errors)],
                #{errors => Errors, domain => [beamtalk, runtime]}
            )
    end;
activate_project_modules(_Other) ->
    ok.

-doc """
Activate pre-compiled dependency modules from _build/deps/ and native paths.

Delegates to `beamtalk_module_activation:activate_dependencies/2` with a
workspace-specific callback that registers each module in workspace_meta.
Called by bootstrap init (startup) and by the first sync of a project the node was
not started for; later syncs load what changed (`beamtalk_workspace_dependency_sync`),
in the same order.

Returns a (possibly empty) list of `{Name, Reason}` error pairs, where
`Name` may be either a module name or an application name for `.app` load
failures reported by dependency activation.
""".
-spec activate_dependency_modules(string()) -> [{atom(), term()}].
activate_dependency_modules(ProjectPath) ->
    Order = beamtalk_workspace_dependency_sync:load_order(ProjectPath),
    Opts = #{
        dependency_order => Order,
        on_activate => fun({Module, SourcePath}) ->
            beamtalk_workspace_meta:register_module(Module, SourcePath),
            beamtalk_repl_loader_support:track_module_protocols(Module, SourcePath)
        end
    },
    DepErrors = beamtalk_module_activation:activate_dependencies(ProjectPath, Opts),
    case DepErrors of
        [] ->
            ok;
        _ ->
            ?LOG_WARNING(
                "Dependency activation: ~b module(s) failed to activate",
                [length(DepErrors)],
                #{errors => DepErrors, domain => [beamtalk, runtime]}
            )
    end,
    ok = beamtalk_workspace_dependency_sync:record_activated(ProjectPath, Order, DepErrors),
    DepErrors.

-doc """
Callback for project module activation.
Registers the module in workspace_meta, stores source text and seeds the
`:sync` baseline for its source file.
""".
-spec on_project_module_activated(
    {module(), string() | undefined}, {seed, string()} | no_seed
) -> ok.
on_project_module_activated({Module, SourcePath}, SyncBaseline) ->
    beamtalk_workspace_meta:register_module(Module, SourcePath),
    store_bootstrap_class_source(Module, SourcePath),
    beamtalk_repl_loader_support:track_module_protocols(Module, SourcePath),
    seed_sync_baseline(Module, SourcePath, SyncBaseline).

-doc """
Record the source file's mtime as the `:sync` baseline when the activated
`.beam` was built from it, so the first `Workspace sync` reloads only the files
edited since the build instead of every project file (a full recompile that,
under load, delays the edited class by the time it takes to compile all the
others).

The `.beam` must be strictly newer than its source (mtimes are whole seconds,
so an edit in the build's own second is never taken as built), the source must
be under the project's `src/` (the directory a plain sync scans) and the build
stamp must be this toolchain's (`SyncBaseline` is `no_seed` otherwise). A source
left unseeded is recompiled by the first sync, as before.
""".
-spec seed_sync_baseline(module(), string() | undefined, {seed, string()} | no_seed) -> ok.
seed_sync_baseline(_Module, undefined, _SyncBaseline) ->
    ok;
seed_sync_baseline(_Module, _SourcePath, no_seed) ->
    ok;
seed_sync_baseline(Module, SourcePath, {seed, SrcDir}) ->
    BeamPath = code:which(Module),
    case
        is_list(BeamPath) andalso
            lists:prefix(SrcDir ++ "/", SourcePath) andalso
            filelib:is_regular(SourcePath)
    of
        true ->
            Stamp = beamtalk_workspace_project_files:file_stamp(SourcePath),
            SrcMtime = beamtalk_workspace_project_files:get_file_mtime(SourcePath),
            case filelib:last_modified(BeamPath) of
                BeamMtime when BeamMtime =/= 0, BeamMtime > SrcMtime ->
                    beamtalk_workspace_meta:set_file_mtime(SourcePath, Stamp);
                _ ->
                    ok
            end;
        false ->
            ok
    end.

-doc """
Read source file content and store per-class in workspace_meta so
that `ClassName >> method => body` works for bootstrap-loaded classes.
""".
-spec store_bootstrap_class_source(module(), string() | undefined) -> ok.
store_bootstrap_class_source(_ModuleName, undefined) ->
    ok;
store_bootstrap_class_source(ModuleName, SourcePath) ->
    case file:read_file(SourcePath) of
        {ok, Binary} ->
            Source = beamtalk_repl_loader_support:source_text(Binary),
            ClassNames = beamtalk_module_activation:extract_class_names(ModuleName),
            lists:foreach(
                fun(ClassName) ->
                    beamtalk_repl_loader_support:store_class_source(ClassName, Source)
                end,
                ClassNames
            );
        {error, Reason} ->
            ?LOG_DEBUG(
                "Bootstrap: could not read source file for class source storage",
                #{
                    module => ModuleName,
                    path => SourcePath,
                    reason => Reason,
                    domain => [beamtalk, runtime]
                }
            )
    end.
