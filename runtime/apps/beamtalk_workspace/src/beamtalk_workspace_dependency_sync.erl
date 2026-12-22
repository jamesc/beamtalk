%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_dependency_sync).

%%% **DDD Context:** Workspace Context

-moduledoc """
The dependency half of a project sync (BT-6888): notice that a dependency of the
project changed, have it built, and load what differs from the running code before
any of the project's own classes.

The project's own files are compiled in memory. Dependencies are not: their code
is what `_build/` holds, which `beamtalk build` or `beamtalk deps build` wrote. So
there are two steps, and `beamtalk_workspace_project_sync` calls them in turn:

1. `build_if_changed/1` asks the compiler port whether `_build/` was built from
   what is on disk. If not, it runs `beamtalk deps build`. An unchanged project
   costs one question to the port: no process, no network.
2. `load_changed/3` compares the compiled modules with the ones this node loaded
   and loads those that differ: `native/` modules first, then classes, each
   dependency after the ones it depends on. A process that runs a class's old code
   and an actor's state are treated as in any other reload
   (`beamtalk_repl_loader_support:install_step/2`).

Either all of it is loaded or none: a failed build loads nothing, and when a module
fails to load, those loaded before it get their previous code back.

What this node loaded is kept in a table (`ensure_table/0`), one row per module, not
read back from the running modules: a method the user changed live makes a class
differ from its file without the file having changed, and must stay. The row also
holds the file's bytes, since after a build the previous code is nowhere else.

A rebar3 package (`[native.dependencies]`) that changed while it is in use is
refused, not loaded.
""".

-include_lib("kernel/include/logger.hrl").
-include_lib("kernel/include/file.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

-export_type([loaded/0]).

-export([
    ensure_table/0,
    record_activated/2,
    build_if_changed/1,
    load_changed/3,
    project_compiled/1
]).

-define(TABLE, beamtalk_workspace_dependency_code).
%% How often a build that is overtaken by another change is tried again.
-define(BUILD_ATTEMPTS, 3).

%% `recent`: written too short a time ago to tell from a file written after it.
-type stamp() :: {non_neg_integer(), integer(), integer(), non_neg_integer()} | recent.

%% What this node loaded, or would load when it is first used, from one file.
-record(code, {
    module :: module(),
    %% The `_build` directory the file is in: a workspace can hold several projects.
    build_dir :: file:filename(),
    %% `undefined` for a `native/` module until a sync has learned whose it is.
    dependency :: binary() | undefined,
    kind :: class | native | package,
    file :: file:filename(),
    stamp :: stamp() | undefined,
    md5 :: binary() | undefined,
    %% The previous code, to go back to. Not kept for a rebar3 package.
    binary :: binary() | undefined,
    %% Why the module could not be loaded.
    error :: term()
}).

-type loaded() :: #{
    reloaded := [binary()],
    %% Whether the project's files are still to be compiled against dependency code
    %% that this sync, or an earlier one that was stopped, has loaded.
    recompile := boolean(),
    errors := [{atom(), term()}],
    warnings := [binary()]
}.
-type dependency() :: #{name := binary(), native_modules := [binary()]}.

-doc """
Create the table of loaded dependency code if it is not there. Its owner is the
caller: `beamtalk_workspace_sup`, so it lives as long as the workspace.
""".
-spec ensure_table() -> ok.
ensure_table() ->
    case has_table() of
        false ->
            _ = ets:new(?TABLE, [named_table, public, set, {keypos, #code.module}]),
            ok;
        true ->
            ok
    end.

-spec has_table() -> boolean().
has_table() ->
    ets:whereis(?TABLE) =/= undefined.

%%% ============================================================================
%%% Building
%%% ============================================================================

-doc """
Bring the compiled dependencies of the project at `ProjectPath` up to date, and
answer the dependencies, each after those it depends on.

If the build fails, the running code is whole: all of the previous code is in
memory by then, also what had not been used yet.
""".
-spec build_if_changed(file:filename()) -> {ok, [dependency()]} | {error, #beamtalk_error{}}.
build_if_changed(ProjectPath) ->
    build_if_changed(ProjectPath, ?BUILD_ATTEMPTS).

-spec build_if_changed(file:filename(), non_neg_integer()) ->
    {ok, [dependency()]} | {error, #beamtalk_error{}}.
build_if_changed(ProjectPath, Attempts) ->
    case beamtalk_compiler:dependency_state(beamtalk_native_text:from_native(ProjectPath)) of
        {ok, #{current := true, dependencies := Dependencies}} ->
            {ok, Dependencies};
        {ok, #{current := false}} when Attempts =:= 0 ->
            {error,
                build_error(
                    ProjectPath,
                    <<"the dependencies changed again during each build">>,
                    <<"Sync again when their files have stopped changing">>
                )};
        {ok, #{current := false}} ->
            ok = load_all_previous(ProjectPath),
            case build(ProjectPath) of
                ok -> build_if_changed(ProjectPath, Attempts - 1);
                {error, _} = Error -> Error
            end;
        {error, Reason, Detail} ->
            %% As for `min-beamtalk`: a port that cannot answer is reported by the
            %% compiles that follow. What `_build/` holds is still compared.
            ?LOG_WARNING(
                "Dependencies not checked for changes: ~p ~ts", [Reason, Detail], #{
                    domain => [beamtalk, runtime]
                }
            ),
            {ok, built_dependencies(ProjectPath)}
    end.

%% The dependencies by the directories under `_build/deps`, in no known order.
-spec built_dependencies(file:filename()) -> [dependency()].
built_dependencies(ProjectPath) ->
    Dir = filename:join(build_dir(ProjectPath), "deps"),
    Names =
        case file:list_dir(Dir) of
            {ok, Found} -> [N || N <- Found, filelib:is_dir(filename:join(Dir, N))];
            {error, _} -> []
        end,
    [
        #{name => beamtalk_native_text:from_native(N), native_modules => []}
     || N <- lists:sort(Names)
    ].

%% Load what this node would otherwise load on first use, from files that a build is
%% about to replace or has replaced.
-spec load_all_previous(file:filename()) -> ok.
load_all_previous(ProjectPath) ->
    BuildDir = build_dir(ProjectPath),
    ok = load_previous_natives(BuildDir),
    InUse = lists:usort([Ebin || {_, Ebin} <- loaded_package_modules(BuildDir)]),
    lists:foreach(
        fun(Ebin) ->
            %% One that does not load now would not have later either.
            [code:ensure_loaded(M) || M <- beam_modules(Ebin)]
        end,
        InUse
    ).

%% Classes are loaded when they are activated; a `native/` module is not.
-spec load_previous_natives(file:filename()) -> ok.
load_previous_natives(BuildDir) ->
    lists:foreach(
        fun(#code{module = Module, file = File, binary = Binary}) ->
            code:is_loaded(Module) =:= false andalso
                beamtalk_repl_loader_support:load_module_binary(Module, File, Binary)
        end,
        [Row || #code{kind = native} = Row <- rows(BuildDir)]
    ).

-spec build(file:filename()) -> ok | {error, #beamtalk_error{}}.
build(ProjectPath) ->
    case beamtalk_compiler_port:cli_binary() of
        error ->
            {error,
                build_error(
                    ProjectPath,
                    <<"the `beamtalk` command was not found">>,
                    <<"Run `beamtalk build` in the project directory, then sync again">>
                )};
        {ok, Cli} ->
            ?LOG_INFO("A dependency of ~ts changed; building", [ProjectPath], #{
                domain => [beamtalk, runtime]
            }),
            case beamtalk_workspace_dependency_build:run(Cli, ProjectPath) of
                ok ->
                    ok;
                {error, Output} ->
                    {error,
                        build_error(
                            ProjectPath,
                            Output,
                            <<
                                "Fix it and sync again. If it needs your terminal's settings (an SSH "
                                "agent), run `beamtalk deps build` in the project directory first"
                            >>
                        )}
            end
    end.

-spec build_error(file:filename(), binary(), binary()) -> #beamtalk_error{}.
build_error(ProjectPath, Reason, Hint) ->
    beamtalk_repl_errors:make(
        dependency_build_failed,
        'Workspace',
        iolist_to_binary([
            "The changed dependencies of ",
            beamtalk_native_text:from_native(filename:dirname(build_dir(ProjectPath))),
            " could not be built, so nothing was loaded and the previous code goes on: ",
            Reason
        ]),
        Hint
    ).

%%% ============================================================================
%%% Loading
%%% ============================================================================

-doc """
Load the dependency code of the project at `ProjectPath` that differs from what
this node has loaded, and remove the classes and `native/` modules that no
dependency has any more. `Dependencies` is the answer of `build_if_changed/1`.

Answers the names of the dependencies that changed, the modules that could not be
loaded when they were first tried, and warnings. An `{error, _}` means that all of
the previous code goes on.
""".
-spec load_changed(file:filename(), [dependency()], beamtalk_repl_loader_support:load_wait()) ->
    {ok, loaded()}
    | {error, #beamtalk_error{}}.
load_changed(ProjectPath, Dependencies, LoadWait) ->
    BuildDir = build_dir(ProjectPath),
    case has_table() andalso ets:member(?TABLE, BuildDir) of
        false ->
            %% Nothing of this project is loaded yet, so there is nothing to replace.
            Errors = beamtalk_workspace_bootstrap:activate_dependency_modules(ProjectPath),
            {ok, #{reloaded => [], recompile => false, errors => Errors, warnings => []}};
        true ->
            case changed_packages(BuildDir) of
                [] ->
                    load_changed_code(BuildDir, Dependencies, LoadWait);
                Packages ->
                    ok = load_previous_natives(BuildDir),
                    {error, package_error(Packages)}
            end
    end.

-spec load_changed_code(
    file:filename(), [dependency()], beamtalk_repl_loader_support:load_wait()
) ->
    {ok, loaded()}
    | {error, #beamtalk_error{}}.
load_changed_code(BuildDir, Dependencies, LoadWait) ->
    ok = add_code_paths(BuildDir, Dependencies),
    New = changed_files(BuildDir, Dependencies),
    New =/= [] andalso load_previous_natives(BuildDir),
    case install_all(New, LoadWait, []) of
        ok ->
            Gone = [
                Row
             || #code{file = File} = Row <- rows(BuildDir), not filelib:is_regular(File)
            ],
            Pending = project_pending(BuildDir),
            %% Before the table says that this code is loaded: this process can be
            %% stopped at any point, and the project's files must be compiled then too.
            true = ets:insert(?TABLE, {project_pending, {project_pending, BuildDir}}),
            lists:foreach(fun({Code, _Previous}) -> loaded(Code) end, New),
            {Removed, Warnings} = remove_all(Gone),
            Changed = lists:usort([D || {#code{dependency = D}, _} <- New] ++ owners(Removed)),
            Changed =:= [] andalso not Pending andalso project_loaded(BuildDir),
            ok = refresh_metadata(BuildDir, Changed),
            Errors = [
                {Module, Reason}
             || #code{module = Module, error = Reason} <- rows(BuildDir), Reason =/= undefined
            ],
            {ok, #{
                %% In build order; one that is no longer a dependency comes last.
                reloaded => [N || #{name := N} <- Dependencies, lists:member(N, Changed)] ++
                    (Changed -- [N || #{name := N} <- Dependencies]),
                recompile => project_pending(BuildDir),
                errors => Errors,
                warnings => Warnings
            }};
        {error, _} = Error ->
            Error
    end.

-spec project_pending(file:filename()) -> boolean().
project_pending(BuildDir) ->
    ets:member(?TABLE, {project_pending, BuildDir}).

-doc """
Say that all files of the project at `ProjectPath` were compiled again, after a
`load_changed/3` that answered `recompile => true`.
""".
-spec project_compiled(file:filename()) -> ok.
project_compiled(ProjectPath) ->
    project_loaded(build_dir(ProjectPath)).

-spec project_loaded(file:filename()) -> ok.
project_loaded(BuildDir) ->
    true = ets:delete(?TABLE, {project_pending, BuildDir}),
    ok.

%% Once nothing can be undone any more: `Code` is what the node runs.
-spec loaded(#code{}) -> ok.
loaded(#code{kind = Kind, module = Module, file = File} = Code) ->
    true = ets:insert(?TABLE, Code),
    case Kind of
        native ->
            ok;
        class ->
            beamtalk_repl_loader_support:track_module_protocols(Module, source_path(Module, File))
    end.

%% The files whose code this node has not loaded, in load order, with the row of
%% the code each one replaces (`undefined` for a new module).
-spec changed_files(file:filename(), [dependency()]) -> [{#code{}, #code{} | undefined}].
changed_files(BuildDir, Dependencies) ->
    NativeEbin = native_ebin(BuildDir),
    Natives = lists:flatmap(
        fun(#{name := Name, native_modules := Modules}) ->
            % elp:fixme W0023 intentional atom creation
            Atoms = [binary_to_atom(M) || M <- Modules],
            changed_in(BuildDir, NativeEbin, Name, native, Atoms)
        end,
        Dependencies
    ),
    Classes = lists:flatmap(
        fun(#{name := Name}) ->
            Ebin = dependency_ebin(BuildDir, Name),
            Modules = beamtalk_module_activation:find_bt_modules_in_dir(Ebin),
            Changed = changed_in(BuildDir, Ebin, Name, class, Modules),
            ByModule = #{M => Entry || {#code{module = M}, _} = Entry <- Changed},
            %% Superclasses first.
            [
                maps:get(M, ByModule)
             || M <- beamtalk_module_activation:sort_modules_by_dependency(
                    Ebin, [M || {#code{module = M}, _} <- Changed]
                )
            ]
        end,
        Dependencies
    ),
    Natives ++ Classes.

-spec changed_in(file:filename(), file:filename(), binary(), class | native, [module()]) ->
    [{#code{}, #code{} | undefined}].
changed_in(BuildDir, Ebin, Name, Kind, Modules) ->
    lists:filtermap(
        fun(Module) ->
            File = filename:join(Ebin, atom_to_list(Module) ++ ".beam"),
            Previous =
                case ets:lookup(?TABLE, Module) of
                    [Row] -> Row;
                    [] -> undefined
                end,
            changed_file(Previous, #code{
                module = Module,
                build_dir = BuildDir,
                dependency = Name,
                kind = Kind,
                file = File,
                stamp = stamp(File)
            })
        end,
        Modules
    ).

-spec changed_file(#code{} | undefined, #code{}) -> {true, {#code{}, #code{} | undefined}} | false.
changed_file(_Previous, #code{stamp = undefined}) ->
    %% Not there: a module that is gone, or a directory that was never built.
    false;
changed_file(#code{build_dir = Other}, #code{build_dir = BuildDir}) when Other =/= BuildDir ->
    %% Another project of this workspace brought the module; it stays.
    false;
changed_file(#code{stamp = Stamp} = Previous, #code{stamp = Stamp, dependency = Name}) when
    Stamp =/= recent
->
    ets:insert(?TABLE, Previous#code{dependency = Name}),
    false;
changed_file(Previous, #code{module = Module, file = File} = Code) ->
    {ok, Binary} = file:read_file(File),
    {ok, {Module, Md5}} = beam_lib:md5(Binary),
    New = Code#code{binary = Binary, md5 = Md5},
    case Previous of
        #code{md5 = Md5, error = undefined} ->
            %% Written again with the same code.
            ets:insert(?TABLE, New),
            false;
        undefined ->
            case code:is_loaded(Module) of
                false -> {true, {New, undefined}};
                %% Loaded from elsewhere, before this project had such a module.
                {file, _} -> false
            end;
        _ ->
            {true, {New, Previous}}
    end.

%% Load every file, or on the first failure go back to the previous code.
-spec install_all(
    [{#code{}, #code{} | undefined}],
    beamtalk_repl_loader_support:load_wait(),
    [{#code{}, #code{} | undefined}]
) -> ok | {error, #beamtalk_error{}}.
install_all([], _LoadWait, _Installed) ->
    ok;
install_all([{Code, _} = Entry | Rest], LoadWait, Installed) ->
    case install(Code, LoadWait) of
        ok ->
            install_all(Rest, LoadWait, [Entry | Installed]);
        {error, Reason} ->
            %% The failed module too: it can fail after it was loaded.
            Lost = lists:flatmap(
                fun({New, Previous}) -> restore(New, Previous, LoadWait) end,
                [Entry | Installed]
            ),
            {error, load_error(Code, Reason, Lost)}
    end.

-spec install(#code{}, beamtalk_repl_loader_support:load_wait()) -> ok | {error, term()}.
install(#code{kind = native, module = Module, file = File, binary = Binary}, LoadWait) ->
    beamtalk_repl_loader_support:with_load_wait(LoadWait, fun() ->
        case beamtalk_repl_loader_support:load_module_binary(Module, File, Binary) of
            {module, Module} -> ok;
            {error, Reason} -> {error, {load_error, Reason}}
        end
    end);
install(#code{kind = class, module = Module, file = File, binary = Binary}, LoadWait) ->
    Classes = classes_of(Binary),
    Step = #{
        module => Module,
        classes => Classes,
        binary => Binary,
        source_path => source_path(Module, File),
        sources => []
    },
    %% The `.beam` is the module's file, as when it was first activated: its
    %% classes find their source and documentation through it.
    Opts = #{load => load_kind(Classes), load_path => File},
    beamtalk_repl_loader_support:run_edit(
        beamtalk_repl_loader_support:class_keys(Classes),
        fun() ->
            beamtalk_repl_loader_support:with_load_wait(LoadWait, fun() ->
                beamtalk_repl_loader_recheck:prime_shape_capture(Classes),
                case beamtalk_repl_loader_support:install_step(Step, Opts) of
                    {ok, _Warnings} -> ok;
                    {error, _} = Error -> Error
                end
            end)
        end,
        fun(Refusal) -> {error, Refusal} end
    ).

%% A module without a class defines a protocol or a type alias.
-spec load_kind([map()]) -> class | scoped.
load_kind([]) -> scoped;
load_kind([_ | _]) -> class.

%% Undo one install. Answers the module if its previous code did not come back.
-spec restore(#code{}, #code{} | undefined, beamtalk_repl_loader_support:load_wait()) ->
    [module()].
restore(#code{module = Module, md5 = New} = Code, Previous, LoadWait) ->
    case {loaded_md5(Module), Previous} of
        {Live, _} when Live =/= New ->
            %% The load failed before it replaced anything.
            [];
        {_, #code{binary = Binary} = Row} when is_binary(Binary) ->
            case install(Row, LoadWait) of
                ok ->
                    [];
                {error, Reason} ->
                    ?LOG_ERROR(
                        "Previous code of dependency module ~p not restored: ~tp",
                        [Module, Reason],
                        #{domain => [beamtalk, runtime]}
                    ),
                    [Module]
            end;
        {_, undefined} ->
            _ = remove_all([Code]),
            [];
        _ ->
            [Module]
    end.

-spec load_error(#code{}, term(), [module()]) -> #beamtalk_error{}.
load_error(#code{module = Module, dependency = Name}, Reason, Lost) ->
    #beamtalk_error{message = Message} = beamtalk_repl_errors:ensure_structured_error(Reason),
    #{message := Text} = beamtalk_repl_errors:normalize_diagnostic(#{message => Message}),
    {Outcome, Hint} =
        case Lost of
            [] ->
                {<<"Nothing was loaded and the previous code goes on">>,
                    <<"Fix the dependency and sync again">>};
            _ ->
                {
                    iolist_to_binary([
                        "The previous code of ",
                        lists:join(", ", [atom_to_binary(M) || M <- lists:usort(Lost)]),
                        " could not be restored"
                    ]),
                    <<"Restart the workspace">>
                }
        end,
    beamtalk_repl_errors:make(
        dependency_load_failed,
        'Workspace',
        iolist_to_binary([
            "Dependency '",
            Name,
            "' could not be loaded (module ",
            atom_to_binary(Module),
            "): ",
            Text,
            ". ",
            Outcome
        ]),
        Hint
    ).

%%% ============================================================================
%%% Modules that are gone
%%% ============================================================================

%% Remove modules no dependency has any more, as for a deleted file of the project
%% itself. Answers those removed and a warning for each class that refused, which the
%% next sync tries again.
-spec remove_all([#code{}]) -> {[#code{}], [binary()]}.
remove_all([]) ->
    {[], []};
remove_all(Gone) ->
    ModToClass = beamtalk_workspace_module_removal:module_to_class_name_map(),
    Results = [{Row, remove(Row, ModToClass)} || Row <- Gone],
    {
        [Row || {Row, ok} <- Results],
        [
            refusal_warning(Class, Name, Reason)
         || {#code{dependency = Name}, {refused, Class, Reason}} <- Results
        ]
    }.

-spec remove(#code{}, #{atom() => binary()}) -> ok | {refused, binary(), #beamtalk_error{}}.
remove(#code{module = Module, kind = Kind}, ModToClass) ->
    Result =
        case Kind of
            native -> beamtalk_workspace_module_removal:remove_native(Module);
            class -> beamtalk_workspace_module_removal:remove_class(Module, ModToClass)
        end,
    case Result of
        ok ->
            true = ets:delete(?TABLE, Module),
            ok;
        {refused, _, _} ->
            Result
    end.

-spec refusal_warning(binary(), binary() | undefined, #beamtalk_error{}) -> binary().
refusal_warning(Class, Name, #beamtalk_error{message = Message}) ->
    #{message := Text} = beamtalk_repl_errors:normalize_diagnostic(#{message => Message}),
    iolist_to_binary([
        "Class ", Class, " is no longer part of dependency '", Name, "' but stays loaded: ", Text
    ]).

%% The dependencies `Rows` belonged to. A `native/` module that went before any sync
%% had asked whose it is has none.
-spec owners([#code{}]) -> [binary()].
owners(Rows) ->
    [Name || #code{dependency = Name} <- Rows, is_binary(Name)].

%%% ============================================================================
%%% rebar3 packages
%%% ============================================================================

%% The rebar3 packages in use whose code on disk is no longer the loaded one, with
%% a module of each. A module is compared once; after that its file's stamp tells.
-spec changed_packages(file:filename()) -> [{binary(), module()}].
changed_packages(BuildDir) ->
    lists:ukeysort(1, [
        {package_name(Ebin), Module}
     || {Module, Ebin} <- lists:sort(loaded_package_modules(BuildDir)),
        not same_package_code(BuildDir, Module, Ebin)
    ]).

-spec same_package_code(file:filename(), module(), file:filename()) -> boolean().
same_package_code(BuildDir, Module, Ebin) ->
    File = filename:join(Ebin, atom_to_list(Module) ++ ".beam"),
    case {stamp(File), ets:lookup(?TABLE, Module)} of
        {undefined, _} ->
            %% The new version has no such module; it is never called from there.
            true;
        {Stamp, [#code{stamp = Stamp}]} when Stamp =/= recent ->
            true;
        {Stamp, _} ->
            Loaded = loaded_md5(Module),
            case beam_lib:md5(File) of
                {ok, {Module, Loaded}} ->
                    true = ets:insert(?TABLE, #code{
                        module = Module,
                        build_dir = BuildDir,
                        dependency = package_name(Ebin),
                        kind = package,
                        file = File,
                        stamp = Stamp,
                        md5 = Loaded
                    });
                _ ->
                    false
            end
    end.

%% The loaded modules of this project's rebar3 packages, with their `ebin`.
-spec loaded_package_modules(file:filename()) -> [{module(), file:filename()}].
loaded_package_modules(BuildDir) ->
    Lib = filename:join([BuildDir, "dev", "native", "default", "lib"]) ++ "/",
    [
        {Module, filename:dirname(filename:join([File]))}
     || {Module, File} <- code:all_loaded(),
        is_list(File),
        lists:prefix(Lib, filename:join([File]))
    ].

-spec package_name(file:filename()) -> binary().
package_name(Ebin) ->
    beamtalk_native_text:from_native(filename:basename(filename:dirname(Ebin))).

-spec package_error([{binary(), module()}]) -> #beamtalk_error{}.
package_error(Packages) ->
    beamtalk_repl_errors:make(
        dependency_load_failed,
        'Workspace',
        iolist_to_binary([
            "A native package that is in use changed: ",
            lists:join(", ", [
                [Name, " (module ", atom_to_binary(Module), ")"]
             || {Name, Module} <- Packages
            ]),
            ". A sync cannot replace it, so nothing was loaded and the previous code goes on"
        ]),
        <<"Restart the workspace to use the new version">>
    ).

%%% ============================================================================
%%% The record of loaded code
%%% ============================================================================

-doc """
Record the dependency code of the project at `ProjectPath` that was just activated
(`beamtalk_workspace_bootstrap:activate_dependency_modules/1`), with `Errors` the
modules that could not be. Without a workspace nothing is recorded: a table made here
would belong to the calling process and outlive the project (BT-6888).
""".
-spec record_activated(file:filename(), [{atom(), term()}]) -> ok.
record_activated(ProjectPath, Errors) ->
    case has_table() of
        true -> record_activated(ProjectPath, build_dir(ProjectPath), Errors);
        false -> ok
    end.

-spec record_activated(file:filename(), file:filename(), [{atom(), term()}]) -> ok.
record_activated(ProjectPath, BuildDir, Errors) ->
    lists:foreach(
        fun(#{name := Name}) ->
            Ebin = dependency_ebin(BuildDir, Name),
            lists:foreach(
                fun(Module) -> record_module(BuildDir, Ebin, Name, class, Module, Errors) end,
                beamtalk_module_activation:find_bt_modules_in_dir(Ebin)
            )
        end,
        built_dependencies(ProjectPath)
    ),
    %% One directory for the dependencies' `native/` modules and the project's own,
    %% which the project sync compiles itself.
    Own = [
        filename:basename(File, ".erl")
     || File <- beamtalk_workspace_project_files:find_erl_files(
            filename:join(filename:dirname(BuildDir), "native"), true
        )
    ],
    Ebin = native_ebin(BuildDir),
    lists:foreach(
        fun(Module) -> record_module(BuildDir, Ebin, undefined, native, Module, []) end,
        [M || M <- beam_modules(Ebin), not lists:member(atom_to_list(M), Own)]
    ),
    %% From here on, a sync loads what changed.
    true = ets:insert(?TABLE, {activated, BuildDir}),
    ok.

-spec record_module(
    file:filename(), file:filename(), binary() | undefined, class | native, module(), [
        {atom(), term()}
    ]
) -> ok.
record_module(BuildDir, Ebin, Name, Kind, Module, Errors) ->
    File = filename:join(Ebin, atom_to_list(Module) ++ ".beam"),
    %% The stamp first: a file replaced after it counts as changed.
    Code = #code{
        module = Module,
        build_dir = BuildDir,
        dependency = Name,
        kind = Kind,
        file = File,
        stamp = stamp(File)
    },
    case {ets:lookup(?TABLE, Module), lists:keyfind(Module, 1, Errors), code:is_loaded(Module)} of
        {[_], _, _} ->
            %% Another project of this workspace brought the module.
            ok;
        {[], {Module, Reason}, _} ->
            true = ets:insert(?TABLE, Code#code{error = Reason}),
            ok;
        {[], false, false} when Kind =:= class ->
            ok;
        {[], false, Loaded} ->
            SameFile =
                case Loaded of
                    false -> true;
                    {file, Path} when is_list(Path) -> filename:join([Path]) =:= File;
                    {file, _} -> false
                end,
            case SameFile andalso file:read_file(File) of
                {ok, Binary} ->
                    {ok, {Module, Md5}} = beam_lib:md5(Binary),
                    true = ets:insert(?TABLE, Code#code{binary = Binary, md5 = Md5}),
                    ok;
                _ ->
                    ok
            end
    end.

%% The rows of a project's dependencies, without its rebar3 packages.
-spec rows(file:filename()) -> [#code{}].
rows(BuildDir) ->
    case has_table() of
        false ->
            [];
        true ->
            [
                Row
             || #code{build_dir = Dir, kind = Kind} = Row <- ets:tab2list(?TABLE),
                Dir =:= BuildDir,
                Kind =/= package
            ]
    end.

%%% ============================================================================
%%% Files
%%% ============================================================================

%% The project's `_build`, in one spelling whether the path ends in `/.` or not.
-spec build_dir(file:filename()) -> file:filename().
build_dir(ProjectPath) ->
    filename:join([filename:absname(ProjectPath), "_build"]).

-spec native_ebin(file:filename()) -> file:filename().
native_ebin(BuildDir) ->
    filename:join([BuildDir, "dev", "native", "ebin"]).

-spec dependency_ebin(file:filename(), binary()) -> file:filename().
dependency_ebin(BuildDir, Name) ->
    filename:join([BuildDir, "deps", beamtalk_native_text:to_native(Name), "ebin"]).

-spec beam_modules(file:filename()) -> [module()].
beam_modules(Ebin) ->
    [
        % elp:fixme W0023 intentional atom creation
        list_to_atom(filename:basename(File, ".beam"))
     || File <- filelib:wildcard(filename:join(Ebin, "*.beam"))
    ].

%% What changes when a file is written or replaced. The times are whole seconds, and
%% a new file can get the inode of the one before it.
-spec stamp(file:filename()) -> stamp() | undefined.
stamp(File) ->
    Now = os:system_time(second),
    case file:read_file_info(File, [raw, {time, posix}]) of
        {ok, #file_info{type = regular, ctime = C}} when C >= Now - 1 ->
            recent;
        {ok, #file_info{type = regular, size = Size, mtime = M, ctime = C, inode = I}} ->
            {Size, M, C, I};
        _ ->
            undefined
    end.

-spec loaded_md5(module()) -> binary() | undefined.
loaded_md5(Module) ->
    try
        erlang:get_module_info(Module, md5)
    catch
        error:badarg -> undefined
    end.

-spec classes_of(binary()) -> [#{name := string(), superclass := string()}].
classes_of(Binary) ->
    {ok, {_, [{attributes, Attributes}]}} = beam_lib:chunks(Binary, [attributes]),
    [
        #{name => atom_to_list(Name), superclass => atom_to_list(Superclass)}
     || {Name, Superclass} <- proplists:get_value(beamtalk_class, Attributes, [])
    ].

%% The `.bt` file a class module says it is from. A new one is not loaded yet, so
%% its attribute is read from the file, against the root the build noted beside it.
-spec source_path(module(), file:filename()) -> file:filename() | undefined.
source_path(Module, File) ->
    case beamtalk_reflection:source_file_bytes_from_beam(Module, File) of
        nil -> undefined;
        Path -> beamtalk_native_text:to_native(Path)
    end.

%% New dependencies are not on the code path yet.
-spec add_code_paths(file:filename(), [dependency()]) -> ok.
add_code_paths(BuildDir, Dependencies) ->
    Dirs =
        [dependency_ebin(BuildDir, Name) || #{name := Name} <- Dependencies] ++
            [native_ebin(BuildDir)] ++
            filelib:wildcard(filename:join([BuildDir, "dev/native/default/lib/*/ebin"])),
    ok = code:add_pathsz([Dir || Dir <- Dirs, filelib:is_dir(Dir)]).

%% `Package named:` and friends read a dependency's `.app` as it was loaded.
-spec refresh_metadata(file:filename(), [binary()]) -> ok.
refresh_metadata(BuildDir, Changed) ->
    lists:foreach(
        fun(Name) ->
            Ebin = dependency_ebin(BuildDir, Name),
            lists:foreach(
                fun(File) ->
                    % elp:fixme W0023 intentional atom creation
                    _ = application:unload(list_to_atom(filename:basename(File, ".app")))
                end,
                filelib:wildcard(filename:join(Ebin, "*.app"))
            ),
            {ok, _} = beamtalk_module_activation:load_app_from_ebin(Ebin)
        end,
        Changed
    ).
