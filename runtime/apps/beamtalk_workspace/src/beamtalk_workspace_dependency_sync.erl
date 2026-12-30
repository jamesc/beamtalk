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

Of the project's files those are compiled again that the changed code can reach
(`unaffected/2`, BT-7365).

Either all of it is loaded or none: a failed build loads nothing, and when a module
fails to load, those loaded before it get their previous code back.

What this node loaded is kept in a table (`ensure_table/0`), one row per module, not
read back from the running modules: a method the user changed live makes a class
differ from its file without the file having changed, and must stay. The row also
holds the file's bytes, since after a build the previous code is nowhere else.

A module that a dependency has no more is unloaded with `remove_gone/2`, once the project's files are
loaded: until then the project's old code runs, which can name its class (BT-7464). And only when
nothing uses it (BT-7365). While an
actor or another process runs it, it stays, and no process is ended for it; each sync tries
again. When its class is in another module now, new code runs that one, and the old module also
stays when a block that is kept anywhere could still need it.

The changed modules of rebar3 packages (`[native.dependencies]`) are loaded last, in
one step. A process that still runs their code from two versions ago is not ended:
the whole sync is refused instead, before anything is loaded.
""".

-include_lib("kernel/include/logger.hrl").
-include_lib("kernel/include/file.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

-export_type([loaded/0, gone/0]).

-export([
    ensure_table/0,
    load_order/1,
    record_activated/3,
    build_if_changed/1,
    load_changed/3,
    remove_gone/2,
    loaded_binary/1,
    project_compiled/1,
    unaffected/2
]).

-define(TABLE, beamtalk_workspace_dependency_code).
%% How often a build that is overtaken by another change is tried again.
-define(BUILD_ATTEMPTS, 3).
-define(NOTHING_LOADED, ", so nothing was loaded and the previous code goes on: ").
-define(RESTART_HINT, <<"Restart the workspace to use the new version">>).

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
    %% The `.bt` file of a class module. Kept, because the module tells it only with the
    %% help of a file beside it, and a build deletes both with the dependency.
    source :: file:filename() | undefined,
    stamp :: stamp() | undefined,
    md5 :: binary() | undefined,
    %% The previous code, to go back to. Not kept for a rebar3 package.
    binary :: binary() | undefined,
    %% The protocols the module defines.
    protocols = [] :: [binary()],
    %% Those of the class, for its subclasses: an edit can replace the module.
    field_kinds = #{} :: beamtalk_class_heritage:field_kinds(),
    %% Why the module could not be loaded.
    error :: term(),
    %% The dependency has it no more, and a sync could not take it out: something uses it, or
    %% (`kept`) it stays until the workspace ends.
    gone = false :: boolean() | kept
}).

-type loaded() :: #{
    reloaded := [binary()],
    %% Whether the project's files are still to be compiled against dependency code
    %% that this sync, or an earlier one that was stopped, has loaded, or in another
    %% order of the dependencies.
    recompile := boolean(),
    errors := [{atom(), term()}],
    warnings := [binary()],
    gone := gone()
}.
%% What no dependency has any more, for `remove_gone/2`: the modules, the classes that are still in
%% one of them, and the files that they were compiled from.
-type gone() :: #{
    build_dir := file:filename(),
    rows := [#code{}],
    modules := [module()],
    classes := [binary()],
    protocols := [binary()],
    sources := [file:filename()]
}.
%% Of `code:prepare_loading/1`; `none` for no modules.
-type prepared() :: none | term().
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
answer the dependencies, each after those it depends on, and what the build says
about packages whose version another one raised or `[overrides]` sets.

If the build fails, the running code is whole: all of the previous code is in
memory by then, also what had not been used yet.
""".
-spec build_if_changed(file:filename()) ->
    {ok, beamtalk_compiler:dependency_state(), [binary()]} | {error, #beamtalk_error{}}.
build_if_changed(ProjectPath) ->
    build_if_changed(ProjectPath, ?BUILD_ATTEMPTS, []).

-spec build_if_changed(file:filename(), non_neg_integer(), [binary()]) ->
    {ok, beamtalk_compiler:dependency_state(), [binary()]} | {error, #beamtalk_error{}}.
build_if_changed(ProjectPath, Attempts, Notes) ->
    case beamtalk_compiler:dependency_state(beamtalk_native_text:from_native(ProjectPath)) of
        {ok, #{current := true} = State} ->
            {ok, State, Notes};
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
                {ok, More} -> build_if_changed(ProjectPath, Attempts - 1, Notes ++ More);
                {error, _} = Error -> Error
            end;
        {error, Reason, Detail} ->
            %% As for `min-beamtalk`: a port that cannot answer is reported by the
            %% compiles that follow. What `_build/` holds is still compared.
            ok = log_no_state("not checked for changes", Reason, Detail),
            State = #{
                current => true,
                dependencies => built_dependencies(ProjectPath),
                packages => []
            },
            {ok, State, Notes}
    end.

-spec log_no_state(string(), atom(), binary()) -> ok.
log_no_state(What, Reason, Detail) ->
    ?LOG_WARNING("Dependencies ~ts: ~p ~ts", [What, Reason, Detail], #{
        domain => [beamtalk, runtime]
    }).

-doc """
The directories under `_build/deps` of the built dependencies of the project at
`ProjectPath`, each after those it depends on: the order in which they are loaded at
the workspace's start as in a sync (BT-6925). By name on a node without a compiler.
""".
-spec load_order(file:filename()) -> [file:filename()].
load_order(ProjectPath) ->
    case built_dependencies(ProjectPath) of
        [_, _ | _] = Built ->
            Dependencies =
                case
                    beamtalk_compiler:dependency_state(
                        beamtalk_native_text:from_native(ProjectPath)
                    )
                of
                    {ok, #{dependencies := InOrder}} ->
                        InOrder;
                    {error, Reason, Detail} ->
                        ok = log_no_state("loaded in no known order", Reason, Detail),
                        Built
                end,
            [beamtalk_native_text:to_native(Name) || #{name := Name} <- Dependencies];
        %% One has no order; its name is found again in the directory.
        _ ->
            []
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

-spec build(file:filename()) -> {ok, [binary()]} | {error, #beamtalk_error{}}.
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
                {ok, Notes} ->
                    {ok, Notes};
                {refused, Why} ->
                    {error, build_error(ProjectPath, Why, <<"After that, sync again">>)};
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
this node has loaded. `State` is the answer of `build_if_changed/1`. The classes and
`native/` modules that no dependency has any more are only named (`gone`):
`remove_gone/2` takes them out.

Answers the names of the dependencies that changed, the modules that could not be
loaded when they were first tried, and warnings. An `{error, _}` means that all of
the previous code goes on.
""".
-spec load_changed(
    file:filename(),
    beamtalk_compiler:dependency_state(),
    beamtalk_repl_loader_support:load_wait()
) ->
    {ok, loaded()}
    | {error, #beamtalk_error{}}.
load_changed(ProjectPath, #{dependencies := Dependencies, packages := Names}, LoadWait) ->
    BuildDir = build_dir(ProjectPath),
    case has_table() andalso ets:member(?TABLE, BuildDir) of
        false ->
            %% Nothing of this project is loaded yet, so there is nothing to replace.
            Errors = beamtalk_workspace_bootstrap:activate_dependency_modules(ProjectPath),
            {ok, #{
                reloaded => [],
                recompile => false,
                errors => Errors,
                warnings => [],
                gone => gone(BuildDir, [])
            }};
        true ->
            ok = add_code_paths(BuildDir, Dependencies),
            Files = changed_files(BuildDir, Dependencies),
            Changed = changed_packages(BuildDir),
            maybe
                ok ?= check_taken_names(ProjectPath, element(1, Files)),
                {ok, Prepared} ?= prepare_packages(Changed, LoadWait),
                {ok, Started} ?= start_added_packages(Names),
                case
                    load_changed_code(
                        BuildDir, Dependencies, Files, {Changed, Prepared}, LoadWait
                    )
                of
                    {ok, _} = Loaded ->
                        Loaded;
                    {error, _} = Failed ->
                        ok = stop_packages(Started),
                        Failed
                end
            else
                {error, _} = Error ->
                    ok = load_previous_natives(BuildDir),
                    Error
            end
    end.

%%% A class of the project whose file is gone, and that a dependency has now (BT-7464). The name is
%%% never missing: the dependency's class takes it in one write. But it comes before the project's
%%% files are compiled, so until those are loaded the old code of the project sends to it. That goes
%%% well if the new class understands all that the old one did. If not, the sync is refused.

-spec check_taken_names(file:filename(), [{#code{}, #code{} | undefined}]) ->
    ok | {error, #beamtalk_error{}}.
check_taken_names(ProjectPath, New) ->
    Taken = [
        {Class, Name, Missing}
     || {#code{kind = class, module = Module, dependency = Name, binary = Binary}, _} <- New,
        {Class, _} <- superclasses(Binary),
        {ok, Old} <- [beamtalk_class_metadata:lookup_module(Class)],
        Old =/= Module,
        not ets:member(?TABLE, Old),
        Missing <- [not_understood(class_meta(Module, Binary), Old)],
        Missing =/= []
    ],
    case Taken =/= [] andalso [T || {Class, _, _} = T <- Taken, is_gone(ProjectPath, Class)] of
        [First | _] -> {error, taken_name_error(First)};
        _ -> ok
    end.

%% The messages, with `class` before those of the class side, and the fields that the class in the
%% loaded module `Old` has and the one of `New` has not. It counts as one if the superclass is
%% another, since what that has isn't compared.
-spec not_understood(map() | unknown, module()) -> [binary()].
not_understood(New, Old) ->
    case New =/= unknown andalso erlang:function_exported(Old, '__beamtalk_meta', 0) of
        false ->
            [];
        true ->
            Before = Old:'__beamtalk_meta'(),
            Lost = fun(Key, Names) ->
                Names(maps:get(Key, Before, [])) -- Names(maps:get(Key, New, []))
            end,
            Keys = fun
                (Map) when is_map(Map) -> maps:keys(Map);
                (List) -> List
            end,
            [atom_to_binary(M) || M <- lists:sort(Lost(method_info, Keys))] ++
                [
                    <<"class ", (atom_to_binary(M))/binary>>
                 || M <- lists:sort(Lost(class_method_info, Keys))
                ] ++
                [<<"field ", (atom_to_binary(F))/binary>> || F <- Lost(fields, Keys)] ++
                [
                    <<"superclass ", (atom_to_binary(Super))/binary>>
                 || #{superclass := Super} <- [Before],
                    is_atom(Super),
                    maps:get(superclass, New, Super) =/= Super
                ]
    end.

%% What `__beamtalk_meta/0` of a module answers that is not loaded: a constant.
-spec class_meta(module(), binary()) -> map() | unknown.
class_meta(Module, Binary) ->
    maybe
        {beam_file, Module, _, _, _, Functions} ?= beam_disasm:file(Binary),
        {_, _, _, _, Code} ?= lists:keyfind('__beamtalk_meta', 2, Functions),
        [Meta | _] ?= [Map || {move, {literal, Map}, _} <- Code, is_map(Map)],
        Meta
    else
        _ -> unknown
    end.

%% Whether the class is one of the project's, and no file of it has the class any more. When one
%% has, both packages have the class: the project's is loaded after the dependency's.
-spec is_gone(file:filename(), atom()) -> boolean().
is_gone(ProjectPath, Class) ->
    Name = atom_to_binary(Class),
    Root = beamtalk_source_path:absname(ProjectPath),
    case beamtalk_repl_loader_changelog_entries:class_source_file(Name) of
        nil ->
            false;
        Source ->
            File = beamtalk_repl_paths:project_file(beamtalk_native_text:to_native(Source)),
            beamtalk_workspace_file:path_inside(Root, File) andalso
                not lists:any(
                    fun(Path) ->
                        lists:keymember(
                            Name, 1, beamtalk_workspace_project_files:extract_bt_class_infos(Path)
                        )
                    end,
                    bt_files(Root)
                )
    end.

-spec bt_files(file:filename()) -> [file:filename()].
bt_files(Root) ->
    #{files := Found} =
        beamtalk_workspace_project_files:scan(filename:join(Root, "src"), ".bt"),
    [Path || #{path := Path} <- Found].

-spec taken_name_error({atom(), binary(), [binary(), ...]}) -> #beamtalk_error{}.
taken_name_error({Class, Dependency, Missing}) ->
    Name = atom_to_binary(Class),
    Shown = lists:sublist(Missing, 5),
    beamtalk_repl_errors:make(
        dependency_load_failed,
        'Workspace',
        iolist_to_binary([
            "Class ",
            Name,
            " is loaded from a file that the project has no more, and dependency '",
            Dependency,
            "' has a class of that name now that differs: it has no ",
            lists:join(", ", Shown),
            [[" and ", integer_to_binary(N), " more"] || N <- [length(Missing) - 5], N > 0],
            ". The code of the project that runs would send to that class before its new code is"
            " loaded, so nothing was loaded and the previous code goes on"
        ]),
        iolist_to_binary([
            "Do it in two steps: go back to the version of '",
            Dependency,
            "' without ",
            Name,
            " and sync, then take the new version and sync again. Or restart the workspace"
        ])
    ).

%% What an install took from a class: `dropped/2`.
-type dropped() :: #{
    class := binary(),
    source := string(),
    %% Whether it ran with this text, and not with the one of its file.
    changed := boolean(),
    entries := [beamtalk_workspace_changelog:entry()]
}.
%% New code, what it replaced, and what it took from the classes.
-type installed() :: {#code{}, #code{} | undefined, [dropped()]}.
%% After undoing installs: the modules whose previous code did not come back, the changes that
%% have to be made to the previous code again, and those that cannot be.
-type undone() :: #{modules := [module()], back := [dropped()], lost := [dropped()]}.

-spec load_changed_code(
    file:filename(),
    [dependency()],
    {[{#code{}, #code{} | undefined}], #{file:filename() => true}},
    {[#code{}], prepared()},
    beamtalk_repl_loader_support:load_wait()
) ->
    {ok, loaded()}
    | {error, #beamtalk_error{}}.
load_changed_code(BuildDir, Dependencies, {New, Present}, {Packages, Prepared}, LoadWait) ->
    [ok = changed_code(BuildDir, [Code, Previous]) || {Code, Previous} <- New],
    Packages =/= [] andalso anything_changed(BuildDir),
    New =/= [] andalso load_previous_natives(BuildDir),
    Pending = project_pending(BuildDir),
    Protocols = registered_protocols(),
    Edits = live_edits(New, Protocols),
    maybe
        {ok, Installed} ?= install_all(New, LoadWait, []),
        %% Before the table or the node has the new code for good: this process can be
        %% stopped at any point, and the project's files must be compiled then too.
        true = ets:insert(?TABLE, {project_pending, {project_pending, BuildDir}}),
        ok ?= load_packages(Packages, Prepared, Installed, LoadWait),
        Gone = [
            Row
         || #code{file = File, gone = Before} = Row <- rows(BuildDir),
            Before =/= kept,
            not is_map_key(File, Present) andalso stamp(File) =:= undefined
        ],
        lists:foreach(fun({Code, _Previous, _Dropped}) -> loaded(Code) end, Installed),
        ok = changed_code(BuildDir, [Row || #code{gone = false} = Row <- Gone]),
        %% The project was compiled without them once the sync that found them gone is over.
        GoneNow = [Row || #code{gone = false} = Row <- Gone, not is_moved(Row)],
        true = ets:insert(?TABLE, [Row#code{gone = true} || Row <- Gone]),
        Replaced = [D || {_, _, Ds} <- Installed, D <- Ds],
        %% A sync that was stopped may have loaded classes without getting here.
        _ = [ok = built_for_each_other(BuildDir) || Installed =/= [] orelse Pending],
        ok = bring_back(still_tracked(Protocols)),
        Changed = lists:usort([D || {#code{dependency = D}, _} <- New] ++ owners(GoneNow)),
        Reloaded =
            %% In build order; one that is no longer a dependency comes after them.
            [N || #{name := N} <- Dependencies, lists:member(N, Changed)] ++
                (Changed -- [N || #{name := N} <- Dependencies]) ++
                lists:usort([N || #code{dependency = N} <- Packages]),
        Order = [N || #{name := N} <- Dependencies],
        Reordered = is_reordered(BuildDir, Order),
        Reordered andalso anything_changed(BuildDir),
        Reloaded =:= [] andalso not Pending andalso not Reordered andalso project_loaded(BuildDir),
        ok = record_order(BuildDir, Order),
        ok = refresh_metadata(BuildDir, Changed),
        Errors = [
            {Module, Reason}
         || #code{module = Module, error = Reason, gone = false} <- rows(BuildDir),
            Reason =/= undefined
        ],
        {ok, #{
            reloaded => Reloaded,
            recompile => project_pending(BuildDir),
            errors => Errors,
            warnings => retire(Edits, Replaced) ++ retire_changes(changed(Replaced)),
            gone => gone(BuildDir, Gone)
        }}
    else
        {error, Error, Undone} ->
            Pending orelse project_loaded(BuildDir),
            ok = bring_back(lists:usort(Edits ++ still_tracked(Protocols))),
            {error, bring_back_changes(Undone, Error)}
    end.

%% What an install takes from the classes it replaces: the text that this workspace has of each,
%% and the ChangeLog entries it had then. To be asked in the edit that installs or removes, so
%% that no change is made between the answer and that. `Running` is the code that is replaced.
-spec dropped([map()], #code{} | undefined) -> [dropped()].
dropped(Classes, Running) ->
    Changed =
        case Running of
            undefined -> [];
            #code{} -> [Class || {Class, _} <- changes_of(Running)]
        end,
    [
        #{
            class => Class,
            source => Source,
            changed => lists:member(Class, Changed),
            entries => entries_of(Class)
        }
     || Class <- lists:usort(beamtalk_repl_loader_support:class_keys(Classes) ++ Changed),
        Source <- [beamtalk_workspace_meta:get_class_source(Class)],
        Source =/= undefined
    ].

-spec changed([dropped()]) -> [dropped()].
changed(Dropped) ->
    [D || #{changed := true} = D <- Dropped].

%% The classes that were changed in the dependency's own module (BT-5166): those that run with
%% another text than it was built from, each with that text. `live_edits/2` has those that got a
%% module of their own.
-spec changes_of(#code{}) -> [{binary(), string()}].
changes_of(#code{kind = class, module = Module, binary = Binary}) when is_binary(Binary) ->
    Built =
        case beamtalk_source_chunk:read(Binary) of
            {ok, Text} -> beamtalk_repl_loader_support:source_text(Text);
            error -> undefined
        end,
    [
        {Class, Source}
     || {Name, _} <- superclasses(Binary),
        defining_module(Name) =:= [Module],
        Class <- [atom_to_binary(Name)],
        Source <- [beamtalk_workspace_meta:get_class_source(Class)],
        Source =/= undefined,
        Source =/= Built
    ];
changes_of(#code{}) ->
    [].

%% The changes a new version replaced are pending no more.
-spec retire_changes([dropped()]) -> [binary()].
retire_changes(Changes) ->
    [retire_class(Class, Entries) || #{class := Class, entries := Entries} <- lists:usort(Changes)].

%% After a sync that failed: the previous code is that of the files, and the changes made to it
%% have to go on too. The error says so if one does not.
-spec bring_back_changes(undone(), #beamtalk_error{}) -> #beamtalk_error{}.
bring_back_changes(#{back := Back, lost := Lost}, #beamtalk_error{message = Message} = Error) ->
    case Lost ++ [D || #{class := Class} = D <- Back, not bring_back_change(Class)] of
        [] ->
            Error;
        AllLost ->
            beamtalk_error:with_message(
                Error,
                iolist_to_binary([
                    beamtalk_error:render_text(Message),
                    ". The changes you made in this workspace did not come back. ",
                    lists:join(". ", retire_changes(AllLost))
                ])
            )
    end.

%% `restore/4` has given the class its changed text again: compile that, with what was changed
%% since. One that does not compile is dropped, since the code of the file runs.
-spec bring_back_change(binary()) -> boolean().
bring_back_change(Class) ->
    Choose = fun() ->
        case beamtalk_workspace_meta:get_class_source(Class) of
            undefined ->
                {error, beamtalk_repl_errors:class_not_found(Class, repl)};
            Source ->
                Text = beamtalk_repl_loader_support:encode_source(Source),
                {ok, Text, {undefined, undefined}, ok}
        end
    end,
    beamtalk_repl_loader_support:edit_module_classes(
        [Class],
        fun() ->
            case beamtalk_repl_loader_methods:restore_class_source(Class, Choose) of
                {ok, ok} ->
                    true;
                {error, Reason} ->
                    ?LOG_ERROR("Live change of ~ts not restored: ~tp", [Class, Reason], #{
                        domain => [beamtalk, runtime]
                    }),
                    ok = forget_sources([Class]),
                    false
            end
        end,
        fun(_Refusal) -> false end
    ).

%% The live edits of these files' classes and protocols: which other module than one of
%% a dependency defines each name. An edit of a dependency's protocol, or a definition
%% of a class of the same name, is loaded beside the dependency's module.
-spec live_edits([{#code{}, #code{} | undefined}], [{atom(), module()}]) ->
    [{atom(), module()}].
live_edits(New, Protocols) ->
    Classes = [
        {Class, Module}
     || {#code{kind = class, binary = Binary}, _} <- New,
        #{name := Name} <- classes_of(Binary),
        % elp:fixme W0023 the class module's own attribute has the atom
        Class <- [list_to_atom(Name)],
        Module <- defining_module(Class)
    ],
    [
        Edit
     || {_Name, Module} = Edit <- lists:usort(Protocols ++ Classes),
        not ets:member(?TABLE, Module)
    ].

%% Every protocol with the module that registered it last.
-spec registered_protocols() -> [{atom(), module()}].
registered_protocols() ->
    [
        {Name, Module}
     || Name <- beamtalk_protocol_registry:all_protocol_names(), Module <- defining_module(Name)
    ].

%% Those of `Protocols` whose module still holds a package's protocol: a new version of
%% another package with one of the same name (BT-6949) has not replaced them, although it
%% registered its own.
-spec still_tracked([{atom(), module()}]) -> [{atom(), module()}].
still_tracked(Protocols) ->
    Tracked =
        #{
            {Name, Module} => true
         || #{name := Name, module := Module} <- beamtalk_workspace_meta:all_protocol_sources()
        },
    [
        Protocol
     || {Name, Module} = Protocol <- Protocols,
        is_map_key({atom_to_binary(Name), Module}, Tracked)
    ].

%% A protocol also has a class, which keeps its module when the protocol is edited.
-spec defining_module(atom()) -> [module()].
defining_module(Name) ->
    case beamtalk_protocol_registry:protocol_info(Name) of
        #{module := Module} ->
            [Module];
        _ ->
            case beamtalk_repl_loader_changelog_entries:class_module(atom_to_binary(Name)) of
                {ok, Module} when is_atom(Module), Module =/= undefined -> [Module];
                _ -> []
            end
    end.

%% Those of `Edits` that a load has replaced.
-spec replaced([{atom(), module()}]) -> [{atom(), module()}].
replaced(Edits) ->
    [Edit || {Name, Module} = Edit <- Edits, defining_module(Name) =/= [Module]].

%% Register these again where a load has replaced them: their modules are still loaded.
-spec bring_back([{atom(), module()}]) -> ok.
bring_back(Edits) ->
    lists:foreach(
        fun({_Name, Module}) ->
            %% It logs a failure. The user gets the sync's own result.
            _ = beamtalk_module_activation:activate_module(Module, #{})
        end,
        replaced(Edits)
    ).

%% The edits a new version replaced are no pending changes any more. Answers a warning
%% for each class or protocol, with the files that hold the text of its edits.
%% For a class only the entries it had when it was replaced: a later one is of the new version.
-spec retire([{atom(), module()}], [dropped()]) -> [binary()].
retire(Edits, Dropped) ->
    %% The first record of a class is the one of its install.
    Entries = maps:from_list(
        lists:reverse([{Class, Es} || #{class := Class, entries := Es} <- Dropped])
    ),
    [
        retire_class(
            Class,
            case Entries of
                #{Class := Known} -> Known;
                %% A protocol.
                #{} -> entries_of(Class)
            end
        )
     || {Name, _Module} <- replaced(Edits), Class <- [atom_to_binary(Name)]
    ].

%% The pending entries of a class.
-spec entries_of(binary()) -> [beamtalk_workspace_changelog:entry()].
entries_of(Class) ->
    [
        E
     || E <- beamtalk_workspace_changelog:active_entries(),
        beamtalk_workspace_changelog:is_of_class(E, Class)
    ].

-spec retire_class(binary(), [beamtalk_workspace_changelog:entry()]) -> binary().
retire_class(Class, Entries) ->
    Seqs = [beamtalk_workspace_changelog:entry_seq(E) || E <- Entries],
    case beamtalk_workspace_changelog:retire_entries(Seqs) of
        ok ->
            ok;
        {error, Reason} ->
            ?LOG_WARNING(
                "Replaced edits of ~ts still count as changes: ~tp",
                [Class, Reason],
                #{domain => [beamtalk, runtime]}
            )
    end,
    replaced_warning(Class, Entries).

-spec replaced_warning(binary(), [beamtalk_workspace_changelog:entry()]) -> binary().
replaced_warning(Class, []) ->
    %% A definition that was flushed, or came from a file.
    <<"A new version of a dependency replaced the ", Class/binary,
        " that was loaded in this workspace">>;
replaced_warning(Class, Entries) ->
    Files = [
        beamtalk_native_text:from_native(File)
     || E <- Entries, {ok, File} <- [beamtalk_workspace_changelog:source_body_path(E)]
    ],
    iolist_to_binary([
        "A new version of a dependency replaced your edits of ",
        Class,
        " in this workspace",
        [[". Their text is in ", lists:join(", ", Files)] || Files =/= []]
    ]).

-spec project_pending(file:filename()) -> boolean().
project_pending(BuildDir) ->
    ets:member(?TABLE, {project_pending, BuildDir}).

-doc """
Say that the files of the project at `ProjectPath` were compiled again, all but those of
`unaffected/2`, after a `load_changed/3` that answered `recompile => true`.
""".
-spec project_compiled(file:filename()) -> ok.
project_compiled(ProjectPath) ->
    project_loaded(build_dir(ProjectPath)).

-spec project_loaded(file:filename()) -> ok.
project_loaded(BuildDir) ->
    true = ets:delete(?TABLE, {project_pending, BuildDir}),
    ok.

%%% What the project's files are compiled against (BT-7365). The build has recorded what the
%%% compile of each file looked up. So a file whose code is the build's, and which looked up
%%% nothing that has changed since, would come out as it is. The names are kept until the
%%% workspace ends, as the record goes on telling of the build before all of the changes.

%% `names` as the port last answered them, `sources` those it has not seen.
-type changes() ::
    #{
        since := non_neg_integer(),
        names := [binary()],
        sources := #{binary() => true}
    }
    %% Something changed that has no names: a `native/` module, a rebar3 package.
    | anything.

-doc """
Those of `Files`, unchanged `.bt` files of the project at `ProjectPath` with the module of
each, that need not be compiled again after a `load_changed/3` that answered
`recompile => true`: no change of a dependency since the workspace started can have reached
them, and the node runs the code that the last build made of them.
""".
-spec unaffected(file:filename(), [{file:filename(), module()}]) -> [file:filename()].
unaffected(_ProjectPath, []) ->
    [];
unaffected(ProjectPath, Files) ->
    BuildDir = build_dir(ProjectPath),
    Ebin = filename:join([BuildDir, "dev", "ebin"]),
    case changes(BuildDir) of
        anything ->
            [];
        Changes ->
            maybe
                {ok, [], Names} ?= ask_unaffected(Ebin, Changes, []),
                Seen = Changes#{
                    names := lists:usort(Names ++ reached_through(Names)), sources := #{}
                },
                true = ets:insert(?TABLE, {changes, {changes, BuildDir}, Seen}),
                {ok, Unaffected, _} ?= ask_unaffected(Ebin, Seen, Files),
                ModuleOf = maps:from_list(Files),
                [
                    File
                 || Path <- Unaffected,
                    File <- [beamtalk_native_text:to_native(Path)],
                    #{File := Module} <- [ModuleOf],
                    runs_as_built(Module, Ebin)
                ]
            else
                {error, Reason, Detail} ->
                    ok = log_no_state("reach all files of the project", Reason, Detail),
                    []
            end
    end.

-spec ask_unaffected(file:filename(), changes(), [{file:filename(), module()}]) ->
    {ok, [binary()], [binary()]} | {error, atom(), binary()}.
ask_unaffected(Ebin, #{sources := Sources} = Changes, Files) ->
    beamtalk_compiler:unaffected_files(beamtalk_native_text:from_native(Ebin), Changes#{
        sources := maps:keys(Sources),
        files => [
            #{path => beamtalk_native_text:from_native(File), module_name => atom_to_binary(Module)}
         || {File, Module} <- Files
        ]
    }).

%% The classes that a change of these classes and protocols reaches without a change of their own
%% file: those that use the protocol, and all below one that changed.
-spec reached_through([binary()]) -> [binary()].
reached_through(Names) ->
    Users = [User || {User, _} <- beamtalk_repl_loader_protocol:uses_of(Names)],
    Classes = [Class || Name <- Names, {ok, Class} <- [beamtalk_text:to_existing_atom(Name)]],
    [
        atom_to_binary(Class)
     || Class <-
            Users ++
                lists:flatmap(fun beamtalk_class_registry:all_subclasses/1, Users ++ Classes)
    ].

%% Whether the node runs the module as it is in the project's `Ebin`, and each class of it is
%% still that module's.
-spec runs_as_built(module(), file:filename()) -> boolean().
runs_as_built(Module, Ebin) ->
    case beam_lib:md5(filename:join(Ebin, atom_to_list(Module) ++ ".beam")) of
        {ok, {Module, Md5}} ->
            loaded_md5(Module) =:= Md5 andalso
                lists:all(
                    fun({Class, _}) ->
                        beamtalk_class_metadata:lookup_module(Class) =:= {ok, Module}
                    end,
                    proplists:get_value(beamtalk_class, Module:module_info(attributes), [])
                );
        _ ->
            false
    end.

-spec changes(file:filename()) -> changes().
changes(BuildDir) ->
    case ets:lookup(?TABLE, {changes, BuildDir}) of
        [{changes, _, Changes}] -> Changes;
        [] -> anything
    end.

-spec anything_changed(file:filename()) -> ok.
anything_changed(BuildDir) ->
    true = ets:insert(?TABLE, {changes, {changes, BuildDir}, anything}),
    ok.

%% Take in what these files declare. They can be among the changes although they are not loaded
%% in the end; a file too many is compiled then.
-spec changed_code(file:filename(), [#code{} | undefined]) -> ok.
changed_code(BuildDir, Codes) ->
    Texts = [source_text(Code) || #code{} = Code <- Codes],
    case changes(BuildDir) of
        #{sources := Sources} = Changes when Texts =/= [] ->
            case lists:member(error, Texts) of
                true ->
                    anything_changed(BuildDir);
                false ->
                    New = maps:from_keys(Texts, true),
                    Row = Changes#{sources := maps:merge(Sources, New)},
                    true = ets:insert(?TABLE, {changes, {changes, BuildDir}, Row}),
                    ok
            end;
        _ ->
            ok
    end.

%% The source of a class module, as the build put it in the file.
-spec source_text(#code{}) -> binary() | error.
source_text(#code{kind = class, binary = Binary}) when is_binary(Binary) ->
    case beamtalk_source_chunk:read(Binary) of
        {ok, Text} -> Text;
        error -> error
    end;
source_text(#code{}) ->
    error.

%% Once nothing can be undone any more: `Code` is what the node runs.
-spec loaded(#code{}) -> ok.
loaded(#code{kind = native} = Code) ->
    true = ets:insert(?TABLE, Code),
    ok;
loaded(#code{kind = class, module = Module, source = Source, protocols = Protocols} = Code) ->
    ok = beamtalk_class_heritage:loaded_again([C || {C, _} <- superclasses(Code#code.binary)]),
    true = ets:insert(?TABLE, Code),
    beamtalk_repl_loader_support:track_module_protocols(Module, Protocols, Source).

%% The files whose code this node has not loaded, in load order, with the row of
%% the code each one replaces (`undefined` for a new module), and all files that are there.
-spec changed_files(file:filename(), [dependency()]) ->
    {[{#code{}, #code{} | undefined}], #{file:filename() => true}}.
changed_files(BuildDir, Dependencies) ->
    NativeEbin = native_ebin(BuildDir),
    {Natives, NativeFiles} = lists:mapfoldl(
        fun(#{name := Name, native_modules := Modules}, Files) ->
            % elp:fixme W0023 intentional atom creation
            Atoms = [binary_to_atom(M) || M <- Modules],
            Codes = codes_in(BuildDir, NativeEbin, Name, native, Atoms),
            {changed_codes(Codes), [File || #code{file = File} <- Codes] ++ Files}
        end,
        [],
        Dependencies
    ),
    NewNatives = [N || {#code{dependency = N}, _} <- lists:append(Natives)],
    {Classes, Files} = lists:mapfoldl(
        fun(#{name := Name}, Files0) ->
            Ebin = dependency_ebin(BuildDir, Name),
            Modules = beamtalk_module_activation:find_bt_modules_in_dir(Ebin),
            Codes = codes_in(BuildDir, Ebin, Name, class, Modules),
            Changed = with_changed_here(changed_codes(Codes), Codes, NewNatives),
            ByModule = #{M => Entry || {#code{module = M}, _} = Entry <- Changed},
            %% Superclasses first.
            Sorted = [
                maps:get(M, ByModule)
             || M <- beamtalk_module_activation:sort_modules_by_dependency(
                    Ebin, [M || {#code{module = M}, _} <- Changed]
                )
            ],
            {Sorted, [File || #code{file = File} <- Codes] ++ Files0}
        end,
        NativeFiles,
        Dependencies
    ),
    Present = maps:from_keys(Files, true),
    {with_moved(lists:append(Natives ++ Classes), BuildDir, Present), Present}.

%% A new module replaces the one that had its class, when the dependency has that no more. So does
%% one that had been gone, when the class comes back to it.
-spec with_moved([{#code{}, #code{} | undefined}], file:filename(), #{file:filename() => true}) ->
    [{#code{}, #code{} | undefined}].
with_moved(Changed, BuildDir, Present) ->
    ByClass =
        #{
            Class => Row
         || lists:any(fun({_, Previous}) -> is_not_there(Previous) end, Changed),
            #code{kind = class, module = Module, file = File, binary = Binary} = Row <- rows(
                BuildDir
            ),
            is_binary(Binary),
            not is_map_key(File, Present),
            {Class, _} <- superclasses(Binary),
            beamtalk_class_metadata:lookup_module(Class) =:= {ok, Module}
        },
    [
        case Entry of
            {#code{kind = class, module = Module, binary = Binary} = New, Previous} ->
                Others = [
                    Row
                 || is_not_there(Previous),
                    {Class, _} <- superclasses(Binary),
                    #{Class := #code{module = Other} = Row} <- [ByClass],
                    Other =/= Module
                ],
                case Others of
                    [Row | _] -> {New, Row};
                    [] -> Entry
                end;
            _ ->
                Entry
        end
     || Entry <- Changed
    ].

-spec is_not_there(#code{} | undefined) -> boolean().
is_not_there(undefined) -> true;
is_not_there(#code{gone = Gone}) -> Gone =/= false.

%% Those of the modules whose files are there. A module that is gone, or a directory that
%% was never built, has none.
-spec codes_in(file:filename(), file:filename(), binary(), class | native, [module()]) ->
    [#code{}].
codes_in(BuildDir, Ebin, Name, Kind, Modules) ->
    [
        #code{
            module = Module,
            build_dir = BuildDir,
            dependency = Name,
            kind = Kind,
            file = File,
            stamp = Stamp
        }
     || Module <- Modules,
        File <- [filename:join(Ebin, atom_to_list(Module) ++ ".beam")],
        Stamp <- [stamp(File)],
        Stamp =/= undefined
    ].

%% A dependency is loaded anew as a whole: with a class that differs come those that were
%% changed in this workspace, so that it never runs half of an old version.
-spec with_changed_here([{#code{}, #code{} | undefined}], [#code{}], [binary()]) ->
    [{#code{}, #code{} | undefined}].
with_changed_here([], [], _NewNatives) ->
    [];
with_changed_here(
    Changed, [#code{build_dir = BuildDir, dependency = Name} | _] = Codes, NewNatives
) ->
    Files = #{File => true || #code{file = File} <- Codes},
    Rows = [Row || #code{kind = class, dependency = N} = Row <- rows(BuildDir), N =:= Name],
    Anew =
        Changed =/= [] orelse lists:member(Name, NewNatives) orelse
            lists:any(
                fun(#code{file = File, gone = Gone}) ->
                    Gone =:= false andalso not is_map_key(File, Files)
                end,
                Rows
            ),
    Modules = #{M => true || {#code{module = M}, _} <- Changed},
    Changed ++
        [
            {Row, Row}
         || Anew,
            #code{module = M, file = File} = Row <- Rows,
            not is_map_key(M, Modules),
            is_map_key(File, Files),
            changes_of(Row) =/= []
        ].

-spec changed_codes([#code{}]) -> [{#code{}, #code{} | undefined}].
changed_codes(Codes) ->
    lists:filtermap(
        fun(#code{module = Module} = Code) ->
            Previous =
                case ets:lookup(?TABLE, Module) of
                    [Row] -> Row;
                    [] -> undefined
                end,
            changed_file(Previous, Code)
        end,
        Codes
    ).

-spec changed_file(#code{} | undefined, #code{}) -> {true, {#code{}, #code{} | undefined}} | false.
changed_file(#code{build_dir = Other}, #code{build_dir = BuildDir}) when Other =/= BuildDir ->
    %% Another project of this workspace brought the module; it stays.
    false;
changed_file(#code{stamp = Stamp, gone = false} = Previous, #code{
    stamp = Stamp, dependency = Name
}) when
    Stamp =/= recent
->
    ets:insert(?TABLE, Previous#code{dependency = Name}),
    false;
changed_file(Previous, #code{module = Module, build_dir = BuildDir, file = File} = Code) ->
    {ok, Binary} = file:read_file(File),
    {ok, {Module, Md5}} = beam_lib:md5(Binary),
    New = Code#code{binary = Binary, md5 = Md5, source = source_path(Code)},
    case Previous of
        %% One that was gone can have lost its class to another module.
        #code{md5 = Md5, error = undefined, gone = false, source = Source, field_kinds = Kinds} ->
            %% Written again with the same code, but the dependency can be in another
            %% directory now.
            ok = beamtalk_repl_loader_support:move_file_protocols(
                Module, Source, New#code.source
            ),
            ets:insert(?TABLE, New#code{field_kinds = Kinds}),
            %% A type alias leaves no code, but the project's files can use it.
            source_text(New) =/= source_text(Previous) andalso
                begin
                    ok = changed_code(BuildDir, [New, Previous]),
                    ets:insert(?TABLE, {project_pending, {project_pending, BuildDir}})
                end,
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
    [installed()]
) -> {ok, [installed()]} | {error, #beamtalk_error{}, undone()}.
install_all([], _LoadWait, Installed) ->
    {ok, lists:reverse(Installed)};
install_all([{Code, Previous} | Rest], LoadWait, Installed) ->
    case install(Code, Previous, [], LoadWait) of
        {ok, Dropped} ->
            %% Before the next package can register a protocol of the same name.
            Protocols = beamtalk_repl_loader_support:module_protocols(Code#code.module),
            Kinds = beamtalk_class_heritage:own_field_kinds(Code#code.module),
            New = {Code#code{protocols = Protocols, field_kinds = Kinds}, Previous, Dropped},
            install_all(Rest, LoadWait, [New | Installed]);
        {{error, Reason}, Dropped} ->
            %% The failed module too: it can fail after it was loaded.
            Failed =
                case loaded_md5(Code#code.module) =:= Code#code.md5 of
                    true ->
                        [{Code, Previous, Dropped}];
                    false ->
                        %% It failed before it replaced anything.
                        ok = keep_sources(Dropped),
                        []
                end,
            Undone = restore_all(Failed ++ Installed, LoadWait),
            {error, load_error(Code, Reason, maps:get(modules, Undone)), Undone}
    end.

%% The build has compiled its classes for each other, whatever became of that here: `ClassBuilder`
%% or an edit can have changed a class above. Also a class that this sync has not installed, since
%% its code came out the same. Only when all are installed, since until then the previous code can
%% come back.
-spec built_for_each_other(file:filename()) -> ok.
built_for_each_other(BuildDir) ->
    Classes = [
        {Class, Super, Code}
     || #code{kind = class, binary = Binary, gone = false} = Code <- rows(BuildDir),
        is_binary(Binary),
        {Class, Super} <- superclasses(Binary)
    ],
    beamtalk_class_heritage:built(
        [
            Class
         || {Class, _, #code{module = Module, md5 = Md5}} <- Classes,
            %% Not one that has other code by now.
            beamtalk_class_metadata:lookup_module(Class) =:= {ok, Module},
            loaded_md5(Module) =:= Md5
        ],
        #{Class => {Kinds, Super} || {Class, Super, #code{field_kinds = Kinds}} <- Classes}
    ).

%% Undo these installs, the last one first.
-spec restore_all([installed()], beamtalk_repl_loader_support:load_wait()) -> undone().
restore_all(Installed, LoadWait) ->
    lists:foldl(
        fun(Entry, #{modules := Modules, back := Back, lost := Lost}) ->
            Undone = restore(Entry, LoadWait),
            #{
                modules => Modules ++ maps:get(modules, Undone),
                %% In the order of the installs: a changed class can need the change of its
                %% superclass to compile.
                back => maps:get(back, Undone) ++ Back,
                lost => Lost ++ maps:get(lost, Undone)
            }
        end,
        #{modules => [], back => [], lost => []},
        Installed
    ).

%% Load `Code` in place of `Running`. Answers also what that took from its classes. They get the
%% texts of `Keep` instead, but for a class that was changed in `Running`.
-spec install(
    #code{}, #code{} | undefined, [dropped()], beamtalk_repl_loader_support:load_wait()
) -> {ok | {error, term()}, [dropped()]}.
install(
    #code{kind = native, module = Module, file = File, binary = Binary}, _Running, _Keep, LoadWait
) ->
    beamtalk_repl_loader_support:with_load_wait(LoadWait, fun() ->
        case beamtalk_repl_loader_support:load_module_binary(Module, File, Binary) of
            {module, Module} -> {ok, []};
            {error, Reason} -> {{error, {load_error, Reason}}, []}
        end
    end);
install(
    #code{kind = class, module = Module, file = File, source = Source, binary = Binary},
    Running,
    Keep,
    LoadWait
) ->
    Classes = classes_of(Binary),
    Step = #{
        module => Module,
        classes => Classes,
        binary => Binary,
        source_path => Source,
        sources => []
    },
    %% The `.beam` is the module's file, as when it was first activated: its
    %% classes find their source and documentation through it.
    Opts = #{load => load_kind(Classes), load_path => File, replaces => any},
    beamtalk_repl_loader_support:run_edit(
        beamtalk_repl_loader_support:class_keys(Classes),
        fun() ->
            Dropped = dropped(Classes, Running),
            beamtalk_repl_loader_support:with_load_wait(LoadWait, fun() ->
                beamtalk_repl_loader_recheck:prime_shape_capture(Classes),
                case beamtalk_repl_loader_support:install_step(Step, Opts) of
                    {ok, _Warnings} ->
                        ok = forget_sources(beamtalk_repl_loader_support:class_keys(Classes)),
                        Anew = [Class || #{class := Class} <- changed(Dropped)],
                        ok = keep_sources([
                            D
                         || #{class := Class} = D <- Keep, not lists:member(Class, Anew)
                        ]),
                        {ok, Dropped};
                    {error, _} = Error ->
                        {Error, Dropped}
                end
            end)
        end,
        fun(Refusal) -> {{error, Refusal}, []} end
    ).

%% The next change of these classes starts from the text of the code that runs now. In the
%% edit that loads it, so that none starts from the old text. The call waits for the casts.
-spec forget_sources([binary()]) -> ok.
forget_sources(Classes) ->
    lists:foreach(
        fun(Class) ->
            ok = beamtalk_workspace_meta:remove_class_source(Class),
            _ = beamtalk_workspace_meta:get_class_source(Class)
        end,
        Classes
    ).

%% Give classes that have no text now the one that an install dropped.
-spec keep_sources([dropped()]) -> ok.
keep_sources(Dropped) ->
    lists:foreach(
        fun(#{class := Class, source := Source}) ->
            case beamtalk_workspace_meta:get_class_source(Class) of
                undefined -> beamtalk_repl_loader_support:store_class_source(Class, Source);
                _ -> ok
            end
        end,
        Dropped
    ).

%% A module without a class defines a protocol or a type alias.
-spec load_kind([map()]) -> class | scoped.
load_kind([]) -> scoped;
load_kind([_ | _]) -> class.

%% Undo one install. `modules` has the module if its previous code did not come back. A class that
%% was changed since the install was changed in the new version: that is lost with it, and so is an
%% earlier change of the class, whose entries cannot be told from it.
-spec restore(installed(), beamtalk_repl_loader_support:load_wait()) -> undone().
restore({#code{} = New, #code{binary = Binary} = Previous, Dropped}, LoadWait) when
    is_binary(Binary)
->
    IsMove = New#code.module =/= Previous#code.module,
    Stayed = IsMove andalso stayed_code(New),
    %% The class had come back to a module that had been gone: that gets its own code back first,
    %% which takes the class for as long as that lasts.
    StayedResult =
        case Stayed of
            #code{} -> install_unused(Stayed, New, LoadWait);
            false -> ok
        end,
    {PreviousResult, Late} = install(Previous, New, Dropped, LoadWait),
    IsMove andalso Stayed =:= false andalso PreviousResult =:= ok andalso remove_all([New], []),
    Result =
        case PreviousResult of
            ok -> StayedResult;
            _ -> PreviousResult
        end,
    Lost = changed(Late),
    Anew = [Class || #{class := Class} <- Lost],
    Modules =
        case Result of
            ok ->
                [];
            {error, Reason} ->
                ?LOG_ERROR(
                    "Previous code of dependency module ~p not restored: ~tp",
                    [New#code.module, Reason],
                    #{domain => [beamtalk, runtime]}
                ),
                [New#code.module]
        end,
    #{
        modules => Modules,
        back => [D || #{class := Class} = D <- changed(Dropped), not lists:member(Class, Anew)],
        lost => Lost
    };
restore({#code{module = Module} = New, undefined, Dropped}, _LoadWait) ->
    {Removed, _Warnings, Late} = remove_all([New], []),
    ok = keep_sources(Dropped),
    #{modules => [Module || Removed =:= []], back => [], lost => changed(Late)};
restore({#code{module = Module}, _Previous, Dropped}, _LoadWait) ->
    #{modules => [Module], back => [], lost => changed(Dropped)}.

%% Load `Code` in place of `Running`, unless that would end a process: one that still runs the code
%% from before `Running`.
-spec install_unused(#code{}, #code{}, beamtalk_repl_loader_support:load_wait()) ->
    ok | {error, term()}.
install_unused(#code{module = Module} = Code, Running, LoadWait) ->
    Unused = beamtalk_repl_loader_support:with_load_wait(LoadWait, fun() ->
        beamtalk_repl_loader_support:await_old_code_unused([Module])
    end),
    case Unused of
        ok -> element(1, install(Code, Running, [], LoadWait));
        {in_use, _} -> {error, Unused}
    end.

%% What the module of `New` had before, when its dependency had it no more. The table has the new
%% code only once all of it is loaded.
-spec stayed_code(#code{}) -> #code{} | false.
stayed_code(#code{module = Module}) ->
    case ets:lookup(?TABLE, Module) of
        [#code{gone = Gone, binary = Binary} = Row] when Gone =/= false, is_binary(Binary) -> Row;
        _ -> false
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
                {not_restored(Lost), <<"Restart the workspace">>}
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

-spec not_restored([module(), ...]) -> binary().
not_restored(Lost) ->
    iolist_to_binary([
        "The previous code of ",
        lists:join(", ", [atom_to_binary(M) || M <- lists:usort(Lost)]),
        " could not be restored"
    ]).

%%% ============================================================================
%%% Modules that are gone
%%% ============================================================================

-spec gone(file:filename(), [#code{}]) -> gone().
gone(BuildDir, Rows) ->
    #{
        build_dir => BuildDir,
        rows => Rows,
        modules => [M || #code{module = M} <- Rows],
        classes => [
            atom_to_binary(Class)
         || #code{kind = class, module = Module, binary = Binary} <- Rows,
            is_binary(Binary),
            {Class, _} <- superclasses(Binary),
            beamtalk_class_metadata:lookup_module(Class) =:= {ok, Module}
        ],
        protocols => lists:append([Ps || #code{protocols = Ps} <- Rows]),
        sources => [Source || #code{source = Source} <- Rows, Source =/= undefined]
    }.

-doc """
Take out what `load_changed/3` found gone, once the project's files are loaded. With `Reasons` not to,
such as a file that could not be loaded, only a module goes whose class is in another one now.
Answers the dependencies that something was removed of, and warnings about what stays.
""".
-spec remove_gone(gone(), [binary()]) -> #{removed := [binary()], warnings := [binary()]}.
remove_gone(#{rows := []}, _Reasons) ->
    #{removed => [], warnings => []};
remove_gone(#{build_dir := BuildDir, rows := Gone}, Reasons) ->
    Protocols = registered_protocols(),
    Edits = live_edits([], Protocols),
    {Removed, Warnings, Dropped} = remove_all(Gone, Reasons),
    ok = bring_back(still_tracked(Protocols)),
    Owners = lists:usort(owners(Removed)),
    ok = refresh_metadata(BuildDir, Owners),
    #{
        removed => Owners,
        warnings => retire(Edits, Dropped) ++ retire_changes(changed(Dropped)) ++ Warnings
    }.

%% `kept`: its code stays until the workspace ends, as a hidden block could need it.
-type removal() ::
    ok | kept | {used, binary()} | {needed, binary()} | {refused, binary(), #beamtalk_error{}}.

%% Remove modules no dependency has any more. Answers those removed whose classes are gone with
%% them, warnings about those that stay, and what was dropped with those removed.
%%
%% A class is not removed while something uses its module, since that would end its actors. Nor is
%% one, or a `native/` module, while something uses another of these modules of its dependency:
%% that old code can call it. Nor while something else needs them, which `Reasons` says. The next
%% sync tries again.
-spec remove_all([#code{}], [binary()]) -> {[#code{}], [binary()], [dropped()]}.
remove_all([], _Reasons) ->
    {[], [], []};
remove_all(Gone, Reasons) ->
    ModToClass = beamtalk_workspace_module_removal:module_to_class_name_map(),
    Users = beamtalk_workspace_module_removal:users([M || #code{module = M} <- Gone]),
    {Moved, Others} = lists:partition(fun is_moved/1, Gone),
    MovedResults = [{Row, unload_classless(Row, Users)} || Row <- Moved],
    Results = [
        {Row, Result, Dropped}
     || Row <- Others,
        {Result, Dropped} <- [
            case {users_beside(Row, Gone, Users), Reasons} of
                {[User | _], _} -> {{used, User}, []};
                {[], [Reason | _]} -> {{needed, Reason}, []};
                {[], []} -> remove_dropping(Row, ModToClass)
            end
        ]
    ],
    true = ets:insert(
        ?TABLE,
        [Row#code{gone = true} || {Row, {used, _}} <- MovedResults] ++
            [Row#code{gone = kept} || {Row, kept} <- MovedResults] ++
            [Row#code{gone = kept} || {Row, kept, _} <- Results] ++
            [Row#code{gone = true} || {Row, Result, _} <- Results, not is_removed(Result)]
    ),
    {
        [Row || {Row, Result, _} <- Results, is_removed(Result)],
        %% Said once of a class that is in another module: it is up to date itself.
        used_warnings([{Row, User} || {#code{gone = false} = Row, {used, User}} <- MovedResults]) ++
            kept_warnings(
                [Row || {Row, kept} <- MovedResults] ++ [Row || {Row, kept, _} <- Results]
            ) ++
            [
                gone_warning([Row], Result)
             || {Row, Result, _} <- Results, not is_removed(Result), element(1, Result) =/= needed
            ] ++
            [
                gone_warning(Rows, Result)
             || {_, Result} := Rows <- maps:groups_from_list(
                    fun({#code{dependency = Name}, Result, _}) -> {Name, Result} end,
                    fun({Row, _, _}) -> Row end,
                    [R || {_, {needed, _}, _} = R <- Results]
                )
            ],
        [D || {_, Result, Dropped} <- Results, is_removed(Result), D <- Dropped]
    }.

%% Its classes are gone, also when its code stays.
-spec is_removed(removal()) -> boolean().
is_removed(Result) -> Result =:= ok orelse Result =:= kept.

%% Unload a module that has no class, or none any more: they are all in others, say.
-spec unload_classless(#code{}, #{module() => binary()}) -> ok | kept | {used, binary()}.
unload_classless(#code{module = Module, source = Source, binary = Binary}, Users) ->
    ok = beamtalk_repl_loader_support:forget_module_protocols(Module),
    ok = beamtalk_repl_loader_support:forget_file_protocols(Module, Source),
    case Users of
        #{Module := User} ->
            {used, User};
        #{} ->
            Result =
                case is_binary(Binary) orelse not erlang:module_loaded(Module) of
                    true -> beamtalk_workspace_module_removal:unload_classless(Module, Binary);
                    %% It did not load as it is on disk: what runs isn't known.
                    false -> kept
                end,
            _ = Result =:= ok andalso ets:delete(?TABLE, Module),
            Result
    end.

%% Who uses one of the modules `Gone` of the same dependency, itself first. Whose a `native/` module
%% is can be unknown; it counts for all then.
-spec users_beside(#code{}, [#code{}], #{module() => binary()}) -> [binary()].
users_beside(#code{module = Self, dependency = Name}, Gone, Users) ->
    [User || #{Self := User} <- [Users]] ++
        [
            User
         || #code{module = Module, dependency = Other} <- Gone,
            Name =:= Other orelse Name =:= undefined orelse Other =:= undefined,
            #{Module := User} <- [Users]
        ].

%% Whether every class of the module is in another one now.
-spec is_moved(#code{}) -> boolean().
is_moved(#code{kind = class, module = Module, binary = Binary}) when is_binary(Binary) ->
    Classes = superclasses(Binary),
    Classes =/= [] andalso
        lists:all(
            fun({Class, _}) ->
                case beamtalk_class_metadata:lookup_module(Class) of
                    {ok, Other} -> Other =/= Module;
                    not_found -> false
                end
            end,
            Classes
        );
is_moved(#code{}) ->
    false.

%% `remove/2` of a module that nobody uses, with what it takes from the module's classes.
-spec remove_dropping(#code{}, #{atom() => binary()}) ->
    {ok | kept | {refused, binary(), #beamtalk_error{}}, [dropped()]}.
remove_dropping(#code{module = Module, kind = class, binary = Binary} = Row, ModToClass) when
    is_binary(Binary)
->
    Classes = classes_of(Binary),
    beamtalk_repl_loader_support:run_edit(
        beamtalk_repl_loader_support:class_keys(Classes),
        fun() ->
            Dropped = dropped(Classes, Row),
            {remove(Row, ModToClass), Dropped}
        end,
        fun(Refusal) ->
            Class =
                case beamtalk_repl_loader_support:class_keys(Classes) of
                    [Key | _] -> Key;
                    [] -> atom_to_binary(Module)
                end,
            {{refused, Class, Refusal}, []}
        end
    );
remove_dropping(Row, ModToClass) ->
    {remove(Row, ModToClass), []}.

-spec remove(#code{}, #{atom() => binary()}) ->
    ok | kept | {refused, binary(), #beamtalk_error{}}.
remove(#code{module = Module, kind = native}, _ModToClass) ->
    ok = beamtalk_workspace_module_removal:remove_unused_native(Module),
    true = ets:delete(?TABLE, Module),
    ok;
remove(#code{module = Module, kind = class} = Row, ModToClass) ->
    case beamtalk_workspace_module_removal:remove_class(Module, ModToClass) of
        %% Still loaded when it had no class, such as one with a protocol only.
        ok -> unload_classless(Row, #{});
        {refused, _, _} = Refused -> Refused
    end.

%% One for each dependency.
-spec used_warnings([{#code{}, binary()}]) -> [binary()].
used_warnings(Used) ->
    ByName = maps:groups_from_list(fun({#code{dependency = Name}, _}) -> Name end, Used),
    [
        iolist_to_binary([
            "Old code of dependency '",
            Name,
            "' stays loaded while it is used: ",
            lists:join(", ", [[defined_text(Row), " by ", User] || {Row, User} <- Rows]),
            beamtalk_workspace_module_removal:old_module_advice([
                M
             || {#code{module = M}, _} <- Rows
            ])
        ])
     || Name := Rows <- ByName
    ].

%% One for each dependency.
-spec kept_warnings([#code{}]) -> [binary()].
kept_warnings(Kept) ->
    ByName = maps:groups_from_list(fun(#code{dependency = Name}) -> Name end, Kept),
    [
        iolist_to_binary([
            "Old modules of dependency '",
            Name,
            "' that stay loaded until the workspace restarts: ",
            integer_to_list(length(Rows)),
            ". New code doesn't use them, but a block from before the change that is still kept"
            " somewhere could"
        ])
     || Name := Rows <- ByName
    ].

%% For modules of one dependency.
-spec gone_warning([#code{}, ...], removal()) -> binary().
gone_warning([#code{dependency = Name} | _] = Rows, Result) ->
    Reason =
        case Result of
            {used, User} ->
                ["old code of the dependency is still used by ", User];
            {needed, Why} ->
                Why;
            {refused, _Class, #beamtalk_error{message = Message}} ->
                #{message := Text} = beamtalk_repl_errors:normalize_diagnostic(#{
                    message => Message
                }),
                Text
        end,
    Of =
        case is_binary(Name) of
            true -> ["of dependency '", Name, "'"];
            false -> "of a dependency"
        end,
    beamtalk_workspace_module_removal:stays_text([defined_text(Row) || Row <- Rows], Of, Reason).

-spec defined_text(#code{}) -> iodata().
defined_text(#code{kind = class, binary = Binary} = Row) when is_binary(Binary) ->
    case superclasses(Binary) of
        [{Class, _} | _] -> ["Class ", atom_to_binary(Class)];
        [] -> module_text(Row)
    end;
defined_text(Row) ->
    module_text(Row).

-spec module_text(#code{}) -> iodata().
module_text(#code{module = Module}) ->
    ["Module ", atom_to_binary(Module)].

%% The dependencies `Rows` belonged to. A `native/` module that went before any sync
%% had asked whose it is has none.
-spec owners([#code{}]) -> [binary()].
owners(Rows) ->
    [Name || #code{dependency = Name} <- Rows, is_binary(Name)].

%%% ============================================================================
%%% rebar3 packages
%%% ============================================================================

%% The loaded modules of rebar3 packages whose code on disk is another. A module is
%% compared once; after that its file's stamp tells.
-spec changed_packages(file:filename()) -> [#code{}].
changed_packages(BuildDir) ->
    lists:flatmap(
        fun({Module, Ebin}) -> changed_package_module(BuildDir, Module, Ebin) end,
        lists:sort(loaded_package_modules(BuildDir))
    ).

-spec changed_package_module(file:filename(), module(), file:filename()) -> [#code{}].
changed_package_module(BuildDir, Module, Ebin) ->
    File = filename:join(Ebin, atom_to_list(Module) ++ ".beam"),
    case {stamp(File), ets:lookup(?TABLE, Module)} of
        {undefined, _} ->
            %% The new version has no such module; it is never called from there.
            [];
        {Stamp, [#code{stamp = Stamp}]} when Stamp =/= recent ->
            [];
        {Stamp, _} ->
            {ok, Binary} = file:read_file(File),
            {ok, {Module, Md5}} = beam_lib:md5(Binary),
            Code = #code{
                module = Module,
                build_dir = BuildDir,
                dependency = package_name(Ebin),
                kind = package,
                file = File,
                stamp = Stamp,
                md5 = Md5
            },
            case loaded_md5(Module) of
                Md5 ->
                    true = ets:insert(?TABLE, Code),
                    [];
                _ ->
                    [Code#code{binary = Binary}]
            end
    end.

%% Everything that can refuse these modules, before anything is loaded or purged: a
%% process that still runs the code before the current one (which the next load would
%% end), or a module that cannot be loaded together with others.
-spec prepare_packages([#code{}], beamtalk_repl_loader_support:load_wait()) ->
    {ok, prepared()} | {error, #beamtalk_error{}}.
prepare_packages([], _LoadWait) ->
    {ok, none};
prepare_packages(Packages, LoadWait) ->
    Unused = beamtalk_repl_loader_support:with_load_wait(LoadWait, fun() ->
        beamtalk_repl_loader_support:await_old_code_unused([M || #code{module = M} <- Packages])
    end),
    case Unused of
        ok ->
            case
                code:prepare_loading([
                    {M, F, B}
                 || #code{module = M, file = F, binary = B} <- Packages
                ])
            of
                {ok, Prepared} ->
                    {ok, Prepared};
                {error, Reasons} ->
                    {error,
                        package_error(
                            Packages, [{M, reason_text(R)} || {M, R} <- Reasons], ?RESTART_HINT
                        )}
            end;
        {in_use, Holders} ->
            {error,
                package_error(
                    Packages,
                    [
                        {M, ["its code from before the last load is still run by ", Text]}
                     || {M, Text} <- Holders
                    ],
                    <<"Sync again when it has finished, or restart the workspace">>
                )}
    end.

%% Start the applications of packages that were added since the workspace started,
%% which started those it had then. They are not used yet, so this comes before the
%% code that will. One that was stopped stays stopped: it is still loaded. Answers the
%% applications it started, the last one first.
-spec start_added_packages([binary()]) -> {ok, [atom()]} | {error, #beamtalk_error{}}.
start_added_packages(Names) ->
    % elp:fixme W0023 intentional atom creation
    Added = [App || App <- [binary_to_atom(N) || N <- Names], is_added(App)],
    start_packages(Added, []).

-spec is_added(atom()) -> boolean().
is_added(App) ->
    application:get_key(App, vsn) =:= undefined.

%% After a sync that failed, so that the next one starts them again.
-spec stop_packages([atom()]) -> ok.
stop_packages(Started) ->
    lists:foreach(
        fun(App) ->
            _ = application:stop(App),
            _ = application:unload(App)
        end,
        Started
    ).

-spec start_packages([atom()], [atom()]) -> {ok, [atom()]} | {error, #beamtalk_error{}}.
start_packages([], Started) ->
    {ok, Started};
start_packages([App | Rest], Started) ->
    case application:ensure_all_started(App) of
        {ok, New} ->
            start_packages(Rest, lists:reverse(New) ++ Started);
        {error, Reason} ->
            ok = stop_packages(Started),
            _ = application:unload(App),
            {error,
                load_failed(
                    [
                        "The new native package ",
                        atom_to_binary(App),
                        " could not be started",
                        ?NOTHING_LOADED,
                        beamtalk_error:format_text("~tp", [Reason])
                    ],
                    <<
                        "Fix its configuration, or restart the workspace: "
                        "it may need the new version of a package that is in use"
                    >>
                )}
    end.

%% Load all changed modules of rebar3 packages in one step, or none. Last of a sync's
%% dependency code, so there is never a need to go back to their previous code; if
%% they do not load, `Installed` is undone.
-spec load_packages(
    [#code{}],
    prepared(),
    [installed()],
    beamtalk_repl_loader_support:load_wait()
) -> ok | {error, #beamtalk_error{}, undone()}.
load_packages([], none, _Installed, _LoadWait) ->
    ok;
load_packages(Packages, Prepared, Installed, LoadWait) ->
    %% Free since `prepare_packages/2`: syncs run one at a time.
    _ = [code:soft_purge(M) || #code{module = M} <- Packages],
    case code:finish_loading(Prepared) of
        ok ->
            %% Native modules write no class row (`Beamtalk codeMark`, BT-6758).
            ok = beamtalk_class_derived_cache:invalidate(),
            beamtalk_repl_loader_support:with_load_wait(LoadWait, fun() ->
                lists:foreach(
                    fun(#code{module = Module} = Code) ->
                        ok = beamtalk_repl_loader_support:note_loaded(Module),
                        true = ets:insert(?TABLE, Code#code{binary = undefined})
                    end,
                    Packages
                )
            end);
        {error, Reasons} ->
            Undone = restore_all(lists:reverse(Installed), LoadWait),
            Refused = [{M, reason_text(R)} || {M, R} <- Reasons],
            {error, package_error(Packages, Refused, maps:get(modules, Undone), ?RESTART_HINT),
                Undone}
    end.

-spec reason_text(term()) -> binary().
reason_text(on_load_not_allowed) ->
    <<"it runs code of its own when it is loaded, as a module with native C code does">>;
reason_text(Reason) ->
    beamtalk_error:format_text("~tp", [Reason]).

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

-spec package_error([#code{}], [{module(), iodata()}], binary()) -> #beamtalk_error{}.
package_error(Packages, Refused, Hint) ->
    package_error(Packages, Refused, [], Hint).

%% `Lost` are the modules of other dependency code that could not be restored.
-spec package_error([#code{}], [{module(), iodata()}], [module()], binary()) ->
    #beamtalk_error{}.
package_error(Packages, Refused, Lost, Hint) ->
    Names = #{M => Name || #code{module = M, dependency = Name} <- Packages},
    load_failed(
        [
            "A changed native package could not be loaded",
            case Lost of
                [] -> ?NOTHING_LOADED;
                _ -> ": "
            end,
            lists:join("; ", [
                [maps:get(M, Names), " (module ", atom_to_binary(M), "): ", Reason]
             || {M, Reason} <- Refused
            ]),
            [[". ", not_restored(Lost)] || Lost =/= []]
        ],
        Hint
    ).

-spec load_failed(iodata(), binary()) -> #beamtalk_error{}.
load_failed(Message, Hint) ->
    beamtalk_repl_errors:make(
        dependency_load_failed, 'Workspace', iolist_to_binary(Message), Hint
    ).

%%% ============================================================================
%%% The record of loaded code
%%% ============================================================================

-doc """
Record the dependency code of the project at `ProjectPath` that was just activated
(`beamtalk_workspace_bootstrap:activate_dependency_modules/1`), in `Order`
(`load_order/1`), with `Errors` the modules that could not be. Without a workspace nothing is recorded: a table made here
would belong to the calling process and outlive the project (BT-6888).
""".
-spec record_activated(file:filename(), [file:filename()], [{atom(), term()}]) -> ok.
record_activated(ProjectPath, Order, Errors) ->
    case has_table() of
        true ->
            BuildDir = build_dir(ProjectPath),
            ok = record_order(BuildDir, [beamtalk_native_text:from_native(N) || N <- Order]),
            record_modules(ProjectPath, BuildDir, Errors);
        false ->
            ok
    end.

-doc """
The `.beam` that the class module `Module` of a dependency was loaded from: the file can be a
newer one by now.
""".
-spec loaded_binary(module()) -> {ok, binary()} | error.
loaded_binary(Module) ->
    case has_table() andalso ets:lookup(?TABLE, Module) of
        [#code{kind = class, binary = Binary}] when is_binary(Binary) -> {ok, Binary};
        _ -> error
    end.

%% The order decides whose protocol a plain `uses: Name` of the project takes when
%% several dependencies have one of that name (BT-6949).
-spec record_order(file:filename(), [binary()]) -> ok.
record_order(BuildDir, Names) ->
    true = ets:insert(?TABLE, {order, {order, BuildDir}, Names}),
    ok.

%% Whether two dependencies that were there before have changed places. One that is new,
%% or gone, comes with a change of the loaded code.
-spec is_reordered(file:filename(), [binary()]) -> boolean().
is_reordered(BuildDir, Names) ->
    case ets:lookup(?TABLE, {order, BuildDir}) of
        [{order, _, Previous}] ->
            [N || N <- Previous, lists:member(N, Names)] =/=
                [N || N <- Names, lists:member(N, Previous)];
        [] ->
            false
    end.

-spec record_modules(file:filename(), file:filename(), [{atom(), term()}]) -> ok.
record_modules(ProjectPath, BuildDir, Errors) ->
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
    %% A build of the project that is older has not seen these.
    Since = lists:max([
        0
        | [
            Written
         || #code{file = File} <- rows(BuildDir),
            {ok, #file_info{mtime = Written}} <- [
                file:read_file_info(File, [raw, {time, posix}])
            ]
        ]
    ]),
    true = ets:insert(
        ?TABLE,
        {changes, {changes, BuildDir}, #{since => Since, names => [], sources => #{}}}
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
                    true = ets:insert(
                        ?TABLE,
                        Code#code{
                            binary = Binary,
                            md5 = Md5,
                            source = source_path(Code),
                            field_kinds = beamtalk_class_heritage:own_field_kinds(Module)
                        }
                    ),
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
    beamtalk_module_activation:build_dir(beamtalk_source_path:absname(ProjectPath)).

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
    [
        #{name => atom_to_list(Name), superclass => atom_to_list(Superclass)}
     || {Name, Superclass} <- superclasses(Binary)
    ].

%% The classes of a module, each with its superclass.
-spec superclasses(binary()) -> [{atom(), atom()}].
superclasses(Binary) ->
    {ok, {_, [{attributes, Attributes}]}} = beam_lib:chunks(Binary, [attributes]),
    proplists:get_value(beamtalk_class, Attributes, []).

%% The `.bt` file a class module says it is from. A new one is not loaded yet, so
%% its attribute is read from the file, against the root the build noted beside it.
%% The build can write the project's name another way than the workspace, and the protocols
%% of the file are recorded by the workspace's.
-spec source_path(#code{}) -> file:filename() | undefined.
source_path(#code{kind = native}) ->
    undefined;
source_path(#code{kind = class, module = Module, file = File}) ->
    case beamtalk_reflection:source_file_bytes_from_beam(Module, File) of
        nil -> undefined;
        Path -> beamtalk_repl_paths:project_file(beamtalk_native_text:to_native(Path))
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
