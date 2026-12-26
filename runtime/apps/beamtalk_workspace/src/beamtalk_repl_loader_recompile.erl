%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_repl_loader_recompile).

%%% **DDD Context:** Workspace Context

-moduledoc """
Compiling loaded classes again because something they were compiled from has changed: a
protocol they use (`beamtalk_repl_loader_protocol`), or their superclass.

The text is the one the workspace has of the class, unsaved edits included. It does not
change, so nothing is written to the ChangeLog.

## Subclasses (BT-7127, BT-7128)

`beamtalk_class_heritage` answers what the code of a subclass fixes about the classes above
it. The one install of a class (`beamtalk_repl_loader_support:install_step/2`) runs in
`with_subclasses/2`, which compares that for the classes it loads. Where it differs, all their
loaded subclasses are compiled again, superclasses first and each module once. A load that
changes nothing of it costs two walks up the chain, however many subclasses there are.

A project load does this once at its end (`subclasses_of_batch/1`), for the subclasses that it
has not loaded itself.

A subclass that can't be compiled again goes on with its old code, and the reply says so.
""".

-export([
    partition_by_source/1,
    compile/2,
    recompile/2,
    with_subclasses/2,
    subclasses_of_batch/1,
    not_recompiled/3
]).

-include_lib("kernel/include/logger.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

-type class_name() :: atom().
-type failure() :: {class_name(), string(), term()}.

-doc "`Classes` split into those the workspace has a source of, and the names of the others.".
-spec partition_by_source([class_name()]) -> {[class_name()], [binary()]}.
partition_by_source(Classes) ->
    {With, Without} = lists:partition(
        fun(Class) ->
            Key = beamtalk_repl_loader_support:normalize_class_source_key(Class),
            beamtalk_workspace_meta:get_class_source(Key) =/= undefined
        end,
        Classes
    ),
    {With, [beamtalk_repl_loader_support:normalize_class_source_key(C) || C <- Without]}.

-doc """
Compile `Class`, which `partition_by_source/1` found a source of, and install nothing. Answers
its file too, `""` for none. `Opts` are options of the compile.
""".
-spec compile(class_name(), map()) ->
    {string(), {ok, compiled, binary(), [map()], atom()} | {error, term()}}.
compile(Class, Opts) ->
    Key = beamtalk_repl_loader_support:normalize_class_source_key(Class),
    Source = beamtalk_workspace_meta:get_class_source(Key),
    Path =
        case beamtalk_repl_loader_changelog_entries:class_source_file(Key) of
            nil -> "";
            File -> beamtalk_native_text:to_native(File)
        end,
    Indexes = maps:merge(beamtalk_repl_compiler:build_class_indexes(), Opts),
    {Path, beamtalk_repl_loader_reload:compile_reload_source_by_path(Source, Path, Class, Indexes)}.

-doc "`compile/2` and install, as one edit.".
-spec recompile(class_name(), map()) -> {string(), {ok, [map()]} | {error, term()}}.
recompile(Class, Opts) ->
    beamtalk_repl_loader_support:run_edit(
        [atom_to_binary(Class)],
        fun() ->
            {Path, Compiled} = compile(Class, Opts),
            case Compiled of
                {error, _} -> {Path, Compiled};
                _ -> {Path, beamtalk_repl_loader_reload:install_reload_result(Compiled, Path)}
            end
        end,
        fun(Refusal) -> {"", {error, Refusal}} end
    ).

%%% Subclasses

-doc """
Run `Install`, which loads `Classes`, and compile their subclasses again if they need it.
Inside a project load that is put off to its end.
""".
-spec with_subclasses([class_name()], fun(() -> Result)) -> Result when
    Result :: {ok, term()} | {error, term()}.
with_subclasses(Classes, Install) ->
    Before = [
        {Class, Heritage}
     || Class <- Classes,
        Heritage <- [beamtalk_class_heritage:before_change(Class)],
        Heritage =/= no_subclasses
    ],
    case {Install(), Before} of
        {{ok, _} = Installed, [_ | _]} ->
            case beamtalk_repl_loader_support:put_off_subclasses(Before) of
                true ->
                    ok;
                false ->
                    Changed = changed(Before),
                    ok = warn(Changed, recompile_all(Changed, Classes))
            end,
            Installed;
        {Result, _} ->
            Result
    end.

-doc """
The end of a project load: compile the subclasses again that need it and that the load has not
loaded. Answers the changed superclasses, those that did not compile, and the names of those
without a source.
""".
-spec subclasses_of_batch(beamtalk_repl_loader_support:load_wait()) ->
    {[class_name()], [failure()], [binary()]}.
subclasses_of_batch(LoadWait) ->
    {Before, LoadedModules} = beamtalk_repl_loader_support:take_put_off_subclasses(LoadWait),
    Changed = changed(Before),
    Loaded = lists:flatmap(
        fun beamtalk_module_activation:extract_class_names/1,
        case Changed of
            [] -> [];
            _ -> LoadedModules
        end
    ),
    {Failed, NoSource} = recompile_all(Changed, Loaded),
    {Changed, Failed, NoSource}.

-spec changed([{class_name(), beamtalk_class_heritage:heritage()}]) -> [class_name()].
changed(Before) ->
    [Class || {Class, Old} <- Before, beamtalk_class_heritage:of_class(Class) =/= Old].

%% `Loaded` are the classes that were compiled from what the superclasses are now.
-spec recompile_all([class_name()], [class_name()]) -> {[failure()], [binary()]}.
recompile_all([], _Loaded) ->
    {[], []};
recompile_all(Changed, Loaded) ->
    Affected = beamtalk_class_heritage:subclasses(Changed) -- Loaded,
    {Targets, NoSource} = partition_by_source(Affected),
    Failed = [
        {Class, Path, Reason}
     || Class <- one_per_module(Targets), {Path, {error, Reason}} <- [recompile(Class, #{})]
    ],
    {Failed, NoSource}.

%% The first class of each module: loading a module replaces all of its classes.
-spec one_per_module([class_name()]) -> [class_name()].
one_per_module(Classes) ->
    lists:uniq(
        fun(Class) ->
            case beamtalk_class_metadata:lookup_module(Class) of
                {ok, Module} -> Module;
                not_found -> {no_module, Class}
            end
        end,
        Classes
    ).

-spec warn([class_name()], {[failure()], [binary()]}) -> ok.
warn(Changed, {Failed, NoSource}) ->
    lists:foreach(
        fun(Text) ->
            ?LOG_WARNING("~ts", [Text], #{domain => [beamtalk, runtime]}),
            beamtalk_refactor_support:note_changelog_result({warning, Text})
        end,
        not_recompiled(Changed, Failed, NoSource)
    ).

-doc "What to tell the user about the subclasses of `Changed` that were not compiled again.".
-spec not_recompiled([class_name()], [failure()], [binary()]) -> [binary()].
not_recompiled(Changed, Failed, NoSource) ->
    Superclasses = lists:join(", ", [atom_to_binary(C) || C <- Changed]),
    [
        iolist_to_binary([
            atom_to_binary(Class),
            " does not compile with the changed superclass (",
            Superclasses,
            ") and keeps its old code, which may not work. Fix it and load it again:\n",
            reason_text(Reason)
        ])
     || {Class, _Path, Reason} <- Failed
    ] ++
        [
            iolist_to_binary([
                "The change of ",
                Superclasses,
                " does not reach these subclasses, which the workspace has no source of: ",
                lists:join(", ", NoSource),
                ". They keep their old code, which may not work. Load them again"
            ])
         || NoSource =/= []
        ].

-spec reason_text(term()) -> binary().
reason_text(Reason) ->
    #beamtalk_error{message = Message} = beamtalk_repl_errors:ensure_structured_error(Reason),
    beamtalk_text:to_binary(Message).
