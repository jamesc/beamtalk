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

A class that something else changed, such as `ClassBuilder`, is compared with what it handed down
before that (`beamtalk_workspace_meta:superclasses_changed/1`), by the next load of it or of a class
below it.

A project load does this once at its end (`subclasses_of_batch/1`), for the subclasses that it
has not loaded itself. One that is stopped before leaves it to the next.

A subclass that can't be compiled again goes on with its old code, and the reply says so. The
next project load that covers its file tries it again.

The load of one class and all that follows from it are one edit, which an interrupt does not
stop. An edit is ended after `install_job_deadline_ms`, so after half of that time the reply
names the subclasses that are left.
""".

-export([
    partition_by_source/1,
    compile/2,
    recompile/2,
    with_subclasses/2,
    subclasses_of_batch/1,
    not_recompiled/2
]).

-include_lib("kernel/include/logger.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

-type class_name() :: atom().
-type failure() :: {class_name(), string(), term()}.
%% The subclasses that were not compiled again, and why.
-type left() :: #{failed := [failure()], no_source := [binary()], no_time := [class_name()]}.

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
    Path = class_file(Class),
    Indexes = maps:merge(beamtalk_repl_compiler:build_class_indexes(), Opts),
    {Path, beamtalk_repl_loader_reload:compile_reload_source_by_path(Source, Path, Class, Indexes)}.

%% `""` for a class without a file.
-spec class_file(class_name()) -> string().
class_file(Class) ->
    Key = beamtalk_repl_loader_support:normalize_class_source_key(Class),
    case beamtalk_repl_loader_changelog_entries:class_source_file(Key) of
        nil -> "";
        File -> beamtalk_native_text:to_native(File)
    end.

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
    Own = [
        {Class, Heritage}
     || Class <- Classes,
        Heritage <- [beamtalk_class_heritage:before_change(Class)],
        Heritage =/= no_subclasses
    ],
    case Install() of
        {ok, _} = Installed ->
            ok = see_to_subclasses(Classes, Own),
            Installed;
        {error, _} = Failed ->
            Failed
    end.

%% After the install: a new class is below its superclass then.
-spec see_to_subclasses([class_name()], [{class_name(), beamtalk_class_heritage:heritage()}]) -> ok.
see_to_subclasses(Classes, Own) ->
    PutOff =
        beamtalk_repl_loader_support:in_project_load() andalso
            beamtalk_workspace_meta:put_off_subclasses(lists:flatmap(fun to_put_off/1, Own)),
    case PutOff of
        true ->
            ok;
        false ->
            Noted = beamtalk_workspace_meta:superclasses_before(),
            Changed = changed(Own ++ [Entry || {C, _} = Entry <- Noted, concerns(C, Classes)]),
            %% First, as each subclass is a load too, which would find them again.
            ok = done(Noted, Changed, Classes),
            warn(not_recompiled(Changed, recompile_all(Changed, Classes, stop_at())))
    end.

-spec to_put_off({class_name(), beamtalk_class_heritage:heritage()}) ->
    [{class_name(), beamtalk_class_heritage:heritage()}].
to_put_off({Class, Before} = Entry) ->
    case changed([Entry]) of
        [] -> [Entry];
        [_] -> beamtalk_class_heritage:compiled_for(Class, Before)
    end.

%% Whether one of `Classes` is `Changed` or below it.
-spec concerns(class_name(), [class_name()]) -> boolean().
concerns(Changed, Classes) ->
    Below = [Changed | beamtalk_class_registry:all_subclasses(Changed)],
    lists:any(fun(Class) -> lists:member(Class, Below) end, Classes).

%% All classes below `Changed` are compiled now, so what is noted for those holds no longer either.
-spec done([Entry], [class_name()], [class_name()]) -> ok when
    Entry :: {class_name(), beamtalk_class_heritage:heritage()}.
done([], _Changed, _Classes) ->
    ok;
done(Noted, Changed, Classes) ->
    Below = beamtalk_class_heritage:subclasses(Changed),
    beamtalk_workspace_meta:subclasses_done([
        Entry
     || {Class, _} = Entry <- Noted,
        lists:member(Class, Changed ++ Below) orelse concerns(Class, Classes)
    ]).

-spec stop_at() -> integer() | infinity.
stop_at() ->
    case beamtalk_workspace_install_job:env_deadline() of
        infinity -> infinity;
        Ms -> erlang:monotonic_time(millisecond) + Ms div 2
    end.

-doc """
The end of a project load: compile the subclasses again that need it and that the load has not
loaded. Answers the changed superclasses and what was not compiled.
""".
-spec subclasses_of_batch(beamtalk_repl_loader_support:load_wait()) ->
    {[class_name()], left()}.
subclasses_of_batch(LoadWait) ->
    Before = beamtalk_workspace_meta:superclasses_before(),
    Changed = changed(Before),
    Loaded =
        case Changed of
            [] ->
                [];
            _ ->
                lists:flatmap(
                    fun beamtalk_module_activation:extract_class_names/1,
                    beamtalk_repl_loader_support:loaded_modules(LoadWait)
                )
        end,
    Left = recompile_all(Changed, Loaded, infinity),
    %% The loads above have noted classes too, which hand down the same as before. Anything else is
    %% a change since then, by `ClassBuilder` say, and stays for the next load or sync.
    Same = [
        Entry
     || Entry <- beamtalk_workspace_meta:superclasses_before(), changed([Entry]) =:= []
    ],
    ok = beamtalk_workspace_meta:subclasses_done(Before ++ Same),
    {Changed, Left}.

-spec changed([{class_name(), beamtalk_class_heritage:heritage()}]) -> [class_name()].
changed(Before) ->
    lists:usort([
        Class
     || {Class, Old} <- Before, beamtalk_class_heritage:of_class(Class) =/= Old
    ]).

%% `Loaded` are the classes that were compiled from what the superclasses are now.
-spec recompile_all([class_name()], [class_name()], integer() | infinity) -> left().
recompile_all([], _Loaded, _StopAt) ->
    #{failed => [], no_source => [], no_time => []};
recompile_all(Changed, Loaded, StopAt) ->
    Affected = beamtalk_class_heritage:subclasses(Changed) -- Loaded,
    {Targets, NoSource} = partition_by_source(Affected),
    {Failed, NoTime} = recompile_each(one_per_module(Targets), StopAt, []),
    lists:foreach(
        fun(Class) ->
            case class_file(Class) of
                "" ->
                    ok;
                Path ->
                    beamtalk_workspace_meta:load_file_again(beamtalk_repl_paths:project_file(Path))
            end
        end,
        [Class || {Class, _, _} <- Failed] ++ NoTime
    ),
    #{failed => Failed, no_source => NoSource, no_time => NoTime}.

-spec recompile_each([class_name()], integer() | infinity, [failure()]) ->
    {[failure()], [class_name()]}.
recompile_each([], _StopAt, Failed) ->
    {lists:reverse(Failed), []};
recompile_each([Class | Rest] = Classes, StopAt, Failed) ->
    %% An atom is greater than any number.
    case erlang:monotonic_time(millisecond) < StopAt of
        false ->
            {lists:reverse(Failed), Classes};
        true ->
            case recompile(Class, #{}) of
                {_, {ok, _}} -> recompile_each(Rest, StopAt, Failed);
                {Path, {error, Why}} -> recompile_each(Rest, StopAt, [{Class, Path, Why} | Failed])
            end
    end.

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

-spec warn([binary()]) -> ok.
warn(Texts) ->
    lists:foreach(
        fun(Text) ->
            ?LOG_WARNING("~ts", [Text], #{domain => [beamtalk, runtime]}),
            beamtalk_refactor_support:note_changelog_result({warning, Text})
        end,
        Texts
    ).

-doc "What to tell the user about the subclasses of `Changed` that were not compiled again.".
-spec not_recompiled([class_name()], left()) -> [binary()].
not_recompiled(Changed, #{failed := Failed, no_source := NoSource, no_time := NoTime}) ->
    Superclasses = names(Changed),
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
                " does not reach these subclasses, ",
                Why,
                ": ",
                Names,
                ". They keep their old code, which may not work. Load them again"
            ])
         || {[_ | _], Why, Names} <- [
                {NoSource, "which the workspace has no source of", lists:join(", ", NoSource)},
                {NoTime, "as compiling them all takes too long", names(NoTime)}
            ]
        ].

-spec names([class_name()]) -> iolist().
names(Classes) ->
    lists:join(", ", [atom_to_binary(C) || C <- Classes]).

-spec reason_text(term()) -> binary().
reason_text(Reason) ->
    #beamtalk_error{message = Message} = beamtalk_repl_errors:ensure_structured_error(Reason),
    beamtalk_text:to_binary(Message).
