%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_repl_loader_recompile).

%%% **DDD Context:** Workspace Context

-moduledoc """
Compiling loaded classes again because something they were compiled from has changed: a
protocol they use (`beamtalk_repl_loader_protocol`), or their superclass.

The text is the one the workspace has of the class, unsaved edits included. It does not
change, so nothing is written to the ChangeLog.

## Subclasses (BT-7127, BT-7128, BT-7196)

`beamtalk_class_heritage` answers what the code of a subclass fixes about the classes above it,
and keeps what each class was compiled for. The one install of a class
(`beamtalk_repl_loader_support:install_step/2`) runs in `with_subclasses/2`, which then compiles the
classes again that were compiled for something else, superclasses first and each module once. That is
because of this load, or because `ClassBuilder` changed a class before, which compiles nothing.

A project load does this once at its end (`stale_subclasses/0`). What one that is stopped before
leaves is compiled by the next.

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
    stale_subclasses/0,
    compiled/1,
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
    recompile(Class, Opts, fun beamtalk_repl_loader_reload:install_reload_result/2).

-spec recompile(class_name(), map(), fun((term(), string()) -> Result)) -> {string(), Result} when
    Result :: {ok, [map()]} | {error, term()}.
recompile(Class, Opts, Install) ->
    beamtalk_repl_loader_support:run_edit(
        [atom_to_binary(Class)],
        fun() ->
            {Path, Compiled} = compile(Class, Opts),
            case Compiled of
                {error, _} -> {Path, Compiled};
                _ -> {Path, Install(Compiled, Path)}
            end
        end,
        fun(Refusal) -> {"", {error, Refusal}} end
    ).

%%% Subclasses

-doc """
Run `Install`, which loads `Classes`, and compile the `beamtalk_class_heritage:stale/0` ones again
that have to do with these: one of them is above, or it is or is below the class whose change they
have not followed. Inside a project load that is put off to its end.
""".
-spec with_subclasses([class_name()], fun(() -> Result)) -> Result when
    Result :: {ok, term()} | {error, term()}.
with_subclasses(Classes, Install) ->
    Before = [{Class, beamtalk_class_heritage:before_change(Class)} || Class <- Classes],
    Result = Install(),
    case Result of
        {ok, _} ->
            [ok = beamtalk_class_heritage:arrived(Class, H, Classes) || {Class, H} <- Before],
            case beamtalk_repl_loader_support:in_project_load() of
                true ->
                    ok;
                false ->
                    Stale = [S || S <- beamtalk_class_heritage:stale(), concerns(S, Classes)],
                    {Changed, Left} = recompile_all(Stale, stop_at()),
                    ok = warn(not_recompiled(Changed, Left))
            end;
        {error, _} ->
            ok
    end,
    Result.

-spec concerns({class_name(), class_name()}, [class_name()]) -> boolean().
concerns({Stale, Changed}, Classes) ->
    Below = beamtalk_class_heritage:subclasses([Changed]),
    lists:any(
        fun(Class) ->
            Class =:= Changed orelse lists:member(Class, Below) orelse
                lists:member(Stale, beamtalk_class_registry:all_subclasses(Class))
        end,
        Classes
    ).

-spec stop_at() -> integer() | infinity.
stop_at() ->
    case beamtalk_workspace_install_job:env_deadline() of
        infinity -> infinity;
        Ms -> erlang:monotonic_time(millisecond) + Ms div 2
    end.

-doc """
The end of a project load: compile all classes again that were compiled for something else than
their superclass is now. Answers the changed superclasses and what was not compiled.
""".
-spec stale_subclasses() -> {[class_name()], left()}.
stale_subclasses() ->
    recompile_all(beamtalk_class_heritage:stale(), infinity).

-doc "The workspace has installed these classes, as the compiler or a loader answered them.".
-spec compiled([map()]) -> ok.
compiled(Classes) ->
    beamtalk_class_heritage:compiled([
        {Name, Started}
     || #{compile_started := Started} = Class <- Classes,
        Name <- beamtalk_repl_loader_support:class_name_atoms([Class])
    ]).

%% One that can't be compiled is given up until its file is loaded again or a class above it
%% changes. One that there is no time for stays stale.
-spec recompile_all([{class_name(), class_name()}], integer() | infinity) ->
    {[class_name()], left()}.
recompile_all([], _StopAt) ->
    {[], #{failed => [], no_source => [], no_time => []}};
recompile_all(Stale, StopAt) ->
    Started = beamtalk_class_heritage:stamp(),
    {Classes, Changed} = lists:unzip(Stale),
    {Targets, NoSource} = partition_by_source(Classes),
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
    FailedModules = [module_of(Class) || {Class, _, _} <- Failed],
    GivenUp = [
        Class
     || Class <- Classes,
        not lists:member(Class, Targets) orelse lists:member(module_of(Class), FailedModules)
    ],
    ok = beamtalk_class_heritage:given_up(GivenUp, Started),
    {lists:usort(Changed), #{failed => Failed, no_source => NoSource, no_time => NoTime}}.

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
            case recompile(Class, #{}, fun beamtalk_repl_loader_reload:install_subclass/2) of
                {_, {ok, _}} -> recompile_each(Rest, StopAt, Failed);
                {Path, {error, Why}} -> recompile_each(Rest, StopAt, [{Class, Path, Why} | Failed])
            end
    end.

%% The first class of each module: loading a module replaces all of its classes.
-spec one_per_module([class_name()]) -> [class_name()].
one_per_module(Classes) ->
    lists:uniq(fun module_of/1, Classes).

-spec module_of(class_name()) -> module() | {no_module, class_name()}.
module_of(Class) ->
    case beamtalk_class_metadata:lookup_module(Class) of
        {ok, Module} -> Module;
        not_found -> {no_module, Class}
    end.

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
