%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_class_heritage).

%%% **DDD Context:** Object System Context

-moduledoc """
What the compiled code of a subclass fixes about the classes above it (BT-7127, BT-7128).

A subclass reads almost everything of its superclasses while it runs, so a superclass can be
loaded again without them. Two things decide what code is generated for it:

* which class of the standard library the chain ends in (`Actor`, `Server`, `Value`, `Object`,
  ...). It makes the class a process or a value. The nearest one is compared, so no list of
  the kinds the compiler tells apart is needed here. While a class of the chain is not loaded,
  it is `unknown`, and the class was compiled as an actor.
* which inherited fields are `late`: a read of one is compiled with a check.

`of_class/1` answers both for the subclasses of a class. When a load changes the answer, the
subclasses have to be compiled again: the workspace does (`beamtalk_repl_loader_recompile`),
and for a load that is not the workspace's `warn_changed/3` logs which.

## What a class was compiled for

`changed/3` keeps, for each class below a changed one, what its superclass handed down when it was
compiled (BT-7196). `stale/0` compares that with what the superclass hands down now. So it does not
matter what made the change, `ClassBuilder` or a load, when it was made, or how often: a class whose
superclass is again what it was needs nothing, and one that has another superclass by now is
compared with that one.

A class without a row is up to date: nothing above it has changed since it was compiled. A row goes
when the class is compiled again (`compiled/1`). That takes time, and a change can come meanwhile, which the
compile has seen or not. So a compile starts with a `stamp/0`, a change has one too, and a class whose
compile is older than the last change is to be compiled once more. A class that is new, or gets another
superclass, was not below the changed one when that changed, so the time of the last change is kept for
each changed class too, and `compiled/1` looks at those above.

A class that a build has compiled has no such time. What it was compiled for follows from the other
modules of the build (`built/2`).
""".

-export([own_field_kinds/1, of_class/1, of_class/2, subclasses/1, before_change/1, warn_changed/3]).
-export([
    ensure_table/0,
    stamp/0,
    arrived/3,
    compiled/1,
    built/2,
    given_up/2,
    loaded_again/1,
    renamed/2,
    removed/1,
    stale/0
]).

-export_type([heritage/0, stamp/0, built/0, field_kinds/0]).

-include_lib("kernel/include/logger.hrl").

-type class_name() :: beamtalk_object_class:class_name().
-type heritage() :: #{base := class_name() | none | unknown, late := [atom()]}.
-type stamp() :: integer().
%% The kind of each field that a class declares itself.
-type field_kinds() :: #{atom() => eager | late}.
%% The classes of a build: the fields and the superclass that each has there.
-type built() :: #{class_name() => {field_kinds(), class_name()}}.

%% `{Class, CompiledFor, LastChange, Changed, GivenUp}`: `CompiledFor` is `outdated` when the class
%% was compiled during a change, `Changed` the class above it that changed last, and `GivenUp` when
%% it was found that the class can't be compiled, or `never`.
%% `{{changed, Class}, LastChange}`: when `Class` itself changed.
-define(COMPILED_FOR, beamtalk_class_compiled_for).

-doc "What `Class` hands down to its subclasses.".
-spec of_class(class_name()) -> heritage().
of_class(Class) ->
    heritage({Class, #{}}, #{}).

-doc """
`of_class/1` while the module of `Class` is being loaded, when its metadata can't be asked for
yet: `Meta` is that metadata.
""".
-spec of_class(class_name(), map()) -> heritage().
of_class(Class, Meta) ->
    maybe
        {ok, Module} ?= beamtalk_class_metadata:lookup_module(Class),
        false ?= beamtalk_module_name:is_stdlib_module(Module),
        {ok, Super} ?= beamtalk_class_metadata:lookup_superclass(Class),
        true ?= Super =/= none,
        heritage({Super, field_kinds(Meta)}, #{})
    else
        _ -> of_class(Class)
    end.

%% The kinds of a field that several classes declare are those of the lowest one. `Built` goes
%% before what is loaded.
-spec heritage({class_name(), field_kinds()}, built()) -> heritage().
heritage(Start, Built) ->
    Step = fun({Name, Kinds}, _Depth) ->
        case Built of
            #{Name := {Own, Super}} ->
                {next, {Super, maps:merge(Own, Kinds)}};
            _ ->
                loaded_step(Name, Kinds)
        end
    end,
    case beamtalk_hierarchy:walk_or_warn(Start, Step, "beamtalk_class_heritage", #{}) of
        {found, Answer} -> Answer;
        {cycle, {_Name, Kinds}} -> answer(unknown, Kinds)
    end.

-spec loaded_step(class_name(), field_kinds()) ->
    {found, heritage()} | {next, {class_name(), field_kinds()}}.
loaded_step(Name, Kinds) ->
    case beamtalk_class_metadata:lookup_module(Name) of
        not_found ->
            {found, answer(unknown, Kinds)};
        {ok, Module} ->
            case beamtalk_module_name:is_stdlib_module(Module) of
                true ->
                    {found, answer(Name, Kinds)};
                false ->
                    All = maps:merge(own_field_kinds(Module), Kinds),
                    case beamtalk_class_metadata:lookup_superclass(Name) of
                        {ok, none} -> {found, answer(none, All)};
                        {ok, Super} -> {next, {Super, All}};
                        not_found -> {found, answer(unknown, All)}
                    end
            end
    end.

-spec answer(class_name() | none | unknown, field_kinds()) -> heritage().
answer(Base, Kinds) ->
    #{base => Base, late => lists:sort([Field || {Field, late} <- maps:to_list(Kinds)])}.

-doc "The kinds of the fields that the class of `Module` declares itself.".
-spec own_field_kinds(module()) -> field_kinds().
own_field_kinds(Module) ->
    case beamtalk_class_metadata:read_meta(Module) of
        {ok, Meta} -> field_kinds(Meta);
        not_available -> #{}
    end.

-spec field_kinds(map()) -> field_kinds().
field_kinds(Meta) ->
    maps:get(field_kinds, Meta, #{}).

-doc "All classes below these, each once and none of them, a superclass before its subclasses.".
-spec subclasses([class_name()]) -> [class_name()].
subclasses(Classes) ->
    Below = lists:usort(lists:flatmap(fun beamtalk_class_registry:all_subclasses/1, Classes)),
    [Name || {_, Name} <- lists:sort([{depth(C), C} || C <- Below -- Classes])].

-spec depth(class_name()) -> non_neg_integer().
depth(Class) ->
    Step = fun({Name, Depth}, _) ->
        case beamtalk_class_metadata:lookup_superclass(Name) of
            {ok, Super} when Super =/= none -> {next, {Super, Depth + 1}};
            _ -> {found, Depth}
        end
    end,
    case beamtalk_hierarchy:walk_or_warn({Class, 0}, Step, "beamtalk_class_heritage", #{}) of
        {found, Depth} -> Depth;
        {cycle, {_Name, Depth}} -> Depth
    end.

-doc """
What to give `warn_changed/3` once `Class` has changed. `no_subclasses` costs one read of the
class table.
""".
-spec before_change(class_name()) -> heritage() | no_subclasses.
before_change(Class) ->
    case beamtalk_class_registry:direct_subclasses(Class) of
        [] -> no_subclasses;
        [_ | _] -> of_class(Class)
    end.

-doc """
Log which subclasses have to be compiled and loaded again after a change of `Class` that is not
an install of the workspace, which does that itself. `Meta` is the metadata of the new class.
Either way they are `stale/0` until then. To be called when the class can be read and the compiler
knows it, so that a compile that starts afterwards sees the change.

A module that brings a class which was missing above others is no change: a system loads its
modules in any order, and the build compiled the subclasses for what is loaded now. A class
without a module (`ClassBuilder`) was in no build. A class of the standard library is no change
either: it replaces what it was at the start of the VM.
""".
-spec warn_changed(class_name(), heritage() | no_subclasses, map()) -> ok.
warn_changed(Class, no_subclasses, _Meta) ->
    %% One can be in the middle of its compile.
    mark_changed(Class, stamp());
warn_changed(Class, #{base := Base} = Before, Meta) ->
    case of_class(Class, Meta) of
        Before ->
            ok;
        #{base := Class} when Base =/= unknown ->
            ok;
        After ->
            case Base =/= unknown orelse beamtalk_class_metadata:is_module_less(Class) of
                true ->
                    Installs = fun(C) ->
                        beamtalk_workspace_callback:installs_class(C) =:= true
                    end,
                    ok = changed(Class, Before, Installs),
                    _ = Installs(Class) orelse log_changed(Class, Before, After),
                    ok;
                false ->
                    ok
            end
    end.

-spec log_changed(class_name(), heritage(), heritage()) -> ok.
log_changed(Class, Before, After) ->
    Subclasses = subclasses([Class]),
    ?LOG_WARNING(
        "~ts has changed in a way that its loaded subclasses were not compiled "
        "for. Compile and load them again: ~ts",
        [Class, lists:join(", ", [atom_to_binary(S) || S <- Subclasses])],
        #{
            class => Class,
            before => Before,
            now => After,
            subclasses => Subclasses,
            domain => [beamtalk, runtime]
        }
    ).

%%% What a class was compiled for

-doc "Create the table of what classes were compiled for, if it is not there.".
-spec ensure_table() -> ok.
ensure_table() ->
    beamtalk_ets_heir:ensure_shared_table(?COMPILED_FOR, [set, public, named_table]).

-doc "The time of a compile or a change, later than all before. A compile takes it at its start.".
-spec stamp() -> stamp().
stamp() ->
    erlang:unique_integer([monotonic]).

-doc """
The workspace has installed `Class`, which was missing above others: they were compiled with no
superclass, unless they are among `Together`, which were installed with it. For a module that
something else loads that is no change (`warn_changed/3`). `Before` is what `before_change/1`
answered.
""".
-spec arrived(class_name(), heritage() | no_subclasses, [class_name()]) -> ok.
arrived(Class, #{base := unknown} = Before, Together) ->
    changed(Class, Before, fun(C) -> lists:member(C, Together) end);
arrived(_Class, _Before, _Together) ->
    ok.

%% `Class` handed down `Before` until now. The classes for which `Together` holds were compiled
%% with it, for what there is now.
-spec changed(class_name(), heritage(), fun((class_name()) -> boolean())) -> ok.
changed(Class, Before, Together) ->
    Now = stamp(),
    %% First, so that a class which is not among the subclasses yet finds it (`compiled/1`).
    ok = mark_changed(Class, Now),
    lists:foreach(
        fun(Below) ->
            Together(Below) orelse
                add({Below, handed_before(Below, Class, Before), Now, Class, never})
        end,
        subclasses([Class])
    ).

-spec mark_changed(class_name(), stamp()) -> ok.
mark_changed(Class, Now) ->
    true = ets:insert(?COMPILED_FOR, {{changed, Class}, Now}),
    ok.

%% A class that has a row already was compiled for what that says, not for what this changes.
-spec add({class_name(), heritage() | outdated, stamp(), class_name(), never}) -> true.
add({Below, _CompiledFor, Now, Class, never} = Row) ->
    ets:insert_new(?COMPILED_FOR, Row) orelse
        ets:update_element(?COMPILED_FOR, Below, [{3, Now}, {4, Class}]) orelse
        %% It was compiled in between.
        add(Row).

%% What the superclass of `Below` handed down when `Changed`, above it, handed down `Before`: the
%% classes in between have not changed.
-spec handed_before(class_name(), class_name(), heritage()) -> heritage().
handed_before(Below, Changed, #{base := Base, late := Late} = Before) ->
    Step = fun
        ({Name, Kinds}, _Depth) when Name =:= Changed ->
            {found, answer(Base, maps:merge(#{Field => late || Field <- Late}, Kinds))};
        ({Name, Kinds}, _Depth) ->
            All =
                case beamtalk_class_metadata:lookup_module(Name) of
                    {ok, Module} -> maps:merge(own_field_kinds(Module), Kinds);
                    not_found -> Kinds
                end,
            case beamtalk_class_metadata:lookup_superclass(Name) of
                {ok, Super} when Super =/= none -> {next, {Super, All}};
                _ -> {found, Before}
            end
    end,
    maybe
        {ok, Above} ?= beamtalk_class_metadata:lookup_superclass(Below),
        {found, Answer} ?=
            beamtalk_hierarchy:walk_or_warn({Above, #{}}, Step, "beamtalk_class_heritage", #{}),
        Answer
    else
        %% A cycle, or it was removed just now.
        _ -> Before
    end.

-doc """
These classes have new code, whose compile started at the given `stamp/0`. A class with a change
above it since then is in `stale/0`.
""".
-spec compiled([{class_name(), stamp()}]) -> ok.
compiled(Classes) ->
    lists:foreach(
        fun({Class, Started}) ->
            case ets:lookup(?COMPILED_FOR, Class) of
                [{_, _, LastChange, _, _} = Row] when LastChange < Started ->
                    %% Not one that has changed since the read.
                    ets:delete_object(?COMPILED_FOR, Row);
                _ ->
                    true
            end,
            case ets:member(?COMPILED_FOR, Class) of
                true ->
                    outdate(Class);
                false ->
                    case changed_above(Class, Started) of
                        {found, {Above, Changed}} ->
                            add({Class, outdated, Changed, Above, never}),
                            outdate(Class);
                        none ->
                            true
                    end
            end
        end,
        Classes
    ).

%% The nearest class above `Class` that has changed since `Started`, and when.
-spec changed_above(class_name(), stamp()) -> {found, {class_name(), stamp()}} | none.
changed_above(Class, Started) ->
    Step = fun(Name, _Depth) ->
        case beamtalk_class_metadata:lookup_superclass(Name) of
            {ok, Super} when Super =/= none ->
                case ets:lookup(?COMPILED_FOR, {changed, Super}) of
                    [{_, Changed}] when Changed > Started ->
                        {found, {Super, Changed}};
                    _ ->
                        {next, Super}
                end;
            _ ->
                {found, none}
        end
    end,
    case beamtalk_hierarchy:walk_or_warn(Class, Step, "beamtalk_class_heritage", #{}) of
        {found, {_, _} = Found} -> {found, Found};
        {found, none} -> none;
        {cycle, _} -> none
    end.

-spec outdate(class_name()) -> boolean().
outdate(Class) ->
    ets:update_element(?COMPILED_FOR, Class, {2, outdated}).

-doc """
These classes have the code of a build, which has compiled the classes in `Built` for each other.
So a change since the build is not lost, whenever it was made.
""".
-spec built([class_name()], built()) -> ok.
built(Classes, Built) ->
    lists:foreach(
        fun(Class) ->
            #{Class := {_Kinds, Super}} = Built,
            compiled_for(Class, Super, heritage({Super, #{}}, Built))
        end,
        Classes
    ).

-spec compiled_for(class_name(), class_name(), heritage()) -> ok.
compiled_for(Class, Super, CompiledFor) ->
    %% A row that is there knows which class has changed, and one can come meanwhile.
    _ = ets:insert_new(?COMPILED_FOR, {Class, CompiledFor, stamp(), Super, never}),
    _ = [
        ets:update_element(?COMPILED_FOR, Class, [{2, CompiledFor}, {5, never}])
     || {_, Other, _, _, _} <- ets:lookup(?COMPILED_FOR, Class), Other =/= CompiledFor
    ],
    %% It is up to date, unless something changes after the row was read.
    _ = [
        ets:delete_object(?COMPILED_FOR, Row)
     || Row <- ets:lookup(?COMPILED_FOR, Class),
        {ok, Above} <- [beamtalk_class_metadata:lookup_superclass(Class)],
        of_class(Above) =:= CompiledFor
    ],
    ok.

-doc """
These classes can't be compiled, as was found by an attempt that started at `Started`. They are not
`stale/0` until a class above them changes again. What they were compiled for stays known: the
superclass can become that again.
""".
-spec given_up([class_name()], stamp()) -> ok.
given_up(Classes, Started) ->
    lists:foreach(
        fun(Class) -> ets:update_element(?COMPILED_FOR, Class, {5, Started}) end, Classes
    ).

-doc "These classes have new code, so one that was given up counts again.".
-spec loaded_again([class_name()]) -> ok.
loaded_again(Classes) ->
    lists:foreach(
        fun(Class) -> ets:update_element(?COMPILED_FOR, Class, {5, never}) end, Classes
    ).

-doc "The class `Old` has the name `New` now, with the same code.".
-spec renamed(class_name(), class_name()) -> ok.
renamed(Old, New) ->
    _ = [
        ets:insert(?COMPILED_FOR, setelement(1, Row, New))
     || Row <- ets:lookup(?COMPILED_FOR, Old)
    ],
    _ = [
        ets:update_element(?COMPILED_FOR, Below, {4, New})
     || {Below, _, _, Changed, _} <- ets:tab2list(?COMPILED_FOR), Changed =:= Old
    ],
    removed(Old).

-doc "There is no class `Class` any more. A later one of that name has other code.".
-spec removed(class_name()) -> ok.
removed(Class) ->
    true = ets:delete(?COMPILED_FOR, Class),
    true = ets:delete(?COMPILED_FOR, {changed, Class}),
    ok.

-doc """
The loaded classes whose code was compiled for something else than their superclass hands down now,
a superclass before its subclasses, each with the class above it that changed last. Not one that
`ClassBuilder` has made since: it has no compiled code. Nor one whose superclass is missing, nor one
that was given up after the last change (`given_up/2`). No classes when the table is not there (the
runtime has not started).
""".
-spec stale() -> [{class_name(), class_name()}].
stale() ->
    case ets:whereis(?COMPILED_FOR) of
        undefined -> [];
        _ -> stale_in_table()
    end.

-spec stale_in_table() -> [{class_name(), class_name()}].
stale_in_table() ->
    Stale = [
        {depth(Class), Class, Changed}
     || {Class, CompiledFor, LastChange, Changed, GivenUp} <- ets:tab2list(?COMPILED_FOR),
        GivenUp =:= never orelse LastChange > GivenUp,
        {ok, Super} <- [beamtalk_class_metadata:lookup_superclass(Class)],
        Super =/= none,
        not beamtalk_class_metadata:is_module_less(Class),
        #{base := Base} = Now <- [of_class(Super)],
        Now =/= CompiledFor,
        Base =/= unknown
    ],
    [{Class, Changed} || {_, Class, Changed} <- lists:sort(Stale)].
