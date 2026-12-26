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
and for a load that is not the workspace's `warn_changed/3` logs which. The workspace, if there
is one, compiles those with its next load that concerns them.
""".

-export([
    of_class/1, of_class/2, subclasses/1, before_change/1, compiled_for/2, warn_changed/3
]).

-export_type([heritage/0]).

-include_lib("kernel/include/logger.hrl").

-type class_name() :: beamtalk_object_class:class_name().
-type heritage() :: #{base := class_name() | none | unknown, late := [atom()]}.

-doc "What `Class` hands down to its subclasses.".
-spec of_class(class_name()) -> heritage().
of_class(Class) ->
    heritage({Class, #{}}).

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
        heritage({Super, field_kinds(Meta)})
    else
        _ -> of_class(Class)
    end.

%% The kinds of a field that several classes declare are those of the lowest one.
-spec heritage({class_name(), #{atom() => eager | late}}) -> heritage().
heritage(Start) ->
    Step = fun({Name, Kinds}, _Depth) ->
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
        end
    end,
    case beamtalk_hierarchy:walk_or_warn(Start, Step, "beamtalk_class_heritage", #{}) of
        {found, Answer} -> Answer;
        {cycle, {_Name, Kinds}} -> answer(unknown, Kinds)
    end.

-spec answer(class_name() | none | unknown, #{atom() => eager | late}) -> heritage().
answer(Base, Kinds) ->
    #{base => Base, late => lists:sort([Field || {Field, late} <- maps:to_list(Kinds)])}.

-spec own_field_kinds(module()) -> #{atom() => eager | late}.
own_field_kinds(Module) ->
    case beamtalk_class_metadata:read_meta(Module) of
        {ok, Meta} -> field_kinds(Meta);
        not_available -> #{}
    end.

-spec field_kinds(map()) -> #{atom() => eager | late}.
field_kinds(Meta) ->
    maps:get(field_kinds, Meta, #{}).

-doc "All classes below any of these, each once, a superclass before its subclasses.".
-spec subclasses([class_name()]) -> [class_name()].
subclasses(Classes) ->
    Below = lists:usort(lists:flatmap(fun beamtalk_class_registry:all_subclasses/1, Classes)),
    [Name || {_, Name} <- lists:sort([{depth(C), C} || C <- Below])].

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
What the subclasses of `Class` were compiled for when it handed down `Before`: `Before` for `Class`,
and for each class below it that has subclasses. So the ones of such a class are found when it has
another superclass by then.
""".
-spec compiled_for(class_name(), heritage()) -> [{class_name(), heritage()}].
compiled_for(Class, Before) ->
    [
        {Name, Before}
     || Name <- [Class | subclasses([Class])],
        beamtalk_class_registry:direct_subclasses(Name) =/= []
    ].

-doc """
Log which subclasses have to be compiled and loaded again after a change of `Class` that is not
an install of the workspace, which does that itself. `Meta` is the metadata of the new class.

A module that brings a class which was missing above others is no change: a system loads its
modules in any order, and the build compiled the subclasses for what is loaded now. A class
without a module (`ClassBuilder`) was in no build. A class of the standard library is no change
either: it replaces what it was at the start of the VM.
""".
-spec warn_changed(class_name(), heritage() | no_subclasses, map()) -> ok.
warn_changed(_Class, no_subclasses, _Meta) ->
    ok;
warn_changed(Class, #{base := Base} = Before, Meta) ->
    case of_class(Class, Meta) of
        Before ->
            ok;
        _ when Base =:= unknown ->
            beamtalk_class_metadata:is_module_less(Class) andalso
                log_changed(Class, Before, of_class(Class, Meta)),
            ok;
        #{base := Class} ->
            ok;
        After ->
            case beamtalk_workspace_callback:installs_class(Class) of
                true ->
                    ok;
                _ ->
                    log_changed(Class, Before, After)
            end
    end.

-spec log_changed(class_name(), heritage(), heritage()) -> ok.
log_changed(Class, Before, After) ->
    _ = beamtalk_workspace_callback:superclasses_changed(compiled_for(Class, Before)),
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
