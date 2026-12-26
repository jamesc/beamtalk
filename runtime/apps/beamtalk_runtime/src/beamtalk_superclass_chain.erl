%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_superclass_chain).

%%% **DDD Context:** Object System Context

-moduledoc """
One `persistent_term` per class that names its superclasses (BT-7097).

A `match:` with several class arms decides the value's class once, from its class tag, and then knows
which arm it takes, provided that the class still has the superclasses it had for the compiler. The
compiled code asks for that here: it reads the key of the class (`key/1`) in line and compares the
value with the chain the compiler saw (`encode/1`, spelled there by `superclass_chain_atom`; both are
pinned to `superclass_chain_conformance.json`). A chain that differs, or is not known, sends the value
through the arms one by one, each of which asks the class table.

**A chain that is set is the chain of the rows.** Only `beamtalk_class_registrar` writes rows, through
`beamtalk_class_metadata`, which clears the chain of a class and of every class below it before a row
changes or goes, and sets them after (`set/1`). While a superclass is not loaded the chain is not set.
So a registrar that is killed in between leaves classes that are matched a little slower, until the
next one starts (`sync/1`).

**Cost of a write.** The value is an atom, so replacing or erasing one makes no process look for the
old term. All classes with the same superclass share one atom. A class that is loaded again under the same
superclass writes nothing.
""".

-include("beamtalk.hrl").

-export([
    key/1, encode/1, of_class/1, has_all_superclasses/1, note_publish/2, set/1, clear/1, sync/1
]).

%% Between two names. A class whose name holds it, or an atom that would be too long, has no chain.
-define(SEPARATOR, <<"<">>).
-define(MAX_ATOM_CHARS, 255).

-type chain() :: atom().

-doc "The `persistent_term` key of the chain of `Name`.".
-spec key(atom()) -> {?MODULE, atom()}.
key(Name) ->
    {?MODULE, Name}.

-doc "The atom for the superclasses `Names`, nearest first; `undefined` when they have none.".
-spec encode([atom()]) -> chain() | undefined.
encode(Names) ->
    Binaries = [atom_to_binary(N, utf8) || N <- Names],
    Chain = iolist_to_binary(lists:join(?SEPARATOR, Binaries)),
    case
        lists:all(fun(B) -> binary:match(B, ?SEPARATOR) =:= nomatch end, Binaries) andalso
            length(unicode:characters_to_list(Chain)) =< ?MAX_ATOM_CHARS
    of
        true -> binary_to_atom(Chain, utf8);
        false -> undefined
    end.

-doc "The chain that is set for `Name`, or `undefined`.".
-spec of_class(atom()) -> chain() | undefined.
of_class(Name) ->
    persistent_term:get(key(Name), undefined).

-doc "Whether `Name` and every class above it are loaded.".
-spec has_all_superclasses(atom()) -> boolean().
has_all_superclasses(Name) ->
    superclasses_of(Name) =/= unknown.

-doc "`Name` is about to be published with the superclass `Superclass`.".
-spec note_publish(atom(), atom()) -> ok.
note_publish(Name, Superclass) ->
    case of_class(Name) of
        undefined ->
            %% Nothing below it has a chain either. A fact about it can be there already.
            Next =
                case superclasses(Superclass) of
                    {ok, Above} -> encode(Above);
                    unknown -> undefined
                end,
            beamtalk_class_assumptions:chain_changes(Name, Next);
        Chain ->
            case superclasses(Superclass) of
                {ok, Names} ->
                    case encode(Names) of
                        Chain -> ok;
                        _ -> clear(Name)
                    end;
                unknown ->
                    clear(Name)
            end
    end.

-doc "Set the chains of `Name` and of the classes below it, whose rows and subclass edges are there.".
-spec set(atom()) -> ok.
set(Name) ->
    case of_class(Name) =:= undefined andalso superclasses_of(Name) of
        {ok, Names} -> set_below(Name, Names);
        %% A class without one of its superclasses is not what anybody was compiled against.
        unknown -> beamtalk_class_assumptions:chain_changes(Name, undefined);
        false -> ok
    end.

-spec set_below(atom(), [atom()]) -> ok.
set_below(Name, Superclasses) ->
    case encode(Superclasses) of
        undefined ->
            beamtalk_class_assumptions:chain_changes(Name, undefined);
        Chain ->
            ok = beamtalk_class_assumptions:chain_changes(Name, Chain),
            ok = persistent_term:put(key(Name), Chain),
            lists:foreach(
                fun(Sub) ->
                    %% An edge can be left from a write that was cut short.
                    case beamtalk_class_metadata:lookup_superclass(Sub) of
                        {ok, Name} -> set_below(Sub, [Name | Superclasses]);
                        _ -> ok
                    end
                end,
                beamtalk_class_metadata:match_subclasses(Name)
            )
    end.

-doc "Clear the chains of `Name` and of every class below it.".
-spec clear(atom()) -> ok.
clear(Name) ->
    clear_below([Name], #{}).

-spec clear_below([atom()], #{atom() => true}) -> ok.
clear_below([], _Seen) ->
    ok;
clear_below([Name | Rest], Seen) when is_map_key(Name, Seen) ->
    clear_below(Rest, Seen);
clear_below([Name | Rest], Seen) ->
    ok = beamtalk_class_assumptions:chain_changes(Name, undefined),
    _ = persistent_term:erase(key(Name)),
    clear_below(beamtalk_class_metadata:match_subclasses(Name) ++ Rest, Seen#{Name => true}).

-doc """
Make the chains agree with the rows of the classes `Names`, whose subclass edges are there. It reads
every `persistent_term` of the node, so it is for the start of the registrar and a new class table,
not for a class.
""".
-spec sync([atom()]) -> ok.
sync(Names) ->
    Wanted = maps:from_list([
        {Name, Chain}
     || Name <- Names,
        {ok, Superclasses} <- [superclasses_of(Name)],
        Chain <- [encode(Superclasses)],
        Chain =/= undefined
    ]),
    lists:foreach(
        fun(Name) ->
            ok = beamtalk_class_assumptions:chain_changes(Name, undefined),
            persistent_term:erase(key(Name))
        end,
        [Name || {{?MODULE, Name}, _} <- persistent_term:get(), not is_map_key(Name, Wanted)]
    ),
    maps:foreach(
        fun(Name, Chain) ->
            ok = beamtalk_class_assumptions:chain_changes(Name, Chain),
            persistent_term:put(key(Name), Chain)
        end,
        Wanted
    ).

-spec superclasses_of(atom()) -> {ok, [atom()]} | unknown.
superclasses_of(Name) ->
    case beamtalk_class_metadata:lookup_superclass(Name) of
        {ok, Superclass} -> superclasses(Superclass);
        not_found -> unknown
    end.

%% `Superclass` and the classes above it; `unknown` when one of them has no row.
-spec superclasses(atom()) -> {ok, [atom()]} | unknown.
superclasses(none) ->
    {ok, []};
superclasses(Superclass) ->
    Step = fun({Class, Above}, _Depth) ->
        case beamtalk_class_metadata:lookup_superclass(Class) of
            {ok, none} -> {found, lists:reverse([Class | Above])};
            {ok, Super} -> {next, {Super, [Class | Above]}};
            not_found -> not_found
        end
    end,
    %% Without a warning for a cycle: `beamtalk_class_outside_object:note_publish/2` walks the same
    %% classes just before and gives it.
    case beamtalk_hierarchy:walk_ancestors({Superclass, []}, Step, ?MAX_HIERARCHY_DEPTH) of
        {found, Names} -> {ok, Names};
        _ -> unknown
    end.
