%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_value_shape).

%%% **DDD Context:** Hot Reload Context

-moduledoc """
The current shape of a `Value` instance that was built before a hot reload
changed its class's fields (BT-6773).

An actor's state is migrated when its class is reloaded. A `Value` is a plain
map with no process: it can sit in an actor's state, an ETS table, a message or
a file, and nothing can find and migrate them all. So an old instance keeps the
fields it was built with, and is read as a migrated actor would be:

- a declared field that the instance lacks answers its **current default**, the
  expression `new` evaluates;
- without a default it answers `nil`, or, on a `typed` class whose field type
  does not admit `nil`, raises `shape_migration_failed`, the error an actor's
  migration fails with (`beamtalk_shape_migration`);
- a field the instance still holds but the class no longer declares is not read;
  the instance and its completed copy keep it.

The default is evaluated at each access and never written back: a `Value` is
immutable, and other holders have their own copy.

**Cost.** Nothing here runs for an instance that holds the field. Generated
code calls `missing_field/2` and `complete/2` only when its map match fails
(`value_type_codegen/slot_reads.rs`), and `pattern_key/2` and `current/1` when a
map pattern's does (`patterns/old_values.rs`); `view/1` serves reflection and printing.

The declared fields come from each level's `__beamtalk_meta/0`, so they always
belong to the code that is loaded; a ClassBuilder class has no module and
answers from its class row. Finding a default sends no message, so a class
process or an actor in the middle of a reload can use this module. The default
expression itself is user code and may do anything: `new/0` evaluates every
default of its level, also when one field is asked for, and also for printing.
""".

-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include_lib("beamtalk_runtime/include/beamtalk_sentinel_tags.hrl").

-export([
    missing_field/2,
    complete/2,
    current/1,
    pattern_key/2,
    require_dictionary/1,
    view/1,
    current_fields/1,
    raise_unset/2
]).

-export_type([view/0]).

-doc """
An instance in its class's current shape: `fields` holds every declared field
that has a value, `unset` the declared fields that have none (a required field
without a default, or one whose default expression raises).
""".
-type view() :: #{fields := #{atom() => term()}, unset := [atom()]}.

%% One class of the hierarchy, most derived first.
-type level() :: #{
    class := atom(),
    module := module() | none,
    fields := [atom()],
    required := [atom()]
}.

-type lookup() :: {value, term()} | unset | {raised, error | exit | throw, term(), list()}.

%%====================================================================
%% Called from generated code
%%====================================================================

-doc """
The value of `Field`, which `Self` does not hold. The slow arm of a slot getter.
""".
-spec missing_field(atom(), term()) -> term().
missing_field(Field, Self) when is_map(Self) ->
    {Class, Levels} = hierarchy_of(Field, Self),
    case lookup_defaults([Field], Class, Levels) of
        #{Field := {value, Value}} -> Value;
        #{Field := Failure} -> raise_failure(Failure, Field, Class);
        #{} -> raise_undeclared(Field, Class)
    end;
missing_field(_Field, NotAMap) ->
    erlang:error({badmap, NotAMap}).

-doc """
`Self` with the fields of its class's current shape added. The slow arm of a method head that reads
`Required`: the answer holds every one of them, or this raises, so the method
can be called again with it.
""".
-spec complete(term(), [atom(), ...]) -> map().
complete(Self, [First | _] = Required) when is_map(Self) ->
    {Class, Levels} = hierarchy_of(First, Self),
    {Held, Found} = reconcile(Self, Class, Levels),
    lists:foreach(
        fun(Field) ->
            case Found of
                _ when is_map_key(Field, Held) -> ok;
                #{Field := {value, _}} -> ok;
                #{Field := Failure} -> raise_failure(Failure, Field, Class);
                #{} -> raise_undeclared(Field, Class)
            end
        end,
        Required
    ),
    with_values(Self, Found);
complete(NotAMap, _Required) ->
    erlang:error({badmap, NotAMap}).

-doc """
`Subject` with the fields of its class's current shape added, for a `match:` with
map patterns. Never raises: a field that has no value stays absent, so a pattern
naming it does not match.
""".
-spec current(map()) -> map().
current(Subject) ->
    case view(Subject) of
        current -> Subject;
        #{fields := Fields} -> maps:merge(Subject, Fields)
    end.

-doc """
The value of `Key`, which the right-hand side of a destructure does not hold.
Only a declared field of a `Value` has one; anything else raises what
`erlang:map_get/2` does. An `Array`, `Set` or `Bag` is no map here: its keys are
the runtime's own (BT-7403).
""".
-spec pattern_key(term(), term()) -> term().
pattern_key(Key, Subject) when is_map(Subject) ->
    case
        beamtalk_tagged_map:is_tagged(Subject) andalso
            beamtalk_tagged_map:is_builtin_collection(Subject)
    of
        true -> erlang:error({badmap, Subject});
        false -> declared_key(Key, Subject)
    end;
pattern_key(_Key, NotAMap) ->
    erlang:error({badmap, NotAMap}).

-spec declared_key(term(), map()) -> term().
declared_key(Key, Subject) ->
    case view(Subject) of
        #{fields := #{Key := Value}} ->
            Value;
        #{unset := Unset} ->
            case lists:member(Key, Unset) of
                true -> missing_field(Key, Subject);
                false -> erlang:error({badkey, Key})
            end;
        current ->
            erlang:error({badkey, Key})
    end.

-doc """
The check of `#{} := Subject`: `ok` for a `Dictionary`, else the error of a
destructure whose right-hand side is no map.
""".
-spec require_dictionary(term()) -> ok.
require_dictionary(Subject) ->
    case is_map(Subject) andalso not beamtalk_tagged_map:is_tagged(Subject) of
        true -> ok;
        false -> erlang:error({badmap, Subject})
    end.

%%====================================================================
%% Reflection and printing
%%====================================================================

-doc """
`State`'s fields in its class's current shape, or `current` when they already
have it, or when `State` is not an instance of a `Value` class with known
fields: an actor's state, an untagged map, a builtin collection, a class that is
not loaded.
""".
-spec view(map()) -> current | view().
view(State) ->
    case stale_levels(State) of
        current -> current;
        {Class, Levels} -> view(State, Class, Levels)
    end.

-doc """
The names of the fields that `State`'s class declares now, sorted, or `current`
as `view/1`. Evaluates no default.
""".
-spec current_fields(map()) -> current | [atom()].
current_fields(State) ->
    case stale_levels(State) of
        current -> current;
        {_Class, Levels} -> declared(Levels)
    end.

%% The class and levels of a `Value` whose fields are not the declared ones.
-spec stale_levels(map()) -> current | {atom(), [level()]}.
stale_levels(#{?BT_CLASS_MOD_KEY := _}) ->
    %% An actor's state is migrated. It may lack an unassigned `late` field.
    current;
stale_levels(State) ->
    case beamtalk_tagged_map:class_of(State) of
        undefined ->
            current;
        Class ->
            Keys = beamtalk_tagged_map:user_field_keys(State),
            %% The memoised set, so a current instance costs no hierarchy walk.
            case is_permutation(Keys, beamtalk_class_instantiation:declared_fields(Class, State)) of
                true -> current;
                false -> stale_levels(Class, Keys)
            end
    end.

%% `Keys` has no duplicates.
-spec is_permutation([term()], [term()]) -> boolean().
is_permutation(Keys, Declared) ->
    length(Keys) =:= length(Declared) andalso
        lists:all(fun(Key) -> lists:member(Key, Declared) end, Keys).

%% The class may not be a `Value`, and a subclass may redeclare a field, so the
%% levels decide.
-spec stale_levels(atom(), [term()]) -> current | {atom(), [level()]}.
stale_levels(Class, Keys) ->
    case value_levels(Class) of
        [] ->
            current;
        Levels ->
            case lists:sort(Keys) =:= declared(Levels) of
                true -> current;
                false -> {Class, Levels}
            end
    end.

-spec view(map(), atom(), [level()]) -> view().
view(State, Class, Levels) ->
    {Held, Found} = reconcile(State, Class, Levels),
    #{
        fields => with_values(Held, Found),
        unset => lists:sort([F || F := Failure <- Found, not is_value(Failure)])
    }.

-doc """
Raise the error for a read of `Field`, which has no value in `State`'s current
shape (`view/1`'s `unset`).
""".
-spec raise_unset(atom(), map()) -> no_return().
raise_unset(Field, State) ->
    missing_field(Field, maps:remove(Field, State)).

%%====================================================================
%% Shape
%%====================================================================

%% The declared fields the instance holds, and what the others answer.
-spec reconcile(map(), atom(), [level()]) -> {map(), #{atom() => lookup()}}.
reconcile(Self, Class, Levels) ->
    Held = maps:with(declared(Levels), Self),
    Missing = [F || F <- declared(Levels), not is_map_key(F, Held)],
    {Held, lookup_defaults(Missing, Class, Levels)}.

-spec with_values(map(), #{atom() => lookup()}) -> map().
with_values(Held, Found) ->
    maps:merge(Held, #{F => V || F := {value, V} <- Found}).

-spec is_value(lookup()) -> boolean().
is_value({value, _}) -> true;
is_value(_) -> false.

-spec declared([level()]) -> [atom()].
declared(Levels) ->
    lists:usort(lists:append([Fields || #{fields := Fields} <- Levels])).

%% What each of `Fields` answers on an instance that lacks it. A field no level
%% declares is absent from the result.
-spec lookup_defaults([atom()], atom(), [level()]) -> #{atom() => lookup()}.
lookup_defaults(Fields, Class, Levels) ->
    IsTyped = is_typed(Class),
    {Found, _} = lists:foldl(
        fun(#{fields := Own} = Level, {Acc, Left}) ->
            case [F || F <- Left, lists:member(F, Own)] of
                [] -> {Acc, Left};
                Here -> {maps:merge(Acc, level_defaults(Here, Level, IsTyped)), Left -- Here}
            end
        end,
        {#{}, Fields},
        Levels
    ),
    Found.

-spec level_defaults([atom()], level(), boolean()) -> #{atom() => lookup()}.
level_defaults(Fields, #{required := Required} = Level, IsTyped) ->
    {Unset, Rest} = lists:partition(
        fun(F) -> IsTyped andalso lists:member(F, Required) end, Fields
    ),
    Found =
        case Rest of
            [] ->
                #{};
            _ ->
                try own_defaults(Level) of
                    Defaults -> #{F => {value, maps:get(F, Defaults, nil)} || F <- Rest}
                catch
                    Kind:Reason:Stack -> #{F => {raised, Kind, Reason, Stack} || F <- Rest}
                end
        end,
    maps:merge(Found, #{F => unset || F <- Unset}).

%% `Value class new` is sealed, so `new/0` always builds the declared defaults.
-spec own_defaults(level()) -> map().
own_defaults(#{module := none, class := Class}) ->
    beamtalk_class_metadata:lookup_field_defaults(Class);
own_defaults(#{module := Module}) ->
    beamtalk_class_instantiation:default_instance(Module).

%%====================================================================
%% The class hierarchy
%%====================================================================

-spec hierarchy_of(atom(), map()) -> {atom(), [level(), ...]}.
hierarchy_of(Field, Self) ->
    case beamtalk_tagged_map:class_of(Self) of
        undefined ->
            erlang:error({badkey, Field});
        Class ->
            case levels(Class) of
                [] -> raise_not_loaded(Field, Class);
                Levels -> {Class, Levels}
            end
    end.

%% The levels of a `Value` class that declares fields, else `[]`.
-spec value_levels(atom()) -> [level()].
value_levels(Class) ->
    Levels = levels(Class),
    IsValue = lists:any(fun(#{class := Name}) -> Name =:= 'Value' end, Levels),
    case IsValue andalso declared(Levels) =/= [] of
        true -> Levels;
        false -> []
    end.

-spec levels(atom()) -> [level()].
levels(Class) ->
    Step = fun({Name, Acc}, _Depth) ->
        case level(Name) of
            not_found -> {found, Acc};
            {Level, none} -> {found, [Level | Acc]};
            {Level, Super} -> {next, {Super, [Level | Acc]}}
        end
    end,
    case beamtalk_hierarchy:walk_or_warn({Class, []}, Step, "beamtalk_value_shape", #{}) of
        {found, Levels} -> lists:reverse(Levels);
        {cycle, {_Name, Levels}} -> lists:reverse(Levels)
    end.

-spec level(atom()) -> {level(), Superclass :: atom()} | not_found.
level(Name) ->
    case beamtalk_class_metadata:lookup_module(Name) of
        {ok, Module} ->
            Super =
                case beamtalk_class_metadata:lookup_superclass(Name) of
                    {ok, S} -> S;
                    not_found -> none
                end,
            {level(Name, Module), Super};
        not_found ->
            not_found
    end.

-spec level(atom(), module()) -> level().
level(Name, Module) ->
    case beamtalk_class_metadata:read_meta(Module) of
        {ok, Meta} ->
            #{
                class => Name,
                module => Module,
                fields => maps:get(fields, Meta, []),
                required => maps:get(required_fields, Meta, [])
            };
        not_available ->
            Fields =
                case beamtalk_class_metadata:lookup_instance_variables(Name) of
                    {ok, Own} -> Own;
                    not_found -> []
                end,
            #{class => Name, module => none, fields => Fields, required => []}
    end.

%% As `beamtalk_shape_migration`'s reconcile: the instance's own class decides.
-spec is_typed(atom()) -> boolean().
is_typed(Class) ->
    maybe
        {ok, Module} ?= beamtalk_class_metadata:lookup_module(Class),
        {ok, Meta} ?= beamtalk_class_metadata:read_meta(Module),
        maps:get(is_typed, Meta, false)
    else
        _ -> false
    end.

%%====================================================================
%% Errors
%%====================================================================

-spec raise_failure(unset | {raised, error | exit | throw, term(), list()}, atom(), atom()) ->
    no_return().
raise_failure({raised, Kind, Reason, Stack}, _Field, _Class) ->
    erlang:raise(Kind, Reason, Stack);
raise_failure(unset, Field, Class) ->
    raise(
        shape_migration_failed,
        Class,
        Field,
        "field '~ts' of ~ts has no value: a hot reload added it after this instance was built, "
        "it has no default, and its type does not allow nil. Give the field a default, or build "
        "the instance again.",
        [Field, Class]
    ).

%% Reached by code of an older version of the class that is still running and
%% reads a field the loaded version removed.
-spec raise_undeclared(atom(), atom()) -> no_return().
raise_undeclared(Field, Class) ->
    raise(
        shape_migration_failed,
        Class,
        Field,
        "~ts no longer declares the field '~ts': a hot reload removed it, and this instance was "
        "built without it.",
        [Class, Field]
    ).

-spec raise_not_loaded(atom(), atom()) -> no_return().
raise_not_loaded(Field, Class) ->
    raise(
        class_not_found,
        Class,
        Field,
        "field '~ts' is missing from this instance, and the class ~ts is not loaded to supply "
        "its default.",
        [Field, Class]
    ).

-spec raise(atom(), atom(), atom(), io:format(), [term()]) -> no_return().
raise(Kind, Class, Field, Format, Args) ->
    Hint = beamtalk_error:chars_to_binary(io_lib:format(Format, Args)),
    beamtalk_error:raise(beamtalk_error:with_hint(beamtalk_error:new(Kind, Class, Field), Hint)).
