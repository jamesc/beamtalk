%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_object_class_read).

%%% **DDD Context:** Runtime Context

-moduledoc """
Reflection readers for a class, by its name, split out of `beamtalk_object_class` (BT-5047).

They read the class's row (`beamtalk_class_metadata`) and send no message, so they are safe
anywhere. The `*_safe` readers raise `class_not_found` when there is no class of that name; the
`named_*` readers and `lookup_named_*` answer an empty value, or `not_found`.
""".

-include("beamtalk.hrl").
-include_lib("kernel/include/logger.hrl").
-export([
    class_doc_safe/1,
    compiled_method_map/7,
    compiled_method_safe/3,
    field_defaults_safe/1,
    instance_methods_safe/1,
    instance_variables_safe/1,
    local_class_method_selectors_safe/1,
    module_safe/1,
    named_selectors/2,
    lookup_named_selectors/2,
    named_module/1,
    named_instance_variables/1,
    named_class_doc/1,
    named_superclass/1,
    lookup_named_superclass/1,
    local_instance_method_infos_safe/1,
    published_compiled_method/3,
    read_or_moved/2,
    read_published/2,
    superclass_safe/1
]).

-type class_name() :: beamtalk_object_class:class_name().

-doc "The superclass, or `none`.".
-spec superclass_safe(class_name()) -> class_name() | none.
superclass_safe(Class) ->
    read_published(
        Class,
        fun beamtalk_class_metadata:lookup_superclass/1
    ).

-doc "The selectors of the class's own instance methods.".
-spec instance_methods_safe(class_name()) -> [beamtalk_object_class:selector()].
instance_methods_safe(Class) ->
    read_published(
        Class,
        fun beamtalk_class_metadata:lookup_instance_methods/1
    ).

-doc """
The class's module; `undefined` for a class that has none (a ClassBuilder class), which the row
stores as an unset module.
""".
-spec module_safe(class_name()) -> atom().
module_safe(Class) ->
    read_published(
        Class,
        fun(ClassName) ->
            case beamtalk_class_metadata:lookup_module(ClassName) of
                {ok, Module} ->
                    {ok, Module};
                not_found ->
                    case row_published(ClassName) of
                        true -> {ok, undefined};
                        false -> not_found
                    end
            end
        end
    ).

-doc "The instance variables that the class itself declares.".
-spec instance_variables_safe(class_name()) -> [atom()].
instance_variables_safe(Class) ->
    read_published(
        Class,
        fun beamtalk_class_metadata:lookup_instance_variables/1
    ).

-doc "The selectors of the class's own class-side methods.".
-spec local_class_method_selectors_safe(class_name()) -> [beamtalk_object_class:selector()].
local_class_method_selectors_safe(Class) ->
    read_published(Class, fun lookup_class_selectors/1).

-spec lookup_class_selectors(class_name()) ->
    {ok, [beamtalk_object_class:selector()]} | not_found.
lookup_class_selectors(ClassName) ->
    case beamtalk_class_metadata:lookup_methods(ClassName) of
        {ok, _Module, Selectors} -> {ok, Selectors};
        not_found -> not_found
    end.

-doc """
The own instance (`instance_selectors`) or class-side (`class_selectors`) selectors of
the class named `ClassName`, from its row. `[]` when the row is missing or does not hold the fact. The
reader behind `classMethods/1`, `classLocalMethods/1` and `classIncludesSelector/2`
(BT-6432), which check the name first.
""".
-spec named_selectors(instance_selectors | class_selectors, class_name()) ->
    [beamtalk_object_class:selector()].
named_selectors(Kind, ClassName) ->
    case lookup_named_selectors(Kind, ClassName) of
        {ok, Selectors} -> Selectors;
        not_found -> []
    end.

-doc """
`named_selectors/2` that tells a missing row (`not_found`) from a row with no selectors
(`{ok, []}`), for a caller that must not answer empty for a class whose row exists (BT-6468).
""".
-spec lookup_named_selectors(
    instance_selectors | class_selectors, class_name()
) -> {ok, [beamtalk_object_class:selector()]} | not_found.
lookup_named_selectors(instance_selectors, ClassName) ->
    named_row(ClassName, fun beamtalk_class_metadata:lookup_instance_methods/1);
lookup_named_selectors(class_selectors, ClassName) ->
    named_row(ClassName, fun lookup_class_selectors/1).

%% BT-6484: every read by name goes through here. A class exists for a reader once it
%% has a row (`beamtalk_class_metadata:is_published/1`), as for
%% `beamtalk_class_registry:class_exists/1`.
-spec named_row(class_name(), fun((atom()) -> {ok, T} | not_found)) ->
    {ok, T} | not_found.
named_row(ClassName, Lookup) ->
    case beamtalk_class_metadata:is_published(ClassName) of
        true -> Lookup(ClassName);
        false -> not_found
    end.

%% `named_row/2`'s value, or `Default` for a missing row.
-spec named_row(class_name(), fun((atom()) -> {ok, T} | not_found), T) -> T.
named_row(ClassName, Lookup, Default) ->
    case named_row(ClassName, Lookup) of
        {ok, Value} -> Value;
        not_found -> Default
    end.

-doc """
The module of the class named `ClassName`, from its row (BT-6468). `undefined` for a class with no module (a
ClassBuilder class) and for a name with no row.
""".
-spec named_module(class_name()) -> atom().
named_module(ClassName) ->
    named_row(ClassName, fun beamtalk_class_metadata:lookup_module/1, undefined).

-doc """
The own declared instance variables of the class named `ClassName`, from its row
(BT-6479); `[]` for a name with no row.
""".
-spec named_instance_variables(class_name()) -> [atom()].
named_instance_variables(ClassName) ->
    named_row(ClassName, fun beamtalk_class_metadata:lookup_instance_variables/1, []).

-doc """
The doc of the class named `ClassName`, from its row (BT-6479); `none` (unset) for a name with no row.
""".
-spec named_class_doc(class_name()) -> term().
named_class_doc(ClassName) ->
    named_row(ClassName, fun beamtalk_class_metadata:lookup_class_doc/1, none).

-doc """
The superclass of the class named `ClassName`, from its row (BT-6468).
`none` for a root class and for a name with no row.
""".
-spec named_superclass(class_name()) ->
    class_name() | none.
named_superclass(ClassName) ->
    named_row(ClassName, fun beamtalk_class_metadata:lookup_superclass/1, none).

-doc """
`named_superclass/1` that tells a missing row (`not_found`) from a root class (`{ok, none}`).
Every row has a superclass (`none` for a root), so this is also the row-presence check of a
read through a class object (`beamtalk_behaviour_intrinsics`, BT-6519).
""".
-spec lookup_named_superclass(class_name()) ->
    {ok, class_name() | none} | not_found.
lookup_named_superclass(ClassName) ->
    named_row(ClassName, fun beamtalk_class_metadata:lookup_superclass/1).

-doc "The class's own instance methods as `selector => MethodInfo`.".
-spec local_instance_method_infos_safe(class_name()) ->
    #{beamtalk_object_class:selector() => map()}.
local_instance_method_infos_safe(Class) ->
    read_published(
        Class,
        fun(ClassName) ->
            case row_published(ClassName) of
                true ->
                    {ok,
                        maps:map(
                            fun(_Sel, #{info := Info}) -> Info end,
                            beamtalk_class_metadata:lookup_method_records(ClassName, instance)
                        )};
                false ->
                    not_found
            end
        end
    ).

-doc """
The `CompiledMethod` map of `Selector` among the class's own instance methods
(`Side = instance`) or, for `Side = class`, among its class-side methods and then the superclass
chain's. `nil` when not found.
""".
-spec compiled_method_safe(class_name(), instance | class, beamtalk_object_class:selector()) ->
    map() | 'nil'.
compiled_method_safe(ClassName, Side, Selector) ->
    case beamtalk_class_metadata:is_published(ClassName) of
        true -> published_compiled_method(ClassName, Side, Selector);
        false -> class_not_found(ClassName)
    end.

-doc "The class doc (BT-4262).".
-spec class_doc_safe(class_name()) -> term().
class_doc_safe(Class) ->
    read_published(Class, fun beamtalk_class_metadata:lookup_class_doc/1).

-doc "The class's own field defaults, as `field => default expression`.".
-spec field_defaults_safe(class_name()) -> map().
field_defaults_safe(Class) ->
    read_published(
        Class,
        fun(ClassName) ->
            case row_published(ClassName) of
                true -> {ok, beamtalk_class_metadata:lookup_field_defaults(ClassName)};
                false -> not_found
            end
        end
    ).

-doc """
The one read behind the `*_safe` readers: `Lookup(ClassName)` on the class's row, or
`class_not_found` when there is none.
""".
-spec read_published(class_name(), fun((class_name()) -> {ok, Value} | not_found)) -> Value when
    Value :: term().
read_published(ClassName, Lookup) ->
    case named_row(ClassName, Lookup) of
        {ok, Value} -> Value;
        not_found -> class_not_found(ClassName)
    end.

-doc """
`Read(ClassName)`, for a walk that found the class `ClassName` just before and must not fail
when its row goes in between. `{moved, Name}`: the row went, and the class is under `Name` now
(a rename that finished meanwhile, or the same name when it holds a class again), so the walk
goes on there. `gone`: no class holds the name, nor one it was renamed to.

Only the `class_not_found` that a read of `ClassName` itself raises is answered this way.
""".
-spec read_or_moved(
    class_name(), fun((class_name()) -> T)
) -> {ok, T} | {moved, class_name()} | gone.
read_or_moved(ClassName, Read) ->
    try
        {ok, Read(ClassName)}
    catch
        error:#{error := #beamtalk_error{kind = class_not_found, class = ClassName}} ->
            case beamtalk_class_registry:current_name(ClassName) of
                {ok, Now} -> {moved, Now};
                not_found -> gone
            end
    end.

-spec class_not_found(class_name()) -> no_return().
class_not_found(ClassName) ->
    beamtalk_error:raise(beamtalk_error:new(class_not_found, ClassName)).

%% Has `ClassName` published its reflection row? The one rule behind every reader
%% that needs a row to exist before it trusts an empty answer (a class with no
%% fields or defaults is indistinguishable from an unpublished one otherwise).
-spec row_published(class_name()) -> boolean().
row_published(ClassName) ->
    case beamtalk_class_metadata:lookup_instance_methods(ClassName) of
        {ok, _} -> true;
        not_found -> false
    end.

-spec published_compiled_method(
    class_name(), instance | class, beamtalk_object_class:selector()
) ->
    map() | 'nil'.
published_compiled_method(ClassName, instance, Selector) ->
    local_compiled_method(ClassName, instance, Selector);
published_compiled_method(ClassName, class, Selector) ->
    StepFun = fun(Name, _Depth) ->
        case local_compiled_method(Name, class, Selector) of
            nil ->
                case beamtalk_class_metadata:lookup_superclass(Name) of
                    {ok, none} -> not_found;
                    {ok, Super} -> {next, Super};
                    not_found -> not_found
                end;
            Method ->
                {found, Method}
        end
    end,
    Ctx = #{start => ClassName, selector => Selector},
    case beamtalk_hierarchy:walk_or_warn(ClassName, StepFun, published_compiled_method, Ctx) of
        {found, Method} -> Method;
        not_found -> nil;
        {cycle, _} -> nil
    end.

%% `ClassName`'s own `CompiledMethod` for `Selector` (no chain walk), or `nil`.
-spec local_compiled_method(
    class_name(), instance | class, beamtalk_object_class:selector()
) ->
    map() | 'nil'.
local_compiled_method(ClassName, Side, Selector) ->
    case beamtalk_class_metadata:lookup_method_record(ClassName, Side, Selector) of
        {ok, #{info := Info, source := Source, signature := Sig, doc := Doc}} ->
            compiled_method_map(ClassName, Side, Selector, Info, Source, Sig, Doc);
        not_found ->
            nil
    end.

%% The one constructor for a `CompiledMethod` map, shared by the
%% `{method, _}` / `{class_method, _}` handlers and the ETS read path.
-spec compiled_method_map(
    class_name(),
    instance | class,
    beamtalk_object_class:selector(),
    map(),
    binary(),
    term(),
    term()
) -> map().
compiled_method_map(ClassName, Side, Selector, Info, Source, Sig, Doc) ->
    #{
        ?BT_CLASS_TAG_KEY => 'CompiledMethod',
        '__selector__' => Selector,
        '__source__' => Source,
        '__signature__' => Sig,
        '__method_info__' => Info,
        '__doc__' => Doc,
        %% ADR 0127 §12: `CompiledMethod origin` is looked up lazily from these
        %% two keys by `beamtalk_compiled_method_ops` when reflection asks for
        %% it. It is never computed here: this constructor also serves method
        %% resolution, and an xref read per resolution cost ~20 us (BT-4071).
        '__defining_class__' => ClassName,
        '__side__' => Side
    }.
