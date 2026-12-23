%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_sealed_methods).

%%% **DDD Context:** Object System

-moduledoc """
The runtime half of "a sealed method cannot be overridden" (BT-6769).

The compiler reports an override in every class it compiles
(`ClassHierarchy::check_sealed_rules`, Rust). Two cases never reach it:

* A class built by a `ClassBuilder` has no source to compile:
  `check_builder/4` refuses it. It also refuses `hash` on either side, which no
  class may define, whatever its ancestors are (BT-6774).
* A class that is already loaded, whose ancestor is reloaded with a method that
  has become sealed. The reload must not fail and the running override keeps
  answering, so `warn_newly_sealed/4` only names the classes to change.

A compiled class is never refused here: its module may have been built before
the ancestor sealed the method, and a node must still be able to load it.
""".

-include("beamtalk.hrl").
-include_lib("kernel/include/logger.hrl").

-export([check_builder/4, warn_newly_sealed/4]).

-type class_name() :: atom().
-type selector() :: atom().
-type side() :: beamtalk_class_metadata:side().
-type methods() :: #{selector() => map()}.

-doc """
`ok` unless one of the builder's instance or class-side selectors is `hash`, or
is sealed in an ancestor. An ancestor that is not loaded is no error.
""".
-spec check_builder(class_name(), class_name(), [selector()], [selector()]) ->
    ok | {error, #beamtalk_error{}}.
check_builder(ClassName, SuperclassName, InstanceSelectors, ClassSelectors) ->
    Sides = [{instance, InstanceSelectors}, {class, ClassSelectors}],
    %% `hash` first, and from the selectors alone: it is refused also where no
    %% sealed `Object>>hash` is found above the class.
    case [Side || {Side, Selectors} <- Sides, lists:member(hash, Selectors)] of
        [Side | _] ->
            {error, hash_error(ClassName, Side)};
        [] ->
            Overrides = [
                {Side, Selector, Owner}
             || {Side, Selectors} <- Sides,
                Selector <- lists:sort(Selectors),
                {ok, Owner} <- [sealed_owner(SuperclassName, Side, Selector)]
            ],
            case Overrides of
                [] ->
                    ok;
                [{Side, Selector, Owner} | _] ->
                    {error, override_error(ClassName, Side, Selector, Owner)}
            end
    end.

%% The same kind as the builder's refusal of a sealed superclass.
-spec override_error(class_name(), side(), selector(), class_name()) -> #beamtalk_error{}.
override_error(ClassName, Side, Selector, Owner) ->
    Hint = io_lib:format(
        "class ~ts cannot override sealed method `~ts` from class `~ts`: "
        "use a different method name",
        [ClassName, Selector, Owner]
    ),
    refusal(Side, Hint, #{class => ClassName, selector => Selector, sealed_in => Owner}).

%% Says why, as the compiler's error does (BT-6774).
-spec hash_error(class_name(), side()) -> #beamtalk_error{}.
hash_error(ClassName, Side) ->
    Hint = io_lib:format(
        "class ~ts cannot define `hash`: `x hash` is compiled to Erlang's own "
        "`phash2`, and `Dictionary`, `Set` and `List>>unique` compare values "
        "inside the VM, so this method would never be used. Give it a name of "
        "its own, such as `cacheKey`, or store the data in one normal form",
        [ClassName]
    ),
    refusal(Side, Hint, #{class => ClassName, selector => hash}).

-spec refusal(side(), io_lib:chars(), map()) -> #beamtalk_error{}.
refusal(Side, Hint, Details) ->
    Setter =
        case Side of
            instance -> 'methods:';
            class -> 'classMethods:'
        end,
    Error = beamtalk_error:with_hint(
        beamtalk_error:new(instantiation_error, 'ClassBuilder', Setter),
        beamtalk_error:chars_to_binary(Hint)
    ),
    beamtalk_error:with_details(Error, Details).

%% The nearest class from `Start` up that declares `Selector` sealed. Reads the
%% published method records only: no call into a class process.
-spec sealed_owner(class_name(), side(), selector()) -> {ok, class_name()} | not_found.
sealed_owner(Start, Side, Selector) ->
    StepFun = fun(Class, _Depth) ->
        case beamtalk_class_metadata:lookup_method_record(Class, Side, Selector) of
            {ok, #{info := #{is_sealed := true}}} ->
                {found, Class};
            _ ->
                case beamtalk_class_metadata:lookup_superclass(Class) of
                    {ok, Super} -> {next, Super};
                    not_found -> not_found
                end
        end
    end,
    case beamtalk_hierarchy:walk_ancestors(Start, StepFun, ?MAX_HIERARCHY_DEPTH) of
        {found, Owner} -> {ok, Owner};
        _ -> not_found
    end.

-doc """
Warn when a reload of `ClassName` sealed a method that a loaded subclass
overrides. `Old` and `New` are the method maps of one `Side` before and after.
""".
-spec warn_newly_sealed(class_name(), side(), methods(), methods()) -> ok.
warn_newly_sealed(ClassName, Side, Old, New) ->
    case [Sel || {Sel, Info} <- maps:to_list(New), sealed(Info), not sealed_in(Sel, Old)] of
        [] ->
            ok;
        Sealed ->
            Subclasses = beamtalk_class_registry:all_subclasses(ClassName),
            lists:foreach(
                fun(Selector) ->
                    warn_overridden(
                        ClassName, Side, Selector, overriding(Subclasses, Side, Selector)
                    )
                end,
                lists:sort(Sealed)
            )
    end.

-spec warn_overridden(class_name(), side(), selector(), [class_name()]) -> ok.
warn_overridden(_ClassName, _Side, _Selector, []) ->
    ok;
warn_overridden(ClassName, Side, Selector, Overriding) ->
    ?LOG_WARNING(
        "Class ~p now seals ~p, but loaded subclasses ~p override it. "
        "Their methods keep running; they will not compile until renamed or removed.",
        [ClassName, Selector, Overriding],
        #{
            class => ClassName,
            selector => Selector,
            side => Side,
            overridden_in => Overriding,
            domain => [beamtalk, runtime]
        }
    ).

-spec overriding([class_name()], side(), selector()) -> [class_name()].
overriding(Subclasses, Side, Selector) ->
    lists:sort([
        Sub
     || Sub <- Subclasses,
        beamtalk_class_metadata:lookup_method_record(Sub, Side, Selector) =/= not_found,
        not stdlib_class(Sub)
    ]).

%% Stdlib classes may override sealed methods (`stdlib_mode` in the compiler), and
%% at boot a compiled class replaces a bootstrap stub that sealed nothing. A
%% subclass that is still a stub then (`Metaclass`, when `Class` loads) is a
%% stdlib class too, though its module is not named like one.
-spec stdlib_class(class_name()) -> boolean().
stdlib_class(Class) ->
    case beamtalk_class_metadata:lookup_module(Class) of
        {ok, Module} when is_atom(Module) ->
            beamtalk_module_name:is_stdlib_module(Module) orelse
                beamtalk_class_registry:is_bootstrap_stub_module(Module);
        _ ->
            false
    end.

-spec sealed_in(selector(), methods()) -> boolean().
sealed_in(Selector, Methods) ->
    sealed(maps:get(Selector, Methods, #{})).

-spec sealed(term()) -> boolean().
sealed(#{is_sealed := true}) -> true;
sealed(_) -> false.
