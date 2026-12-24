%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_default_method).

%%% **DDD Context:** Object System Context

-moduledoc """
Whether an instance of a class runs `Object`'s own method for a selector.

A primitive receiver's dynamic send walks its class's dispatch chain —
`Binary` → `Collection` → `Value` → `Object` — before it reaches an `Object`
method. When nothing on that
chain overrides the selector, a caller that already knows what `Object`'s
method does can answer without the walk. `beamtalk_equality:primitive_equals/2`
does this for `equals:` (BT-4416). (`isKindOf:` needs no such question: `Object` seals it.)
The walk follows the order a compiled primitive `dispatch/3` resolves a selector in: at
each class, its own methods, then the superclass.
""".

-include("beamtalk.hrl").
-include("beamtalk_class_derived_cache.hrl").

-export([is_default/2]).

-doc """
True if an instance of `Class` runs `Object>>Selector`: nothing on its
superclass chain below `Object` defines `Selector`.

The answer is memoised in `beamtalk_class_derived_cache`, and a `true` answer
additionally in the calling process's dictionary, tagged with the cache
generation read before computing it. A hot loop then costs a generation read
and a `get/1` rather than an ETS read, and any class write bumps the generation, which turns every per-process memo into
a miss. Until every class on the chain has published its method records
(early bootstrap, an unregistered class) the answer is `false`, so the caller
sends.
""".
-spec is_default(atom(), atom()) -> boolean().
is_default(Class, Selector) ->
    Gen = ?DERIVED_CACHE_GENERATION,
    MemoKey = {?MODULE, Class, Selector},
    case get(MemoKey) of
        Gen when Gen =/= undefined ->
            true;
        _ ->
            Default = beamtalk_class_derived_cache:fetch(
                {default_method, Class, Selector}, fun() ->
                    case owner(Class, Selector) of
                        unpublished -> {nocache, false};
                        Owner -> {cache, Owner =:= 'Object'}
                    end
                end
            ),
            case Default andalso Gen =/= undefined of
                true -> put(MemoKey, Gen);
                false -> ok
            end,
            Default
    end.

%% The class whose `Selector` an instance of `Class` runs, `none` if the chain defines none, or
%% `unpublished` while some class on the chain has not published its method records.
-spec owner(atom(), atom()) -> atom() | unpublished.
owner(Class, Selector) ->
    StepFun = fun(Name, _Depth) ->
        case beamtalk_class_metadata:lookup_method_record(Name, instance, Selector) of
            {ok, _} ->
                {found, Name};
            not_found ->
                case
                    {
                        beamtalk_class_metadata:lookup_instance_methods(Name),
                        beamtalk_class_metadata:lookup_superclass(Name)
                    }
                of
                    {{ok, _}, {ok, Root}} when Root =:= none; Root =:= nil -> not_found;
                    {{ok, _}, {ok, Super}} -> {next, Super};
                    _ -> {found, unpublished}
                end
        end
    end,
    %% `+ 1`: the walk starts at `Class` itself, where
    %% `beamtalk_method_resolver:published_method_info/2` uses the same budget
    %% for the same reason. Deliberately `walk_ancestors/3`, not
    %% `walk_or_warn/4`: this is a probe on the send path, and a cycle answers
    %% `unpublished` -- "no decision, do not cache" -- so every caller takes
    %% its general path (`is_default/2` answers `false`). Logging here would
    %% repeat on every send, as nothing caches the answer.
    try beamtalk_hierarchy:walk_ancestors(Class, StepFun, ?MAX_HIERARCHY_DEPTH + 1) of
        {found, Owner} -> Owner;
        not_found -> none;
        {max_depth_exceeded, _} -> unpublished
    catch
        %% Metadata table not created yet (early bootstrap).
        error:badarg -> unpublished
    end.
