%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_inlined_method).

%%% **DDD Context:** Object System Context

-moduledoc """
Whether a stdlib method that compiled code stands in for has been replaced.

Some lowerings answer a stdlib send without sending it. `(a to: b) do: [...]`
with a writing block compiles to a counted loop (BT-6689): no `Integer>>to:`, no
`Interval`, no `Interval>>do:`. Such a call site must still run a method that is
hot-loaded over one of those later. Each lowering therefore names a *family*,
and `?WATCHED` lists the methods the family stands in for. A compiled call site
reads the family's flag (`flag_key/1`) on every execution and takes the ordinary
sends once it is `true`.

The baseline is the source text each watched method had when its class was first
published on this node, which is the stdlib the call sites were compiled
against. A class published again with other source, without a method it had, or
with a method it did not have raises the flag. Loading identical source again
does not. The flag is raised before the new method can be seen and is never
lowered, so `false` proves that no watched method has changed.

This is the counterpart of `beamtalk_default_method`, which watches for a class
*below* `Object` that defines its own version of an `Object` method.
""".

-export([is_replaced/1, flag_key/1, note_publish/2]).

-type side() :: instance | class.
-type family() :: atom().

%% `{Family, Class, Side, Selector}`: the methods each family stands in for. A
%% method the class does not define itself is watched too: defining it would
%% shadow the inherited one (`Integer>>runToBy:step:do:`, `Interval class>>new:`).
-define(WATCHED, [
    {interval_do, 'Integer', instance, 'to:'},
    {interval_do, 'Integer', instance, 'to:by:'},
    {interval_do, 'Integer', instance, 'runToBy:step:do:'},
    {interval_do, 'Number', instance, 'runToBy:step:do:'},
    {interval_do, 'Interval', instance, 'do:'},
    {interval_do, 'Interval', class, 'new:'},
    %% The native walk of an Interval that already exists
    %% (`beamtalk_collection:to_list/1`): only what iterates it.
    {interval_walk, 'Integer', instance, 'runToBy:step:do:'},
    {interval_walk, 'Number', instance, 'runToBy:step:do:'},
    {interval_walk, 'Interval', instance, 'do:'},
    %% The same for a Set and a Bag (BT-6656).
    {set_walk, 'Set', instance, 'do:'},
    {bag_walk, 'Bag', instance, 'do:'},
    {bag_walk, 'Dictionary', instance, 'doWithKey:'},
    {bag_walk, 'Integer', instance, 'timesRepeat:'},
    %% The same for a Queue (BT-7064), whose `do:` is `self asList do:`.
    {queue_walk, 'Queue', instance, 'do:'},
    {queue_walk, 'Queue', instance, 'asList'}
]).

-doc "Whether a method the lowering `Family` stands in for has been replaced on this node.".
-spec is_replaced(family()) -> boolean().
is_replaced(Family) ->
    persistent_term:get(flag_key(Family), false).

-doc """
The `persistent_term` key of `Family`'s flag.

Compiled call sites read the key in line, so the compiler spells it itself. The
shape is pinned to the shared fixture `inlined_method_flag_key_conformance.json`,
asserted from both sides.
""".
-spec flag_key(family()) -> {?MODULE, replaced, family()}.
flag_key(Family) ->
    {?MODULE, replaced, Family}.

-doc """
Record that `Class` is about to publish `Records` (`selector => method_record()`
per side): keep the source of its watched methods as the baseline the first
time, and raise the flag of every family with a method that differs from it
after that. Called before the records become visible.
""".
-spec note_publish(atom(), #{side() => #{atom() => beamtalk_class_metadata:method_record()}}) -> ok.
note_publish(Class, Records) ->
    case [{Family, Side, Sel} || {Family, C, Side, Sel} <- ?WATCHED, C =:= Class] of
        [] -> ok;
        Watched -> note_watched(Class, Watched, Records)
    end.

-spec note_watched(atom(), [{family(), side(), atom()}], map()) -> ok.
note_watched(Class, Watched, Records) ->
    Sources = #{{Side, Sel} => source(Side, Sel, Records) || {_, Side, Sel} <- Watched},
    BaselineKey = {?MODULE, baseline, Class},
    case persistent_term:get(BaselineKey, undefined) of
        undefined ->
            persistent_term:put(BaselineKey, Sources);
        Sources ->
            ok;
        Baseline ->
            Replaced = [
                Family
             || {Family, Side, Sel} <- Watched,
                maps:get({Side, Sel}, Sources) =/= maps:get({Side, Sel}, Baseline, none)
            ],
            lists:foreach(fun raise/1, lists:usort(Replaced))
    end.

%% The method's source, or `none` when the class does not define it.
-spec source(side(), atom(), map()) -> binary() | none.
source(Side, Selector, Records) ->
    case Records of
        #{Side := #{Selector := #{source := Source}}} -> Source;
        _ -> none
    end.

%% Tested first, so the key is written once per family per node (a write to an
%% existing `persistent_term` key can cost a global collection).
-spec raise(family()) -> ok.
raise(Family) ->
    case is_replaced(Family) of
        true -> ok;
        false -> persistent_term:put(flag_key(Family), true)
    end.
