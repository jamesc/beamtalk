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

## Methods that need a restart

Most lowerings watch no flag: a check in every loop and every `+` would cost too
much (BT-7071). `?BEAMTALK_INLINED_METHODS`, which the build derives from the
compiler's own tables, lists the stdlib instance methods they stand in for.
`check_load/2` refuses a stdlib module in which the source of one of them
differs from the version that is running: it would answer some call sites and not
others. Everything else of the stdlib, and all user code, loads as ever.

This is the counterpart of `beamtalk_default_method`, which watches for a class
*below* `Object` that defines its own version of an `Object` method.
""".

-include_lib("kernel/include/logger.hrl").
-include("beamtalk.hrl").
-include("beamtalk_inlined_methods.hrl").

-export([is_replaced/1, flag_key/1, note_publish/2, check_load/2, fingerprints/0]).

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

-doc """
Refuse a stdlib module that would replace a method compiled code stands in for:
`{error, #beamtalk_error{kind = restart_required}}` naming the methods. Called
before anything of the load is installed, with the `ClassInfo` the registration
carries; the first load of a class, and a module of any other package, is `ok`.

The error is also parked for the loaders, as that of `beamtalk_module_abi` is:
inside `-on_load` the code server reports only that the hook failed.
""".
-spec check_load(atom(), map()) -> ok | {error, #beamtalk_error{}}.
check_load(Class, ClassInfo) ->
    case changed_methods(Class, ClassInfo) of
        [] ->
            ok;
        Changed ->
            Error = restart_required_error(Class, Changed),
            ?LOG_ERROR(
                "Refused ~p: ~ts. ~ts",
                [
                    maps:get(module, ClassInfo, undefined),
                    beamtalk_error:render_text(Error#beamtalk_error.message),
                    beamtalk_error:render_text(Error#beamtalk_error.hint)
                ],
                #{class => Class, domain => [beamtalk, runtime]}
            ),
            beamtalk_class_registry:record_pending_load_error(Class, Error),
            {error, Error}
    end.

%% The listed methods of `Class` whose code in `ClassInfo` is not the running one.
-spec changed_methods(atom(), map()) -> [atom()].
changed_methods(Class, ClassInfo) ->
    maybe
        #{Class := Selectors} ?= ?BEAMTALK_INLINED_METHODS,
        true ?= beamtalk_module_name:is_stdlib_module(maps:get(module, ClassInfo, undefined)),
        %% A bootstrap stub, which the first load replaces, is no stdlib module.
        {ok, Running} ?= beamtalk_class_metadata:lookup_module(Class),
        true ?= beamtalk_module_name:is_stdlib_module(Running),
        %% A row without a source (a stand-in that a test inserts) says nothing
        %% about what runs; every compiled stdlib class records its sources.
        Old = running_sources(Class),
        true ?= map_size(Old) > 0,
        New = maps:get(method_source, ClassInfo, #{}),
        [
            Sel
         || Sel <- Selectors,
            code(maps:get(Sel, Old, none)) =/= code(maps:get(Sel, New, none))
        ]
    else
        _ -> []
    end.

%% The source of each instance method the running class defines itself.
-spec running_sources(atom()) -> #{atom() => binary()}.
running_sources(Class) ->
    #{
        Sel => Source
     || Sel := #{source := Source} <- beamtalk_class_metadata:lookup_method_records(
            Class, instance
        ),
        Source =/= <<>>
    }.

%% The source without its comment lines: a changed comment changes no code.
-spec code(binary() | none) -> binary() | none.
code(Source) when is_binary(Source), Source =/= <<>> ->
    Lines = binary:split(Source, <<"\n">>, [global]),
    iolist_to_binary(lists:join($\n, [L || L <- Lines, not is_comment(string:trim(L, leading))]));
code(_) ->
    none.

-spec is_comment(unicode:chardata()) -> boolean().
is_comment(<<"//", _/binary>>) -> true;
is_comment(_) -> false.

-spec restart_required_error(atom(), [atom()]) -> #beamtalk_error{}.
restart_required_error(Class, Selectors) ->
    Error = beamtalk_error:with_message(
        beamtalk_error:new(restart_required, Class),
        beamtalk_error:format_text(
            "This version of ~ts changes ~ts, which compiled code runs in place of a send, "
            "so it cannot be loaded into a running node",
            [Class, lists:join(", ", [method_name(Class, Sel) || Sel <- Selectors])]
        )
    ),
    beamtalk_error:with_hint(
        beamtalk_error:with_details(Error, #{class => Class, selectors => Selectors}),
        <<
            "The upgrade needs a restart: start the node, or the workspace, from the new build. "
            "Nothing was changed: the running version stays in place."
        >>
    ).

-spec method_name(atom(), atom()) -> binary().
method_name(Class, Selector) ->
    <<(atom_to_binary(Class))/binary, ">>", (atom_to_binary(Selector))/binary>>.

-doc """
`<<"List>>do:">> => Hash` for every listed method of this node, `null` where the
class inherits it. A release records them (`shapes.json`), so that the check of
an upgrade can name the ones that changed before anything is deployed.
""".
-spec fingerprints() -> #{binary() => binary() | null}.
fingerprints() ->
    #{
        method_name(Class, Sel) => fingerprint(code(maps:get(Sel, Sources, none)))
     || Class := Selectors <- ?BEAMTALK_INLINED_METHODS,
        Sources <- [running_sources(Class)],
        Sel <- Selectors
    }.

-spec fingerprint(binary() | none) -> binary() | null.
fingerprint(none) -> null;
fingerprint(Code) -> binary:encode_hex(erlang:md5(Code), lowercase).
