%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_class_super_memo_tests).

%%% **DDD Context:** Object System Context

-moduledoc """
The remembered owner of a class-side `super` send (BT-7055): a repeated send walks no
hierarchy, and every change of a class in the chain is seen by the next send. Each change here
is made right after a send, so the owner is remembered when it happens.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").
-include("beamtalk.hrl").

-define(ROOT, 'BtSuperMemoRoot').
-define(MID, 'BtSuperMemoMid').
-define(LEAF, 'BtSuperMemoLeaf').
-define(MODULE_OF_ROOT, bt_super_memo_root_mod).

setup() ->
    _ = beamtalk_test_boot:registry(),
    ok = load(v1),
    [?ROOT, ?MID, ?LEAF] = [
        beamtalk_test_class:start(Name, info(Name))
     || Name <- [?ROOT, ?MID, ?LEAF]
    ],
    ok.

teardown(_) ->
    [beamtalk_test_class:stop(Name) || Name <- [?LEAF, ?MID, ?ROOT]],
    _ = code:purge(?MODULE_OF_ROOT),
    _ = code:delete(?MODULE_OF_ROOT),
    _ = code:purge(?MODULE_OF_ROOT),
    ok.

super_memo_test_() ->
    {foreach, fun setup/0, fun teardown/1, [
        {"a repeated send walks nothing", fun repeated_send/0},
        {"nor is anything remembered while a module is being switched", fun paused/0},
        {"a method added, redefined and removed in a superclass", fun edited_superclass/0},
        {"a runtime fun over the compiled method", fun shadowed/0},
        {"a reload with the same methods", fun reloaded/0},
        {"a reload that drops the method, and one that brings it back", fun reload_drops_method/0},
        {"the sending class gets another superclass", fun reparented/0},
        {"the superclass is removed", fun removed_superclass/0}
    ]}.

repeated_send() ->
    ?assertEqual(v1, super()),
    ?assertEqual({v1, 0}, walks_during(fun super/0)),
    %% A class write forgets it: one walk, once.
    ok = redefine(?MID, #{}),
    ?assertEqual({v1, 1}, walks_during(fun super/0)),
    ?assertEqual({v1, 0}, walks_during(fun super/0)).

paused() ->
    ?assertEqual(v1, super()),
    ok = beamtalk_class_derived_cache:pause(),
    try
        ?assertEqual({v1, 1}, walks_during(fun super/0)),
        ?assertEqual({v1, 1}, walks_during(fun super/0))
    after
        ok = beamtalk_class_derived_cache:resume()
    end.

edited_superclass() ->
    ?assertEqual(v1, super()),
    ok = redefine(?MID, answering(added)),
    ?assertEqual(added, super()),
    ok = redefine(?MID, answering(redefined)),
    ?assertEqual(redefined, super()),
    ok = redefine(?MID, #{}),
    ?assertEqual(v1, super()).

shadowed() ->
    ?assertEqual(v1, super()),
    ok = beamtalk_test_class_row:install_class_fun(?ROOT, testSelf, fun(_ClassSelf) -> fun_ end),
    ?assertEqual(fun_, super()),
    ok = redefine(?ROOT, #{testSelf => #{arity => 0}}),
    ?assertEqual(v1, super()).

reloaded() ->
    ?assertEqual(v1, super()),
    %% The new code alone, before the class is registered again.
    ok = load(v2),
    ?assertEqual(v2, super()),
    ok = redefine(?ROOT, #{testSelf => #{arity => 0}}),
    ?assertEqual(v2, super()).

reload_drops_method() ->
    ?assertEqual(v1, super()),
    ok = redefine(?ROOT, #{}),
    ?assertBtError(does_not_understand, ?LEAF, testSelf, super()),
    ok = load(v3),
    ok = redefine(?ROOT, #{testSelf => #{arity => 0}}),
    ?assertEqual(v3, super()).

reparented() ->
    ok = redefine(?MID, answering(mid)),
    ?assertEqual(mid, super()),
    %% `update_class/2` reads the superclass from the compiled module, which a class here lacks.
    {ok, Module, Selectors} = beamtalk_class_metadata:lookup_methods(?LEAF),
    beamtalk_test_class_row:merge_identity(?LEAF, Module, Selectors, ?ROOT, false),
    ?assertEqual(v1, super()).

removed_superclass() ->
    ?assertEqual(v1, super()),
    beamtalk_test_class:stop(?ROOT),
    ?assertBtError(does_not_understand, ?LEAF, testSelf, super()).

%%% ----------------------------------------------------------------------------

%% `super testSelf` in a class method of the leaf, which has a `testSelf` of its own.
super() ->
    beamtalk_class_dispatch:class_super_dispatch(
        ?LEAF, testSelf, [], beamtalk_class_object:new(?LEAF)
    ).

info(?ROOT) ->
    #{
        superclass => none,
        module => ?MODULE_OF_ROOT,
        class_methods => #{testSelf => #{arity => 0}}
    };
info(?MID) ->
    #{superclass => ?ROOT, module => bt_super_memo_no_module, class_methods => #{}};
info(?LEAF) ->
    #{superclass => ?MID, module => bt_super_memo_no_module, class_methods => answering(own)}.

answering(Value) ->
    #{testSelf => #{block => fun(_ClassSelf) -> Value end, arity => 1}}.

redefine(Name, ClassMethods) ->
    {ok, _} = beamtalk_object_class:update_class(Name, (info(Name))#{
        class_methods => ClassMethods
    }),
    ok.

%% `Fun`'s value, and how many hierarchy walks it made.
walks_during(Fun) ->
    Walk = {beamtalk_hierarchy, walk_or_warn, 4},
    Session = trace:session_create(bt7055_walks, self(), []),
    try
        1 = trace:function(Session, Walk, true, [call_count]),
        Value = Fun(),
        {call_count, Walks} = trace:info(Session, Walk, call_count),
        {Value, Walks}
    after
        trace:session_destroy(Session)
    end.

%% The root's compiled module, whose `class testSelf` answers `Version`.
load(Version) ->
    Src = io_lib:format(
        "-module(~p).~n-export([class_testSelf/1]).~nclass_testSelf(_ClassSelf) -> ~p.~n",
        [?MODULE_OF_ROOT, Version]
    ),
    {_, Bin} = beamtalk_test_module:compile(lists:flatten(Src)),
    _ = code:purge(?MODULE_OF_ROOT),
    {module, _} = code:load_binary(?MODULE_OF_ROOT, "bt_super_memo_root_mod.erl", Bin),
    ok.
