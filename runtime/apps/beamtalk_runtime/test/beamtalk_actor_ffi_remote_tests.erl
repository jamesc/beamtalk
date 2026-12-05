%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_actor_ffi_remote_tests).

%%% **DDD Context:** Actor System Context

-moduledoc """
Error-path tests for the remote FFI shims in `beamtalk_actor_ffi`
(ADR 0126 §3, `spawnOn:` / `spawnAs:on:` / `spawnWith:on:` /
`spawnWith:as:on:` / `named:on:` / `allRegisteredOn:`), BT-5795.

The distributed happy paths live in the two-node suite
`beamtalk_dist_remote_spawn_tests`. Every case here fails *before* any node
is contacted — a bad class receiver, a non-`Node` argument or a non-Symbol
name — so no peer node is required.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

-define(CLASS, 'Bt5795Remote').

%%% ---------------------------------------------------------------------
%%% Fixtures
%%% ---------------------------------------------------------------------

%% A registered class object, so `class_self_to_name_and_module/1` succeeds
%% and the failure under test is the one after it.
with_class_self(Fun) ->
    Pid = beamtalk_test_class:start(?CLASS, #{
        name => ?CLASS,
        module => test_counter,
        superclass => 'Actor',
        instance_methods => #{},
        class_methods => #{}
    }),
    beamtalk_test_class:with_class(Pid, fun() ->
        Fun(#beamtalk_object{class = 'Bt5795Remote class', class_mod = test_counter, pid = Pid})
    end).

%% A class object whose process is already gone.
dead_class_self() ->
    Pid = spawn(fun() -> ok end),
    beamtalk_test_proc:kill_and_wait(Pid),
    #beamtalk_object{class = 'Bt5795Remote class', class_mod = test_counter, pid = Pid}.

hint_text(#beamtalk_error{hint = {beamtalk_string, Hint}}) -> Hint.

assert_hint_contains(Err, Needle) ->
    ?assertNotEqual(nomatch, binary:match(hint_text(Err), Needle)).

%%% ---------------------------------------------------------------------
%%% Non-Node argument — class and selector are rewritten onto the error
%%% ---------------------------------------------------------------------

spawn_on_non_node_arg_test() ->
    with_class_self(fun(Self) ->
        {error, Err} = beamtalk_actor_ffi:doSpawnOn(Self, not_a_node),
        ?assertMatch(
            #beamtalk_error{kind = type_error, class = ?CLASS, selector = 'spawnOn:'}, Err
        ),
        assert_hint_contains(Err, <<"Expected a Node value">>)
    end).

spawn_as_on_non_node_arg_test() ->
    with_class_self(fun(Self) ->
        {error, Err} = beamtalk_actor_ffi:doSpawnAsOn(Self, hits, 42),
        ?assertMatch(
            #beamtalk_error{kind = type_error, class = ?CLASS, selector = 'spawnAs:on:'}, Err
        )
    end).

spawn_with_on_non_node_arg_test() ->
    with_class_self(fun(Self) ->
        {error, Err} = beamtalk_actor_ffi:doSpawnWithOn(Self, #{}, <<"worker">>),
        ?assertMatch(
            #beamtalk_error{kind = type_error, class = ?CLASS, selector = 'spawnWith:on:'}, Err
        )
    end).

spawn_with_as_on_non_node_arg_test() ->
    with_class_self(fun(Self) ->
        {error, Err} = beamtalk_actor_ffi:doSpawnWithAsOn(Self, #{}, hits, nope),
        ?assertMatch(
            #beamtalk_error{kind = type_error, class = ?CLASS, selector = 'spawnWith:as:on:'},
            Err
        )
    end).

named_on_non_node_arg_test() ->
    with_class_self(fun(Self) ->
        {error, Err} = beamtalk_actor_ffi:doNamedOn(Self, hits, nope),
        ?assertMatch(
            #beamtalk_error{kind = type_error, class = ?CLASS, selector = 'named:on:'}, Err
        )
    end).

all_registered_on_non_node_arg_test() ->
    %% Receiver is ignored here; the error is tagged `Actor`.
    {error, Err} = beamtalk_actor_ffi:doAllRegisteredOn(not_used, not_a_node),
    ?assertMatch(
        #beamtalk_error{kind = type_error, class = 'Actor', selector = 'allRegisteredOn:'}, Err
    ),
    assert_hint_contains(Err, <<"Expected a Node value">>).

%%% ---------------------------------------------------------------------
%%% Bad receiver — not a class object, or a class that is gone
%%% ---------------------------------------------------------------------

non_class_receiver_returns_selector_tagged_error_test_() ->
    Node = #{?BT_CLASS_TAG_KEY => 'Node', name => 'worker@localhost'},
    Cases = [
        {'spawnOn:', fun() -> beamtalk_actor_ffi:doSpawnOn(not_a_class, Node) end},
        {'spawnAs:on:', fun() -> beamtalk_actor_ffi:doSpawnAsOn(not_a_class, hits, Node) end},
        {'spawnWith:on:', fun() -> beamtalk_actor_ffi:doSpawnWithOn(not_a_class, #{}, Node) end},
        {'spawnWith:as:on:', fun() ->
            beamtalk_actor_ffi:doSpawnWithAsOn(not_a_class, #{}, hits, Node)
        end},
        {'named:on:', fun() -> beamtalk_actor_ffi:doNamedOn(not_a_class, hits, Node) end}
    ],
    [
        {atom_to_list(Selector), fun() ->
            {error, Err} = Call(),
            ?assertMatch(
                #beamtalk_error{kind = type_error, class = 'Actor', selector = Selector}, Err
            ),
            assert_hint_contains(Err, <<"Expected a class receiver">>)
        end}
     || {Selector, Call} <- Cases
    ].

dead_class_receiver_is_not_reachable_test() ->
    Node = #{?BT_CLASS_TAG_KEY => 'Node', name => 'worker@localhost'},
    {error, Err} = beamtalk_actor_ffi:doSpawnOn(dead_class_self(), Node),
    ?assertMatch(#beamtalk_error{kind = type_error, class = 'Actor', selector = 'spawnOn:'}, Err),
    assert_hint_contains(Err, <<"Class object is not reachable">>).

%%% ---------------------------------------------------------------------
%%% Non-Symbol name
%%% ---------------------------------------------------------------------

spawn_as_on_non_symbol_name_test() ->
    with_class_self(fun(Self) ->
        {error, Err} = beamtalk_actor_ffi:doSpawnAsOn(Self, <<"hits">>, not_a_node),
        ?assertMatch(
            #beamtalk_error{kind = type_error, class = ?CLASS, selector = 'spawnAs:on:'}, Err
        ),
        assert_hint_contains(Err, <<"expects a Symbol name">>)
    end).

spawn_as_on_non_symbol_name_bad_receiver_test() ->
    {error, Err} = beamtalk_actor_ffi:doSpawnAsOn(not_a_class, 1, not_a_node),
    ?assertMatch(#beamtalk_error{kind = type_error, selector = 'spawnAs:on:'}, Err),
    assert_hint_contains(Err, <<"Expected a class receiver">>).

spawn_with_as_on_non_symbol_name_test() ->
    with_class_self(fun(Self) ->
        {error, Err} = beamtalk_actor_ffi:doSpawnWithAsOn(Self, #{}, 7, not_a_node),
        ?assertMatch(
            #beamtalk_error{kind = type_error, class = ?CLASS, selector = 'spawnWith:as:on:'},
            Err
        ),
        assert_hint_contains(Err, <<"expects a Symbol name">>)
    end).

spawn_with_as_on_non_symbol_name_bad_receiver_test() ->
    {error, Err} = beamtalk_actor_ffi:doSpawnWithAsOn(not_a_class, #{}, 7, not_a_node),
    ?assertMatch(#beamtalk_error{kind = type_error, selector = 'spawnWith:as:on:'}, Err).

named_on_non_symbol_name_test() ->
    %% Name is validated before the receiver or node, and the error is `Actor`-tagged.
    {error, Err} = beamtalk_actor_ffi:doNamedOn(not_a_class, <<"hits">>, not_a_node),
    ?assertMatch(
        #beamtalk_error{kind = type_error, class = 'Actor', selector = 'named:on:'}, Err
    ),
    assert_hint_contains(Err, <<"named:on: expects a Symbol">>).
