%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_bootstrap_tests).

%%% **DDD Context:** Object System Context

-moduledoc """
Bootstrap tests.

Bootstrap only starts pg now. Class registration is done by
compiled stdlib modules. These tests verify the bootstrap + stdlib
flow produces the correct class hierarchy.
""".
-include_lib("eunit/include/eunit.hrl").

%%====================================================================
%% Setup/Teardown
%%====================================================================

setup() ->
    beamtalk_test_boot:registry().

teardown(_) ->
    %% Clean up all registered class processes (BT-3815: unwatched first so
    %% beamtalk_class_monitor cannot resurrect them mid-teardown).
    beamtalk_test_class_teardown:stop_class_processes().

%%====================================================================
%% Bootstrap Tests
%%====================================================================

%% Bootstrap only starts pg — no class registration
bootstrap_starts_pg_test_() ->
    {setup, fun setup/0, fun teardown/1, fun(_) ->
        [
            ?_test(begin
                {ok, _Pid} = beamtalk_bootstrap:start_link(),
                ?assert(is_pid(whereis(pg))),
                ?assert(is_pid(beamtalk_local_pg:whereis_scope()))
            end)
        ]
    end}.

%%====================================================================
%% Stdlib Class Registration Tests
%%
%% These tests verify that compiled stdlib modules correctly register
%% the three foundational classes. They call beamtalk_stdlib:init/0
%% after bootstrap to simulate the full startup sequence.
%%====================================================================

protoobject_class_exists_test_() ->
    {setup, fun setup/0, fun teardown/1, fun(_) ->
        [
            ?_test(begin
                {ok, _Pid} = beamtalk_bootstrap:start_link(),
                beamtalk_stdlib:init(),

                ?assert(beamtalk_class_registry:class_exists('ProtoObject')),
                Superclass = beamtalk_object_class:superclass('ProtoObject'),
                ?assertEqual(none, Superclass)
            end)
        ]
    end}.

object_class_exists_test_() ->
    {setup, fun setup/0, fun teardown/1, fun(_) ->
        [
            ?_test(begin
                {ok, _Pid} = beamtalk_bootstrap:start_link(),
                beamtalk_stdlib:init(),

                ?assert(beamtalk_class_registry:class_exists('Object')),
                Superclass = beamtalk_object_class:superclass('Object'),
                ?assertEqual('ProtoObject', Superclass)
            end)
        ]
    end}.

actor_class_exists_test_() ->
    {setup, fun setup/0, fun teardown/1, fun(_) ->
        [
            ?_test(begin
                {ok, _Pid} = beamtalk_bootstrap:start_link(),
                beamtalk_stdlib:init(),

                ?assert(beamtalk_class_registry:class_exists('Actor')),
                Superclass = beamtalk_object_class:superclass('Actor'),
                ?assertEqual('Object', Superclass)
            end)
        ]
    end}.

three_level_hierarchy_test_() ->
    {setup, fun setup/0, fun teardown/1, fun(_) ->
        [
            ?_test(begin
                {ok, _Pid} = beamtalk_bootstrap:start_link(),
                beamtalk_stdlib:init(),
                ?assertEqual('Object', beamtalk_object_class:superclass('Actor')),
                ?assertEqual('ProtoObject', beamtalk_object_class:superclass('Object')),
                ?assertEqual(none, beamtalk_object_class:superclass('ProtoObject'))
            end)
        ]
    end}.

all_three_classes_in_pg_group_test_() ->
    {setup, fun setup/0, fun teardown/1, fun(_) ->
        [
            ?_test(begin
                {ok, _Pid} = beamtalk_bootstrap:start_link(),
                beamtalk_stdlib:init(),

                Members = beamtalk_class_registry:all_class_names(),

                ?assert(lists:member('ProtoObject', Members)),
                ?assert(lists:member('Object', Members)),
                ?assert(lists:member('Actor', Members))
            end)
        ]
    end}.

%%====================================================================
%% Method Lookup Tests
%%====================================================================

protoobject_methods_test_() ->
    {setup, fun setup/0, fun teardown/1, fun(_) ->
        [
            ?_test(begin
                {ok, _Pid} = beamtalk_bootstrap:start_link(),
                beamtalk_stdlib:init(),
                Methods = beamtalk_object_class:methods('ProtoObject'),

                ?assert(lists:member(class, Methods)),
                ?assert(lists:member('doesNotUnderstand:args:', Methods)),
                ?assert(lists:member('==', Methods)),
                ?assert(lists:member('/=', Methods))
            end)
        ]
    end}.

object_methods_test_() ->
    {setup, fun setup/0, fun teardown/1, fun(_) ->
        [
            ?_test(begin
                {ok, _Pid} = beamtalk_bootstrap:start_link(),
                beamtalk_stdlib:init(),
                Methods = beamtalk_object_class:methods('Object'),

                ?assert(lists:member(isNil, Methods)),
                ?assert(lists:member(notNil, Methods)),
                ?assert(lists:member('ifNil:', Methods)),
                ?assert(lists:member('ifNotNil:', Methods)),
                ?assert(lists:member(inspect, Methods)),
                ?assert(lists:member('printString', Methods))
            end)
        ]
    end}.

actor_methods_test_() ->
    {setup, fun setup/0, fun teardown/1, fun(_) ->
        [
            ?_test(begin
                {ok, _Pid} = beamtalk_bootstrap:start_link(),
                beamtalk_stdlib:init(),

                %% spawn/spawnWith: are class-side methods
                %% new/new: are back on Actor's class methods —
                %% lifted from the codegen-injected error stubs into real,
                %% documented `class sealed new` / `new:` declarations in
                %% actor.bt. The compiled body still always raises
                %% instantiation_error, and `check_actor_new_usage`
                %% (its own hard compile-time error) still
                %% rejects `ActorSubclass new` before this method is ever
                %% reached — see
                %% semantic_analysis::tests::test_actor_new_error_in_standalone_method
                %% on the compiler side.
                ClassMethods = beamtalk_object_class:local_class_methods('Actor'),
                ?assert(lists:member('spawn', ClassMethods)),
                ?assert(lists:member('spawnWith:', ClassMethods)),
                ?assert(lists:member('new', ClassMethods)),
                ?assert(lists:member('new:', ClassMethods)),

                %% stop/kill/isAlive are instance-side methods
                InstanceMethods = beamtalk_object_class:methods('Actor'),
                ?assert(lists:member('stop', InstanceMethods)),
                ?assert(lists:member('kill', InstanceMethods)),
                ?assert(lists:member('isAlive', InstanceMethods)),

                %% spawn/spawnWith:/new/new: must NOT appear in instance methods
                ?assertNot(lists:member('spawn', InstanceMethods)),
                ?assertNot(lists:member('spawnWith:', InstanceMethods)),
                ?assertNot(lists:member('new', InstanceMethods)),
                ?assertNot(lists:member('new:', InstanceMethods))
            end)
        ]
    end}.
