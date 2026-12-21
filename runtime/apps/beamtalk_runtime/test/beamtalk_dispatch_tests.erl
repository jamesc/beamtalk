%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_dispatch_tests).

-moduledoc """
Unit tests for beamtalk_dispatch module.

Tests the method dispatch domain service including:
- Hierarchy walking (lookup/5)
- Super send dispatch (super/5)
- Error handling (structured #beamtalk_error{})

## Test Strategy

Uses the real compiled Counter fixture (tests/repl-protocol/fixtures/counter.bt)
and beamtalk_object_class registry for realistic testing.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").
-include_lib("kernel/include/logger.hrl").
-include("beamtalk.hrl").

%%% ============================================================================
%%% Test Setup/Teardown
%%% ============================================================================

%% White-box on purpose: these tests are about what the derived-class cache stores
%% and when it is invalidated, so they read its raw rows
%% (`{Key, Gen, Value}`); `fetch/2,3` answers the value but not whether a row exists.
derived_row(Key) ->
    ets:lookup(beamtalk_class_derived_cache, Key).

%% Setup function that starts minimal required services
setup() ->
    %% Just start the application to ensure ETS tables and registries are ready
    %% The beamtalk_runtime app should handle starting necessary supervisors
    %% Asserted (BT-4922): a failed start used to be ignored, leaving the node
    %% without the class monitor and class supervisor, so the kill/restart tests
    %% hung instead of reporting the real cause.
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),

    %% Ensure stdlib classes are registered (may have been killed by
    %% earlier test teardowns since class processes are unlinked)
    beamtalk_test_boot:boot_real_stdlib('Integer'),

    ok.

%% Teardown function
teardown(_) ->
    %% Minimal cleanup
    ok.

%%% ============================================================================
%%% Test Fixtures
%%% ============================================================================

%% Run all tests with setup/teardown
dispatch_test_() ->
    {setup, fun setup/0, fun teardown/1, fun(_) ->
        [
            {"lookup finds local method", fun test_lookup_local_method/0},
            {"BT-4280: inherited_target answers compiled for an inherited actor method",
                fun test_inherited_target_compiled/0},
            {"BT-4280: inherited_target answers no actor verdict for an Object-owned selector",
                fun test_inherited_target_object_owned_slow/0},
            {"BT-4995: inherited_target answers compiled for the state-free Actor intrinsics only",
                fun test_inherited_target_actor_intrinsics/0},
            {"BT-4260: inherited_target answers value for an Object method sent to a String",
                fun test_inherited_target_value_owner/0},
            {"BT-4280: an unregistered class answers slow and is not cached",
                fun test_inherited_target_unregistered/0},
            {"lookup finds inherited method", fun test_lookup_inherited_method/0},
            {"lookup returns DNU error for missing method", fun test_lookup_missing_method/0},
            {"super skips current class", fun test_super_skips_current/0},
            {"super returns error at root", fun test_super_at_root/0},
            {"dispatch errors are always 2-tuples", fun test_error_tuple_shape/0},
            {"super finds inherited reflection method", fun test_super_finds_inherited/0},
            {"responds_to existing method", fun test_responds_to_existing_method/0},
            {"responds_to missing method", fun test_responds_to_missing_method/0},
            {"responds_to nonexistent class", fun test_responds_to_nonexistent_class/0},
            {"responds_to inherited method", fun test_responds_to_inherited_method/0},
            {"BT-283: dynamic method found after installing a fun",
                fun test_dynamic_method_responds_to/0},
            {"BT-283: inherited dynamic method found via chain walk",
                fun test_inherited_responds_to_dynamic_method/0},
            {"BT-387: out-of-order registration dispatches correctly",
                fun test_out_of_order_registration/0},
            %% Additional coverage tests
            {"lookup on non-existent class returns class_not_found",
                fun test_lookup_nonexistent_class/0},
            %% Uncovered path tests
            {"actor instance displayString bypasses module dispatch",
                fun test_actor_instance_displaystring/0},
            {"actor instance inspect returns an Inspector cursor",
                fun test_actor_instance_inspect/0},
            {"depth limit exceeded returns DNU error", fun test_depth_limit_exceeded/0},
            {"module without dispatch/4 falls through to superclass",
                fun test_module_without_dispatch/0},
            {"error in dispatch/4 is wrapped as beamtalk_error",
                fun test_dispatch_throws_wrapped/0},
            {"actor displayString override is honoured over the Object bypass",
                fun test_actor_instance_bypass_throwing_module/0},
            {"default actor displayString bypasses to object_ops (no override)",
                fun test_actor_default_displaystring_bypass/0},
            {"super on non-existent class returns error", fun test_super_nonexistent_class/0},
            {"super_reply re-raises a super error", fun test_super_reply_reraises/0},
            {"lookup returns class_not_found when parent class is gone",
                fun test_stale_parent_class/0},
            {"continue_to_superclass at root returns DNU", fun test_continue_to_superclass_root/0},
            {"lookup returns error for dead class process", fun test_dead_class_process/0},
            {"super at Object for unknown method", fun test_super_object_unknown/0},
            {"lookup with class_not_found in superclass chain",
                fun test_lookup_missing_superclass_in_chain/0},
            %% Additional coverage tests
            {"non-actor Self uses normal dispatch for displayString",
                fun test_non_actor_self_displaystring/0},
            {"lookup zero-arity method succeeds", fun test_lookup_zero_arity_method/0},
            {"responds_to walks full hierarchy depth", fun test_responds_to_deep_chain/0},
            {"super from class with no superclass returns DNU", fun test_super_no_superclass/0},
            %% Additional dispatch-pipeline coverage
            {"continue_to_superclass when superclass is not in registry",
                fun test_continue_to_superclass_missing_registry/0},
            {"compiled dispatch returning 3-tuple error is normalized to 2-tuple",
                fun test_compiled_dispatch_returns_error_tuple/0},
            {"invoke_method with module=undefined continues to superclass",
                fun test_invoke_method_module_undefined_continues/0},
            {"a runtime value fun that raises is caught and wrapped (BT-3199)",
                fun test_runtime_fun_raises_wrapped/0},
            {"BT-3199: a `^` non-local return in flight passes through a runtime value fun",
                fun test_runtime_fun_nlr_passthrough/0},
            {"BT-3199: a connected Program exit: passes through a runtime value fun",
                fun test_runtime_fun_script_exit_passthrough/0},
            %% the chain walk's per-node probe must stay O(depth)
            {"the chain walk probes has_method_local/2 exactly once per level",
                fun test_class_chain_step_probe_cost_is_linear_in_depth/0},
            %% Defining-method cache: warm hits skip the walk, writes flush it
            {"warm inherited lookup performs zero hierarchy probes",
                fun test_cached_lookup_skips_walk/0},
            {"hot patch on ancestor invalidates cached owner",
                fun test_hot_patch_invalidates_cached_owner/0},
            {"super-send warms the shared start-class entry",
                fun test_super_send_warms_shared_entry/0},
            {"kill past the restart budget flushes the cached owner",
                fun test_kill_budget_exhausted_flushes_cache/0},
            {"purged owner module recomputes past the owner",
                fun test_purged_module_recomputes_past_owner/0},
            {"cached and walked resolution agree through skips",
                fun test_cached_and_walked_agree_through_skips/0},
            {"misses never cache rows", fun test_misses_never_cache_rows/0},
            {"reparenting flushes the cached owner", fun test_reparent_invalidates_cached_owner/0}
        ]
    end}.

%%% ============================================================================
%%% Test Cases
%%% ============================================================================

%% Test that lookup/5 finds a method defined in the current class
test_lookup_local_method() ->
    %% Use the Counter class from compiled fixture
    %% Counter defines increment/0 locally

    %% First, ensure Counter is loaded and registered
    ok = beamtalk_test_class:ensure_counter_loaded(),

    %% Create a Counter instance state
    State = #{
        '$beamtalk_class' => 'Counter',
        'value' => 0
    },

    % Placeholder self
    Self = make_ref(),

    %% Dispatch increment on Counter
    Result = beamtalk_dispatch:lookup(increment, [], Self, State, 'Counter'),

    %% Should succeed (exact result depends on Counter implementation)
    ?assertMatch({reply, _Result, _NewState}, Result).

%% Test that lookup/5 walks hierarchy to find inherited method
test_lookup_inherited_method() ->
    %% Counter has 'class' method inlined in its dispatch
    %% This test actually tests that we can find a method in the current class
    %% (Real hierarchy walking is tested with LoggingCounter -> Counter)

    ok = beamtalk_test_class:ensure_counter_loaded(),

    State = #{
        '$beamtalk_class' => 'Counter',
        'value' => 0
    },

    Self = make_ref(),

    %% Dispatch 'class' on Counter (defined locally in Counter's dispatch)
    Result = beamtalk_dispatch:lookup(class, [], Self, State, 'Counter'),

    %% Should succeed and return the Counter class object
    ?assertEqual(
        {reply, beamtalk_primitive:class_of_object_by_name('Counter'), State}, Result
    ).

%% Test that lookup/5 returns structured error for missing method
test_lookup_missing_method() ->
    ok = beamtalk_test_class:ensure_counter_loaded(),

    State = #{
        '$beamtalk_class' => 'Counter',
        'value' => 0
    },

    Self = make_ref(),

    %% Dispatch a method that doesn't exist
    Result = beamtalk_dispatch:lookup(unknownMethod, [], Self, State, 'Counter'),

    %% Should return structured error
    ?assertMatch(
        {error, #beamtalk_error{
            kind = does_not_understand,
            class = 'Counter',
            selector = unknownMethod
        }},
        Result
    ).

%% Test that super/5 skips the current class and starts at superclass
test_super_skips_current() ->
    ok = beamtalk_test_class:ensure_counter_loaded(),

    %% Counter inherits from Actor. Call super on Counter for 'increment'.
    %% Counter defines 'increment', but super should NOT find it in Counter.
    %% It should look in Actor (no increment there), then Object, etc.
    State = #{
        '$beamtalk_class' => 'Counter',
        'value' => 0
    },

    Self = make_ref(),

    %% Super from Counter for 'increment' should NOT find it
    %% (Actor/Object don't define increment)
    Result = beamtalk_dispatch:super(increment, [], Self, State, 'Counter'),

    %% Should return does_not_understand since increment is only in Counter
    ?assertMatch({error, #beamtalk_error{kind = does_not_understand}}, Result).

%% Test that super/5 returns error when at root with no superclass
test_super_at_root() ->
    %% Object has no superclass (or ProtoObject is root)
    %% Calling super from Object should return error

    %% We need to know the root class name
    %% For now, assume Object is close to root

    ok = beamtalk_test_class:ensure_counter_loaded(),

    State = #{
        '$beamtalk_class' => 'Object'
    },

    Self = make_ref(),

    %% Call super on Object for a method that doesn't exist in superclass chain
    Result = beamtalk_dispatch:super(unknownMethod, [], Self, State, 'Object'),

    %% Should return error (no superclass or method not found)
    ?assertMatch({error, #beamtalk_error{}}, Result).

%% Test that all dispatch error returns are proper 2-tuples {error, #beamtalk_error{}}
%% This validates the normalization in invoke_method that converts
%% 3-tuple {error, Error, State} from dispatch/4 to 2-tuple {error, Error}
test_error_tuple_shape() ->
    ok = beamtalk_test_class:ensure_counter_loaded(),

    State = #{
        '$beamtalk_class' => 'Counter',
        'value' => 0
    },

    Self = make_ref(),

    %% All error paths should return exactly {error, #beamtalk_error{}} (2-tuple)
    %% Never {error, Error, State} (3-tuple)
    LookupResult = beamtalk_dispatch:lookup(noSuchMethod, [], Self, State, 'Counter'),
    ?assertMatch({error, #beamtalk_error{}}, LookupResult),
    ?assertEqual(2, tuple_size(LookupResult)),

    SuperResult = beamtalk_dispatch:super(noSuchMethod, [], Self, State, 'Counter'),
    ?assertMatch({error, #beamtalk_error{}}, SuperResult),
    ?assertEqual(2, tuple_size(SuperResult)).

%% Test that super/5 can find a method defined in a parent class
%% Counter inherits 'class' which is inlined in all compiled modules.
%% We test 'isNil' which is registered in Object's metadata but has no
%% compiled module — demonstrating the hierarchy walk terminates correctly.
test_super_finds_inherited() ->
    ok = beamtalk_test_class:ensure_counter_loaded(),

    State = #{
        '$beamtalk_class' => 'Counter',
        'value' => 0
    },

    Self = make_ref(),

    %% ADR 0006 Phase 1b: 'class' is no longer inlined in Counter's dispatch.
    %% Super walks from Counter → Actor → Object, finds 'class' in beamtalk_object.erl.
    Result = beamtalk_dispatch:super(class, [], Self, State, 'Counter'),

    %% Object's dispatch/4 handles 'class' by reading $beamtalk_class from State
    ?assertMatch(
        {reply, _, _}, Result
    ),
    ?assertEqual(
        beamtalk_primitive:class_of_object_by_name('Counter'), element(2, Result)
    ).

%%% ============================================================================
%%% Helper Functions
%%% ============================================================================

%%% ============================================================================
%%% Additional Test Cases
%%% ============================================================================

%% Test responds_to for a method that exists
test_responds_to_existing_method() ->
    ok = beamtalk_test_class:ensure_counter_loaded(),
    ?assert(beamtalk_dispatch:responds_to(increment, 'Counter')).

%% Test responds_to for a method that doesn't exist
test_responds_to_missing_method() ->
    ok = beamtalk_test_class:ensure_counter_loaded(),
    ?assertNot(beamtalk_dispatch:responds_to(totallyFakeMethod, 'Counter')).

%% Test responds_to for nonexistent class
test_responds_to_nonexistent_class() ->
    ?assertNot(beamtalk_dispatch:responds_to(anything, 'ClassThatDoesNotExist')).

%% Test responds_to walks hierarchy (Counter inherits from Actor which inherits from Object)
test_responds_to_inherited_method() ->
    ok = beamtalk_test_class:ensure_counter_loaded(),
    %% 'class' is defined in Object (inherited through Actor -> Counter)
    ?assert(beamtalk_dispatch:responds_to(class, 'Counter')).

%%% ============================================================================
%%% Performance and Correctness Tests (ADR 0032 Phase 1)
%%% ============================================================================

%% BT-283's chain-walk timing check lives in runtime/perf (`just perf`,
%% bench_dispatch_lookup): a wall-clock bound is not a unit test (BT-5035).

%% Test that a dynamically added method is immediately discoverable via responds_to.
%% ADR 0032 Phase 1: no flattened table invalidation needed — chain walk is always current.
test_dynamic_method_responds_to() ->
    {ok, Pid} = beamtalk_object_class:start_link('BT283Dyn', #{
        superclass => 'Object', instance_methods => #{}
    }),
    try
        ?assertNot(beamtalk_dispatch:responds_to(testNewDynMethod, 'BT283Dyn')),
        %% BT-6239: a fun-backed method now enters a class through the
        %% ClassBuilder reload path, not put_method.
        TestMethod = fun(_Self, [], State) -> {reply, test_result, State} end,
        ok = beamtalk_test_class_row:install_instance_fun(Pid, testNewDynMethod, TestMethod),
        %% Method is immediately discoverable — chain walk reads current instance_methods
        ?assert(beamtalk_dispatch:responds_to(testNewDynMethod, 'BT283Dyn'))
    after
        beamtalk_test_class:stop_graceful('BT283Dyn')
    end.

%% Test that a method added to a parent class is immediately visible in subclass responds_to.
%% ADR 0032 Phase 1: chain walk traverses live gen_server state; no broadcast needed.
test_inherited_responds_to_dynamic_method() ->
    {ok, ParentPid} = beamtalk_object_class:start_link('BT283Parent', #{
        superclass => 'Object', instance_methods => #{}
    }),
    {ok, _ChildPid} = beamtalk_object_class:start_link('BT283Child', #{
        superclass => 'BT283Parent', instance_methods => #{}
    }),
    try
        %% The child shouldn't have this method initially
        ?assertNot(beamtalk_dispatch:responds_to(inheritedDynTestMethod, 'BT283Child')),
        ParentMethod = fun(_Self, [], State) -> {reply, parent_result, State} end,
        ok = beamtalk_test_class_row:install_instance_fun(
            ParentPid, inheritedDynTestMethod, ParentMethod
        ),
        %% Chain walk finds it immediately in the parent — no async rebuild required
        ?assert(beamtalk_dispatch:responds_to(inheritedDynTestMethod, 'BT283Child'))
    after
        beamtalk_test_class:stop_graceful('BT283Child'),
        beamtalk_test_class:stop_graceful('BT283Parent')
    end.

%% Test that registering a parent class AFTER a child class works correctly.
%% ADR 0032 Phase 1: chain walk reads the registry at dispatch time, so
%% out-of-order registration is resolved automatically without rebuild broadcasts.
test_out_of_order_registration() ->
    %% Register child class with non-existent parent
    ChildMethod = fun(_Self, [], State) -> {reply, child_result, State} end,
    {ok, ChildPid} = beamtalk_object_class:start_link('TestChild', #{
        superclass => 'TestParent',
        instance_methods => #{childMethod => #{block => ChildMethod, arity => 0}},
        instance_variables => []
    }),

    %% Before parent is registered — only local method visible
    ?assert(beamtalk_dispatch:responds_to(childMethod, 'TestChild')),
    ?assertNot(beamtalk_dispatch:responds_to(parentMethod, 'TestChild')),

    %% Register parent class — chain walk will find it immediately
    ParentMethod = fun(_Self, [], State) -> {reply, parent_result, State} end,
    {ok, ParentPid} = beamtalk_object_class:start_link('TestParent', #{
        superclass => none,
        instance_methods => #{parentMethod => #{block => ParentMethod, arity => 0}},
        instance_variables => []
    }),

    %% No barrier or sleep needed — chain walk reads registry at call time
    ?assert(beamtalk_dispatch:responds_to(childMethod, 'TestChild')),
    ?assert(beamtalk_dispatch:responds_to(parentMethod, 'TestChild')),

    %% Clean up
    gen_server:stop(ChildPid),
    gen_server:stop(ParentPid).

%%% ============================================================================
%%% Additional Coverage Tests
%%% ============================================================================

%% Test lookup on a completely non-existent class
test_lookup_nonexistent_class() ->
    State = #{'$beamtalk_class' => 'NoSuchClass'},
    Self = make_ref(),
    Result = beamtalk_dispatch:lookup(anyMethod, [], Self, State, 'NoSuchClass'),
    ?assertMatch({error, #beamtalk_error{kind = class_not_found, class = 'NoSuchClass'}}, Result).

%% Test super on a non-existent class
test_super_nonexistent_class() ->
    State = #{'$beamtalk_class' => 'NoSuchClass'},
    Self = make_ref(),
    Result = beamtalk_dispatch:super(anyMethod, [], Self, State, 'NoSuchClass'),
    ?assertMatch({error, #beamtalk_error{kind = class_not_found}}, Result).

%% BT-4592: super_reply/5 (a method-root actor `super` send) raises the error
%% super/5 answers instead of returning `{error, E}` to the reply unpack.
test_super_reply_reraises() ->
    State = #{'$beamtalk_class' => 'NoSuchClass'},
    Self = make_ref(),
    ?assertBtError(
        class_not_found, beamtalk_dispatch:super_reply(anyMethod, [], Self, State, 'NoSuchClass')
    ).

%% Test that when the parent class process is killed, lookup returns class_not_found.
%% Chain walk tries to reach the parent via registry; when it's gone, class_not_found.
test_stale_parent_class() ->
    ParentMethod = fun(_Self, [], State) -> {reply, parent_ok, State} end,
    {ok, ParentPid} = beamtalk_object_class:start_link('StaleTestParent', #{
        superclass => none,
        instance_methods => #{staleMethod => #{block => ParentMethod, arity => 0}},
        instance_variables => []
    }),

    ChildMethod = fun(_Self, [], State) -> {reply, child_ok, State} end,
    {ok, ChildPid} = beamtalk_object_class:start_link('StaleTestChild', #{
        superclass => 'StaleTestParent',
        instance_methods => #{childOnly => #{block => ChildMethod, arity => 0}},
        instance_variables => []
    }),

    %% Verify parent method is reachable before killing parent
    ?assert(beamtalk_dispatch:responds_to(staleMethod, 'StaleTestChild')),

    %% Kill the parent class process (simulates hot reload edge case)
    gen_server:stop(ParentPid),

    %% Chain walk tries to reach StaleTestParent, gets class_not_found
    State = #{'$beamtalk_class' => 'StaleTestChild'},
    Self = make_ref(),
    Result = beamtalk_dispatch:lookup(staleMethod, [], Self, State, 'StaleTestChild'),
    ?assertMatch({error, #beamtalk_error{kind = class_not_found}}, Result),

    gen_server:stop(ChildPid).

%% Test continue_to_superclass when class has no module and no superclass (root)
test_continue_to_superclass_root() ->
    %% Create a root class with no module and no superclass
    {ok, RootPid} = beamtalk_object_class:start_link('RootOnlyClass', #{
        superclass => none,
        instance_methods => #{},
        instance_variables => []
    }),

    State = #{'$beamtalk_class' => 'RootOnlyClass'},
    Self = make_ref(),
    Result = beamtalk_dispatch:lookup(anyMethod, [], Self, State, 'RootOnlyClass'),
    ?assertMatch({error, #beamtalk_error{kind = does_not_understand}}, Result),

    gen_server:stop(RootPid).

%% Test that lookup on a dead class process returns class_not_found (not a crash).
test_dead_class_process() ->
    ok = beamtalk_test_class:ensure_counter_loaded(),

    %% Create a temporary class, get its pid, then kill it
    TmpMethod = fun(_Self, [], State) -> {reply, ok, State} end,
    {ok, TmpPid} = beamtalk_object_class:start_link('TmpDeadClass', #{
        superclass => none,
        instance_methods => #{tmpMethod => #{block => TmpMethod, arity => 0}},
        instance_variables => []
    }),
    gen_server:stop(TmpPid),

    %% Lookup on dead class should not crash — returns class_not_found error
    State = #{'$beamtalk_class' => 'TmpDeadClass'},
    Self = make_ref(),
    Result = beamtalk_dispatch:lookup(tmpMethod, [], Self, State, 'TmpDeadClass'),
    ?assertMatch({error, #beamtalk_error{}}, Result).

%% Test super from Object for method that doesn't exist anywhere
test_super_object_unknown() ->
    ok = beamtalk_test_class:ensure_counter_loaded(),
    State = #{'$beamtalk_class' => 'Object'},
    Self = make_ref(),
    Result = beamtalk_dispatch:super(completelyUnknownMethod, [], Self, State, 'Object'),
    ?assertMatch({error, #beamtalk_error{}}, Result).

%% Test lookup when superclass in chain is not registered
test_lookup_missing_superclass_in_chain() ->
    %% Create a class whose superclass doesn't exist
    ChildMethod = fun(_Self, [], State) -> {reply, ok, State} end,
    {ok, ChildPid} = beamtalk_object_class:start_link('OrphanChild', #{
        superclass => 'GhostParent',
        instance_methods => #{localMethod => #{block => ChildMethod, arity => 0}},
        instance_variables => []
    }),

    State = #{'$beamtalk_class' => 'OrphanChild'},
    Self = make_ref(),
    %% Looking up a method not in OrphanChild should fail with class_not_found
    %% when it tries to walk to the non-existent superclass
    Result = beamtalk_dispatch:lookup(nonExistentMethod, [], Self, State, 'OrphanChild'),
    ?assertMatch({error, #beamtalk_error{}}, Result),

    gen_server:stop(ChildPid).

%%% ============================================================================
%%% Uncovered path tests
%%% ============================================================================

%% Test that displayString sent to an actor instance bypasses the compiled
%% module dispatch and uses beamtalk_object_ops instead (avoids gen_server deadlock).
test_actor_instance_displaystring() ->
    ok = beamtalk_test_class:ensure_counter_loaded(),

    %% Create a fake actor instance: a #beamtalk_object{} with a real pid.
    %% The pid is just self() — displayString via beamtalk_object_ops doesn't
    %% send any message to the pid, so it won't deadlock or crash.
    ActorSelf = #beamtalk_object{
        class = 'Counter',
        class_mod = 'bt@counter',
        pid = self()
    },
    State = #{
        '$beamtalk_class' => 'Counter',
        'value' => 42
    },

    %% displayString on an actor instance goes through beamtalk_object_ops (not Counter's dispatch)
    Result = beamtalk_dispatch:lookup('displayString', [], ActorSelf, State, 'Counter'),

    ?assertMatch({reply, _, _}, Result).

%% ADR 0095 Phase 3: inspect sent to an actor instance flows
%% through normal dispatch into beamtalk_object_ops, returning an Inspector
%% cursor (a tagged map) rather than a printString binary. (Here `pid = self()`
%% is the EUnit process, not a live Beamtalk actor, so the cursor classifies as
%% #foreign; we assert on the class tag, which is kind-agnostic.)
test_actor_instance_inspect() ->
    ok = beamtalk_test_class:ensure_counter_loaded(),

    ActorSelf = #beamtalk_object{
        class = 'Counter',
        class_mod = 'bt@counter',
        pid = self()
    },
    State = #{
        '$beamtalk_class' => 'Counter',
        'value' => 0
    },

    Result = beamtalk_dispatch:lookup(inspect, [], ActorSelf, State, 'Counter'),

    ?assertMatch({reply, #{'$beamtalk_class' := 'Inspector'}, _}, Result).

%% Test that exceeding MAX_HIERARCHY_DEPTH (20) returns a DNU error with a message
%% about depth limit rather than crashing the process.
test_depth_limit_exceeded() ->
    %% Build a chain of 22 classes (deeper than MAX_HIERARCHY_DEPTH = 20).
    %% Each class has no methods and points to the next as superclass.
    NumClasses = 22,
    % elp:fixme W0023 intentional atom creation
    ClassNames = [
        list_to_atom("DepthTestClass" ++ integer_to_list(I))
     || I <- lists:seq(1, NumClasses)
    ],

    %% Start each class; class N+1 is the superclass of class N
    Pids = lists:foldl(
        fun(I, AccPids) ->
            ClassName = lists:nth(I, ClassNames),
            Super =
                if
                    I =:= NumClasses -> none;
                    true -> lists:nth(I + 1, ClassNames)
                end,
            {ok, Pid} = beamtalk_object_class:start_link(ClassName, #{
                superclass => Super,
                instance_methods => #{},
                instance_variables => []
            }),
            AccPids ++ [Pid]
        end,
        [],
        lists:seq(1, NumClasses)
    ),

    try
        %% Lookup a method that doesn't exist in any class — should hit depth limit
        LeafClass = hd(ClassNames),
        State = #{'$beamtalk_class' => LeafClass},
        Self = make_ref(),
        Result = beamtalk_dispatch:lookup(noSuchMethod, [], Self, State, LeafClass),

        %% Depth exceeded → does_not_understand (depth guard fires before "not found at root")
        ?assertMatch({error, #beamtalk_error{kind = does_not_understand}}, Result)
    after
        lists:foreach(fun gen_server:stop/1, Pids)
    end.

%% Test that when a class's module exists but does not export dispatch/4,
%% the lookup falls through to the superclass chain (continue_to_superclass path).
test_module_without_dispatch() ->
    %% Compile a stub module that does NOT export dispatch/4
    Forms = [
        {attribute, 1, module, bt_test_no_dispatch_stub},
        {attribute, 2, export, [{hello, 0}]},
        {function, 3, hello, 0, [{clause, 3, [], [], [{atom, 3, world}]}]}
    ],
    _ = beamtalk_test_module:load(Forms),

    %% Register a class with this stub module.
    %% The class has stubMethod in instance_methods (has_method returns true),
    %% so invoke_method is called. The stub module lacks dispatch/4 →
    %% continue_to_superclass → no superclass → DNU.
    {ok, Pid} = beamtalk_object_class:start_link('NoDispatchStubClass', #{
        module => bt_test_no_dispatch_stub,
        superclass => none,
        instance_methods => #{
            stubMethod => #{block => fun(_S, [], St) -> {reply, ok, St} end, arity => 0}
        },
        instance_variables => []
    }),

    try
        State = #{'$beamtalk_class' => 'NoDispatchStubClass'},
        Self = make_ref(),
        Result = beamtalk_dispatch:lookup(stubMethod, [], Self, State, 'NoDispatchStubClass'),
        ?assertMatch({error, #beamtalk_error{kind = does_not_understand}}, Result)
    after
        gen_server:stop(Pid),
        beamtalk_test_module:unload(bt_test_no_dispatch_stub)
    end.

%% Test that an Erlang exception thrown inside dispatch/4 is caught and
%% wrapped as a structured #beamtalk_error{} (not an unhandled crash).
test_dispatch_throws_wrapped() ->
    %% Compile a module whose dispatch/4 always throws
    Forms = [
        {attribute, 1, module, bt_test_dispatch_throws_stub},
        {attribute, 2, export, [{dispatch, 4}]},
        {function, 3, dispatch, 4, [
            {clause, 3,
                [{var, 3, '_Sel'}, {var, 3, '_Args'}, {var, 3, '_Self'}, {var, 3, '_State'}], [], [
                    {call, 3, {remote, 3, {atom, 3, erlang}, {atom, 3, error}}, [
                        {atom, 3, test_dispatch_crash}
                    ]}
                ]}
        ]}
    ],
    _ = beamtalk_test_module:load(Forms),

    %% Register a class with the crashing module
    {ok, Pid} = beamtalk_object_class:start_link('ThrowingDispatchClass', #{
        module => bt_test_dispatch_throws_stub,
        superclass => none,
        instance_methods => #{
            throwMethod => #{block => fun(_S, [], St) -> {reply, ok, St} end, arity => 0}
        },
        instance_variables => []
    }),

    try
        State = #{'$beamtalk_class' => 'ThrowingDispatchClass'},
        Self = make_ref(),

        %% dispatch/4 raises → caught → wrapped exception map (BT-4593)
        Result = beamtalk_dispatch:lookup(throwMethod, [], Self, State, 'ThrowingDispatchClass'),
        ?assertBtErrorTuple(_, _, _, Result)
    after
        gen_server:stop(Pid),
        beamtalk_test_module:unload(bt_test_dispatch_throws_stub)
    end.

%% ADR 0094: the actor display bypass to beamtalk_object_ops only fires when the
%% display selector resolves to the base Object class (i.e. the actor did NOT
%% override it). A class that defines its own displayString must have that
%% override honoured — even if it errors — rather than being silently bypassed.
%% Here the override resolves to a throwing module, so the error surfaces.
test_actor_instance_bypass_throwing_module() ->
    ok = beamtalk_test_class:ensure_counter_loaded(),

    %% Compile a stub dispatch module whose dispatch/4 always throws.
    %% Because the class declares its own displayString, the override is honoured
    %% and this throwing module IS invoked (no bypass for non-Object owners).
    Forms = [
        {attribute, 1, module, bt_test_actor_dispatch_throws_stub},
        {attribute, 2, export, [{dispatch, 4}]},
        {function, 3, dispatch, 4, [
            {clause, 3,
                [{var, 3, '_Sel'}, {var, 3, '_Args'}, {var, 3, '_Self'}, {var, 3, '_State'}], [], [
                    {call, 3, {remote, 3, {atom, 3, erlang}, {atom, 3, error}}, [
                        {atom, 3, actor_dispatch_crash}
                    ]}
                ]}
        ]}
    ],
    _ = beamtalk_test_module:load(Forms),

    {ok, Pid} = beamtalk_object_class:start_link('ActorDispatchThrowsClass', #{
        module => bt_test_actor_dispatch_throws_stub,
        superclass => none,
        instance_methods => #{
            'displayString' => #{
                block => fun(_S, [], St) -> {reply, ok, St} end, arity => 0
            }
        },
        instance_variables => []
    }),

    try
        %% Actor instance triggers the beamtalk_object_ops path, not the stub module.
        ActorSelf = #beamtalk_object{
            class = 'ActorDispatchThrowsClass',
            class_mod = bt_test_actor_dispatch_throws_stub,
            pid = self()
        },
        State = #{'$beamtalk_class' => 'ActorDispatchThrowsClass'},

        %% The class overrides displayString (MethodOwner =/= 'Object'), so the
        %% override is honoured and the throwing module surfaces a structured error.
        Result = beamtalk_dispatch:lookup(
            'displayString', [], ActorSelf, State, 'ActorDispatchThrowsClass'
        ),
        ?assertBtErrorTuple(_, _, _, Result)
    after
        gen_server:stop(Pid),
        beamtalk_test_module:unload(bt_test_actor_dispatch_throws_stub)
    end.

%% ADR 0094: a default actor (no displayString override) resolves the selector at
%% the base Object class, so the bypass to beamtalk_object_ops fires and yields the
%% kind-headed Actor(ClassName, pid) label without any self-send deadlock.
test_actor_default_displaystring_bypass() ->
    ok = beamtalk_test_class:ensure_counter_loaded(),
    ActorSelf = #beamtalk_object{
        class = 'Counter',
        class_mod = counter,
        pid = self()
    },
    State = #{'$beamtalk_class' => 'Counter', value => 0},
    Result = beamtalk_dispatch:lookup('displayString', [], ActorSelf, State, 'Counter'),
    ?assertMatch({reply, {beamtalk_string, <<"Actor(Counter, ", _/binary>>}, _}, Result).

%%% ============================================================================
%%% Additional coverage tests
%%% ============================================================================

%% Test: is_actor_instance returns false for non-actor values.
%% When Self is not a #beamtalk_object{}, displayString goes through normal dispatch.
test_non_actor_self_displaystring() ->
    ok = beamtalk_test_class:ensure_counter_loaded(),

    State = #{
        '$beamtalk_class' => 'Counter',
        'value' => 0
    },
    Self = make_ref(),

    %% Non-actor Self: displayString goes through compiled Counter dispatch,
    %% not the beamtalk_object_ops bypass path.
    Result = beamtalk_dispatch:lookup('displayString', [], Self, State, 'Counter'),
    ?assertMatch({reply, _, _}, Result).

%% Test: lookup with zero-arity method succeeds
test_lookup_zero_arity_method() ->
    ok = beamtalk_test_class:ensure_counter_loaded(),

    State = #{
        '$beamtalk_class' => 'Counter',
        'value' => 5
    },
    Self = make_ref(),

    Result = beamtalk_dispatch:lookup('getValue', [], Self, State, 'Counter'),
    ?assertMatch({reply, _, _}, Result).

%% Test: responds_to walks full hierarchy depth correctly
test_responds_to_deep_chain() ->
    ok = beamtalk_test_class:ensure_counter_loaded(),

    %% Counter -> Actor -> Object. 'class' is in Object.
    ?assert(beamtalk_dispatch:responds_to(class, 'Counter')),

    %% Counter defines increment locally
    ?assert(beamtalk_dispatch:responds_to(increment, 'Counter')),

    %% A method that doesn't exist anywhere
    ?assertNot(beamtalk_dispatch:responds_to(totallyFakeDeepMethod, 'Counter')).

%% continue_to_superclass path when the superclass is registered
%% in metadata but its class process is not in the registry. The walk
%% should surface class_not_found rather than crash.
test_continue_to_superclass_missing_registry() ->
    %% Leaf class has a module without dispatch/4, superclass points to a
    %% name that is NOT registered. invoke_method → continue_to_superclass
    %% → whereis_class/1 returns undefined → class_not_found error.
    Forms = [
        {attribute, 1, module, bt_test_nodisp_leaf},
        {attribute, 2, export, [{hello, 0}]},
        {function, 3, hello, 0, [{clause, 3, [], [], [{atom, 3, world}]}]}
    ],
    _ = beamtalk_test_module:load(Forms),

    {ok, Pid} = beamtalk_object_class:start_link('NoDispLeafClass', #{
        module => bt_test_nodisp_leaf,
        superclass => 'UnregisteredParentClass',
        instance_methods => #{
            stubMethod => #{block => fun(_S, [], St) -> {reply, ok, St} end, arity => 0}
        },
        instance_variables => []
    }),
    try
        State = #{'$beamtalk_class' => 'NoDispLeafClass'},
        Self = make_ref(),
        Result = beamtalk_dispatch:lookup(stubMethod, [], Self, State, 'NoDispLeafClass'),
        ?assertMatch({error, #beamtalk_error{kind = class_not_found}}, Result)
    after
        gen_server:stop(Pid),
        beamtalk_test_module:unload(bt_test_nodisp_leaf)
    end.

%% invoke_method with module_name=undefined continues to superclass.
%% Covers the 'undefined' branch in invoke_method which routes to
%% continue_to_superclass (line 320), and its recursive lookup (line 418)
%% when the superclass has the method.
test_invoke_method_module_undefined_continues() ->
    %% Parent class has a real module with dispatch/4 for the selector.
    %% Child class explicitly has module=undefined AND the method in its
    %% metadata → invoke_method → module_name=undefined → continue_to_superclass
    %% → find parent → invoke parent dispatch.
    ParentModule = bt_test_parent_dispatch,
    Forms = [
        {attribute, 1, module, ParentModule},
        {attribute, 2, export, [{dispatch, 4}, {has_method, 1}]},
        {function, 3, dispatch, 4, [
            {clause, 3, [{var, 3, '_Sel'}, {var, 3, '_Args'}, {var, 3, '_Self'}, {var, 3, 'State'}],
                [], [
                    {tuple, 3, [{atom, 3, reply}, {atom, 3, parent_result}, {var, 3, 'State'}]}
                ]}
        ]},
        {function, 4, has_method, 1, [
            {clause, 4, [{var, 4, '_'}], [], [{atom, 4, true}]}
        ]}
    ],
    ParentModule = beamtalk_test_module:load(Forms),

    ParentName = 'BT1981ModUndefParent',
    ChildName = 'BT1981ModUndefChild',

    {ok, ParentPid} = beamtalk_object_class:start_link(ParentName, #{
        module => ParentModule,
        superclass => none,
        instance_methods => #{
            sharedMethod => #{block => fun(_S, [], St) -> {reply, ok, St} end, arity => 0}
        },
        instance_variables => []
    }),
    {ok, ChildPid} = beamtalk_object_class:start_link(ChildName, #{
        module => undefined,
        superclass => ParentName,
        instance_methods => #{
            sharedMethod => #{block => fun(_S, [], St) -> {reply, ok, St} end, arity => 0}
        },
        instance_variables => []
    }),
    try
        State = #{'$beamtalk_class' => ChildName},
        Self = make_ref(),
        %% Lookup: child has sharedMethod → invoke_method → module_name=undefined
        %%         → continue_to_superclass → find Parent → invoke parent's dispatch.
        Result = beamtalk_dispatch:lookup(sharedMethod, [], Self, State, ChildName),
        ?assertMatch({reply, parent_result, _}, Result)
    after
        (try
            gen_server:stop(ChildPid)
        catch
            _:_ -> ok
        end),
        (try
            gen_server:stop(ParentPid)
        catch
            _:_ -> ok
        end),
        beamtalk_test_module:unload(ParentModule)
    end.

%% A module-less class holding `sel` as a runtime value fun (`fun(Self)`, ADR
%% 0038 / 0084): `lookup/5` runs it inline in the caller's process
%% (`invoke_runtime_fun/6`).
with_runtime_fun_class(ClassName, Fun, Body) ->
    {ok, Pid} = beamtalk_object_class:start_link(ClassName, #{
        module => undefined,
        superclass => none,
        instance_methods => #{runtimeSel => #{block => Fun, arity => 0}},
        instance_variables => []
    }),
    unlink(Pid),
    try
        Body(#{'$beamtalk_class' => ClassName})
    after
        beamtalk_test_class:stop(Pid)
    end.

%% A crashing runtime fun is caught and converted to a wrapped exception map
%% rather than escaping the lookup.
test_runtime_fun_raises_wrapped() ->
    with_runtime_fun_class('Bt3199RtRaise', fun(_Self) -> error(bt3199_deliberate_crash) end, fun(
        State
    ) ->
        Result = beamtalk_dispatch:lookup(runtimeSel, [], 42, State, 'Bt3199RtRaise'),
        ?assertMatch({error, #{error := #beamtalk_error{}}}, Result)
    end).

%% A `^` non-local return in flight (ADR 0041) passes through untouched: it is
%% a control-flow signal aimed at a catch further up this same call stack, not
%% a crash to report. Same tagged tuple shape
%% beamtalk_class_dispatch_test_helper:class_testNlrThrow/1 throws.
test_runtime_fun_nlr_passthrough() ->
    NlrFun = fun(_Self) -> throw({'$bt_nlr', bt3199_token, nlr_value, nlr_state}) end,
    with_runtime_fun_class('Bt3199RtNlr', NlrFun, fun(State) ->
        ?assertThrow(
            {'$bt_nlr', bt3199_token, nlr_value, nlr_state},
            beamtalk_dispatch:lookup(runtimeSel, [], 42, State, 'Bt3199RtNlr')
        )
    end).

%% A connected `Program exit: N` (ADR 0099 §3) likewise passes through rather
%% than being reported as a method failure.
test_runtime_fun_script_exit_passthrough() ->
    ExitFun = fun(_Self) -> throw({beamtalk_script_exit, 7}) end,
    with_runtime_fun_class('Bt3199RtExit', ExitFun, fun(State) ->
        ?assertThrow(
            {beamtalk_script_exit, 7},
            beamtalk_dispatch:lookup(runtimeSel, [], 42, State, 'Bt3199RtExit')
        )
    end).

%% compiled dispatch/4 returning a 3-tuple error is normalized to
%% a 2-tuple {error, Error} via the 'Other/normalize' path of invoke_method.
test_compiled_dispatch_returns_error_tuple() ->
    Forms = [
        {attribute, 1, module, bt_test_dispatch_err_stub},
        {attribute, 2, export, [{dispatch, 4}]},
        {function, 3, dispatch, 4, [
            {clause, 3, [{var, 3, '_Sel'}, {var, 3, '_Args'}, {var, 3, '_Self'}, {var, 3, 'State'}],
                [], [
                    %% Return {error, {beamtalk_error, does_not_understand, fake, sel, <<>>, <<>>, #{}}, State}
                    {tuple, 3, [
                        {atom, 3, error},
                        {tuple, 3, [
                            {atom, 3, beamtalk_error},
                            {atom, 3, does_not_understand},
                            {atom, 3, fake_class},
                            {atom, 3, fake_sel},
                            {bin, 3, []},
                            {bin, 3, []},
                            {map, 3, []}
                        ]},
                        {var, 3, 'State'}
                    ]}
                ]}
        ]}
    ],
    _ = beamtalk_test_module:load(Forms),

    {ok, Pid} = beamtalk_object_class:start_link('DispatchErrTupleClass', #{
        module => bt_test_dispatch_err_stub,
        superclass => none,
        instance_methods => #{
            errMethod => #{block => fun(_S, [], St) -> {reply, ok, St} end, arity => 0}
        },
        instance_variables => []
    }),
    try
        State = #{'$beamtalk_class' => 'DispatchErrTupleClass'},
        Self = make_ref(),
        Result = beamtalk_dispatch:lookup(errMethod, [], Self, State, 'DispatchErrTupleClass'),
        %% Normalized to 2-tuple; the resolved owner's answered error is a
        %% raise (a wrapped map), never the walk's own miss (BT-4593).
        ?assertBtErrorTuple(does_not_understand, _, _, Result),
        ?assertEqual(2, tuple_size(Result))
    after
        gen_server:stop(Pid),
        beamtalk_test_module:unload(bt_test_dispatch_err_stub)
    end.

%% Test: super from a class with no superclass returns DNU (not crash)
test_super_no_superclass() ->
    {ok, Pid} = beamtalk_object_class:start_link('RootTestClass', #{
        superclass => none,
        instance_methods => #{
            localOnly => #{block => fun(_S, [], St) -> {reply, ok, St} end, arity => 0}
        },
        instance_variables => []
    }),

    State = #{'$beamtalk_class' => 'RootTestClass'},
    Self = make_ref(),

    try
        Result = beamtalk_dispatch:super(localOnly, [], Self, State, 'RootTestClass'),
        ?assertMatch({error, #beamtalk_error{kind = does_not_understand}}, Result)
    after
        gen_server:stop(Pid)
    end.

%%% ============================================================================
%%% chain walk per-node probe cost regression
%%% ============================================================================

-doc """
Regression test: `compute_step/2`'s per-node probe must
answer "does *this exact class* define `Selector`", never "does this class
or any ancestor" — otherwise every level's `dispatch/4` re-entry via
`super/5` repeats the (already inflated) probe cost of the level above it,
turning the documented ~O(depth) hierarchy walk into O(depth²) for the
common unoverridden-selector case.

Builds a chain of `Depth` compiled stub classes mirroring real actor codegen
(`SuperclassDelegation::Dynamic`): each class's `has_method/1`
delegates to its superclass dynamically via `beamtalk_dispatch:responds_to/2`
(so a `respondsTo:`-facing caller still sees a hot-reloaded ancestor
immediately), while `has_method_local/1` never delegates — only
the class actually defining the selector answers `true`. Only the deepest
class in the chain defines `bt3482DeepMethod` locally.

Traces `beamtalk_object_class:has_method_local/2` and `has_method/2` across
one `beamtalk_dispatch:lookup/5` call for the inherited selector and asserts:
- `has_method_local/2` is called exactly `Depth` times — one per hierarchy
  level, the O(depth) contract `compute_step/2` is supposed to uphold.
- `has_method/2` (the dynamic-delegating fallback) is never called at all —
  confirming the per-node probe doesn't fall back to that eager/delegating
  form.
""".
test_class_chain_step_probe_cost_is_linear_in_depth() ->
    Depth = 6,
    Chain = bt3482_build_chain(Depth),
    #{names := Names} = Chain,
    try
        LeafClass = hd(Names),
        State = #{'$beamtalk_class' => LeafClass},
        Self = make_ref(),
        TestPid = self(),

        %% A process can't be its own call tracer (self-traced call events
        %% are never delivered) — run the lookup in a worker and trace that
        %% worker instead, mirroring
        %% beamtalk_behaviour_intrinsics_rename_to_tests's Worker/{tracer, Self} pattern.
        Worker = spawn(fun() ->
            receive
                go ->
                    R = beamtalk_dispatch:lookup(bt3482DeepMethod, [], Self, State, LeafClass),
                    TestPid ! {bt3482_result, R}
            end
        end),
        1 = erlang:trace(Worker, true, [call, {tracer, TestPid}]),
        1 = erlang:trace_pattern({beamtalk_object_class, has_method_local, 2}, true, [global]),
        1 = erlang:trace_pattern({beamtalk_object_class, has_method, 2}, true, [global]),

        Worker ! go,
        Result =
            begin
                ?awaitMessage({bt3482_result, R}),
                R
            end,

        _ = erlang:trace_pattern({beamtalk_object_class, has_method_local, 2}, false, [global]),
        _ = erlang:trace_pattern({beamtalk_object_class, has_method, 2}, false, [global]),
        (try
            erlang:trace(Worker, false, [call])
        catch
            error:badarg -> ok
        end),

        Calls = bt3482_drain_trace_calls(),
        LocalProbeCount = length([1 || {has_method_local, 2} <- Calls]),
        DynamicProbeCount = length([1 || {has_method, 2} <- Calls]),

        ?assertMatch({reply, bt3482_deep_result, _}, Result),
        ?assertEqual(Depth, LocalProbeCount),
        ?assertEqual(0, DynamicProbeCount)
    after
        bt3482_teardown_chain(Chain)
    end.

%% Builds a Depth-long chain of compiled stub classes 'Bt3482Class1' (leaf) ..
%% 'Bt3482ClassDepth' (root, superclass none). Only the root class defines
%% `bt3482DeepMethod` — every other class's dispatch/4 falls through to
%% `beamtalk_dispatch:super/5` for any other selector, exactly like real
%% codegen's default dispatch case (`generate_dispatch_default_case`).
-spec bt3482_build_chain(pos_integer()) -> #{names := [atom()], mods := [atom()]}.
bt3482_build_chain(Depth) ->
    % elp:fixme W0023 intentional atom creation
    Names = [list_to_atom("Bt3482Class" ++ integer_to_list(I)) || I <- lists:seq(1, Depth)],
    % elp:fixme W0023 intentional atom creation
    Mods = [
        list_to_atom("bt3482_class" ++ integer_to_list(I) ++ "_stub")
     || I <- lists:seq(1, Depth)
    ],
    lists:foreach(
        fun(I) -> bt3482_start_class(I, Depth, Names, Mods) end,
        lists:seq(1, Depth)
    ),
    #{names => Names, mods => Mods}.

bt3482_start_class(I, Depth, Names, Mods) ->
    ClassName = lists:nth(I, Names),
    ModName = lists:nth(I, Mods),
    IsDefiner = I =:= Depth,
    Superclass =
        case I of
            Depth -> none;
            _ -> lists:nth(I + 1, Names)
        end,
    Forms = bt3482_stub_forms(ModName, ClassName, Superclass, IsDefiner),
    ModName = beamtalk_test_module:load(Forms),
    {ok, _Pid} = beamtalk_object_class:start_link(ClassName, #{
        module => ModName,
        superclass => Superclass,
        instance_methods => #{},
        instance_variables => []
    }).

%% Abstract forms for one stub class module. `IsDefiner` classes handle
%% `bt3482DeepMethod` directly and short-circuit both `has_method/1` and
%% `has_method_local/1` to true for it; every other class delegates
%% `has_method/1` dynamically to `Superclass` (mirroring
%% SuperclassDelegation::Dynamic) but `has_method_local/1` never delegates.
bt3482_stub_forms(ModName, ClassName, Superclass, IsDefiner) ->
    DispatchClauses =
        case IsDefiner of
            true ->
                [
                    {clause, 3,
                        [
                            {atom, 3, bt3482DeepMethod},
                            {var, 3, '_Args'},
                            {var, 3, '_Self'},
                            {var, 3, 'State'}
                        ],
                        [], [
                            {tuple, 3, [
                                {atom, 3, reply}, {atom, 3, bt3482_deep_result}, {var, 3, 'State'}
                            ]}
                        ]},
                    bt3482_default_dispatch_clause(ClassName)
                ];
            false ->
                [bt3482_default_dispatch_clause(ClassName)]
        end,
    HasMethodClauses =
        case IsDefiner of
            true ->
                [
                    {clause, 4, [{atom, 4, bt3482DeepMethod}], [], [{atom, 4, true}]},
                    {clause, 4, [{var, 4, '_'}], [], [{atom, 4, false}]}
                ];
            false ->
                [
                    {clause, 4, [{var, 4, 'Selector'}], [], [
                        {call, 4, {remote, 4, {atom, 4, beamtalk_dispatch}, {atom, 4, responds_to}},
                            [
                                {var, 4, 'Selector'}, {atom, 4, Superclass}
                            ]}
                    ]}
                ]
        end,
    HasMethodLocalClauses =
        case IsDefiner of
            true ->
                [
                    {clause, 5, [{atom, 5, bt3482DeepMethod}], [], [{atom, 5, true}]},
                    {clause, 5, [{var, 5, '_'}], [], [{atom, 5, false}]}
                ];
            false ->
                [{clause, 5, [{var, 5, '_Selector'}], [], [{atom, 5, false}]}]
        end,
    [
        {attribute, 1, module, ModName},
        {attribute, 2, export, [{dispatch, 4}, {has_method, 1}, {has_method_local, 1}]},
        {function, 3, dispatch, 4, DispatchClauses},
        {function, 4, has_method, 1, HasMethodClauses},
        {function, 5, has_method_local, 1, HasMethodLocalClauses}
    ].

%% dispatch(Selector, Args, Self, State) ->
%%     beamtalk_dispatch:super(Selector, Args, Self, State, ClassName).
bt3482_default_dispatch_clause(ClassName) ->
    {clause, 3, [{var, 3, 'Selector'}, {var, 3, 'Args'}, {var, 3, 'Self'}, {var, 3, 'State'}], [], [
            {call, 3, {remote, 3, {atom, 3, beamtalk_dispatch}, {atom, 3, super}}, [
                {var, 3, 'Selector'},
                {var, 3, 'Args'},
                {var, 3, 'Self'},
                {var, 3, 'State'},
                {atom, 3, ClassName}
            ]}
        ]}.

bt3482_teardown_chain(#{names := Names, mods := Mods}) ->
    lists:foreach(
        fun(ClassName) ->
            case beamtalk_class_registry:whereis_class(ClassName) of
                undefined ->
                    ok;
                Pid ->
                    (try
                        gen_server:stop(Pid)
                    catch
                        _:_ -> ok
                    end)
            end
        end,
        Names
    ),
    lists:foreach(
        fun(ModName) ->
            beamtalk_test_module:unload(ModName)
        end,
        Mods
    ).

%% Drains this process's mailbox of {trace, _, call, {beamtalk_object_class, F, Args}}
%% messages into a [{F, Arity}] list, in call order.
bt3482_drain_trace_calls() ->
    bt3482_drain_trace_calls([]).

bt3482_drain_trace_calls(Acc) ->
    receive
        {trace, _Pid, call, {beamtalk_object_class, F, Args}} ->
            bt3482_drain_trace_calls([{F, length(Args)} | Acc])
    after 0 ->
        lists:reverse(Acc)
    end.

%%% ============================================================================
%%% Defining-method cache
%%% ============================================================================

%% A warm inherited lookup serves the cached owner without touching the
%% hierarchy: zero `has_method_local/2` probes. The cold/warm timings are
%% informational (no timing assertion — CI load would flake it); the probe
%% count is the regression pin.
test_cached_lookup_skips_walk() ->
    Depth = 3,
    Chain = bt3482_build_chain(Depth),
    #{names := Names, mods := Mods} = Chain,
    beamtalk_class_derived_cache:invalidate(),
    try
        Leaf = hd(Names),
        Base = lists:last(Names),
        BaseMod = lists:last(Mods),
        State = #{'$beamtalk_class' => Leaf},
        Self = make_ref(),

        ColdStart = erlang:monotonic_time(microsecond),
        Cold = beamtalk_dispatch:lookup(bt3482DeepMethod, [], Self, State, Leaf),
        ColdEnd = erlang:monotonic_time(microsecond),
        ?assertMatch({reply, bt3482_deep_result, _}, Cold),
        [{_, _, {owner, Base, BaseMod}}] = derived_row({defining_method, Leaf, bt3482DeepMethod}),

        %% Warm average over many iterations, untraced.
        WarmStart = erlang:monotonic_time(microsecond),
        WarmAvg = defmethod_warm_avg(1000, Leaf, Self, State),
        WarmEnd = erlang:monotonic_time(microsecond),
        ?debugFmt(
            "defining-method cache: cold=~pus warm_avg=~.2fμs/lookup (~pus wall)",
            [ColdEnd - ColdStart, WarmAvg, WarmEnd - WarmStart]
        ),

        %% One traced warm lookup in a worker (a process cannot trace
        %% itself): the same answer with no hierarchy probes at all.
        TestPid = self(),
        Worker = spawn(fun() ->
            receive
                go ->
                    R = beamtalk_dispatch:lookup(bt3482DeepMethod, [], Self, State, Leaf),
                    TestPid ! {defmethod_warm_result, R}
            end
        end),
        1 = erlang:trace(Worker, true, [call, {tracer, TestPid}]),
        1 = erlang:trace_pattern({beamtalk_object_class, has_method_local, 2}, true, [global]),
        1 = erlang:trace_pattern({beamtalk_object_class, has_method, 2}, true, [global]),
        Worker ! go,
        Warm =
            begin
                ?awaitMessage({defmethod_warm_result, R}),
                R
            end,
        _ = erlang:trace_pattern({beamtalk_object_class, has_method_local, 2}, false, [global]),
        _ = erlang:trace_pattern({beamtalk_object_class, has_method, 2}, false, [global]),
        (try
            erlang:trace(Worker, false, [call])
        catch
            error:badarg -> ok
        end),
        Calls = bt3482_drain_trace_calls(),
        ?assertMatch({reply, bt3482_deep_result, _}, Warm),
        ?assertEqual(0, length([1 || {has_method_local, 2} <- Calls])),
        ?assertEqual(0, length([1 || {has_method, 2} <- Calls]))
    after
        bt3482_teardown_chain(Chain)
    end.

defmethod_warm_avg(0, _Leaf, _Self, _State) ->
    0.0;
defmethod_warm_avg(N, Leaf, Self, State) ->
    Start = erlang:monotonic_time(microsecond),
    lists:foreach(
        fun(_) -> beamtalk_dispatch:lookup(bt3482DeepMethod, [], Self, State, Leaf) end,
        lists:seq(1, N)
    ),
    End = erlang:monotonic_time(microsecond),
    (End - Start) / N.

%% A hot patch shadowing a cached hit changes resolution: the patch
%% flushes the base row and the next lookup re-resolves to the patching
%% class. The answer stays the deep result either way (the stub default
%% clause delegates via `super/5`), so the row flip is the proof — a
%% stale cache would keep serving the base row.
test_hot_patch_invalidates_cached_owner() ->
    Chain = bt3482_build_chain(3),
    #{names := [Leaf, Mid, Base], mods := [_, MidMod, _]} = Chain,
    beamtalk_class_derived_cache:invalidate(),
    try
        State = #{'$beamtalk_class' => Leaf},
        Self = make_ref(),
        ?assertMatch(
            {reply, bt3482_deep_result, _},
            beamtalk_dispatch:lookup(bt3482DeepMethod, [], Self, State, Leaf)
        ),
        [{_, _, {owner, Base, _}}] = derived_row({defining_method, Leaf, bt3482DeepMethod}),
        MidPid = beamtalk_class_registry:whereis_class(Mid),
        ?assertNotEqual(undefined, MidPid),
        ok = beamtalk_test_class_row:install_instance_fun(
            MidPid, bt3482DeepMethod, fun(_S, [], St) -> {reply, patched, St} end
        ),
        ?assertEqual(
            [],
            derived_row({defining_method, Leaf, bt3482DeepMethod})
        ),
        ?assertMatch(
            {reply, bt3482_deep_result, _},
            beamtalk_dispatch:lookup(bt3482DeepMethod, [], Self, State, Leaf)
        ),
        [{_, _, {owner, Mid, MidMod}}] = derived_row({defining_method, Leaf, bt3482DeepMethod})
    after
        bt3482_teardown_chain(Chain)
    end.

%% Killing past the restart budget gives up without a metadata write;
%% the monitor flushes on the give-up branch. Uses the real Counter
%% (stubs cannot restart): each kill awaits the new pid so all four
%% crashes land inside the window, then the fourth leaves it dead.
test_kill_budget_exhausted_flushes_cache() ->
    ok = beamtalk_test_class:ensure_counter_loaded(),
    beamtalk_class_derived_cache:invalidate(),
    State = #{'$beamtalk_class' => 'Counter', 'value' => 0},
    Self = make_ref(),
    ?assertMatch(
        {reply, _, _}, beamtalk_dispatch:lookup(increment, [], Self, State, 'Counter')
    ),
    [{_, _, {owner, 'Counter', _}}] = derived_row({defining_method, 'Counter', increment}),
    try
        P0 = beamtalk_class_registry:whereis_class('Counter'),
        %% BT-5845: the budget counts every Counter crash in the window,
        %% including earlier tests' and a previous run's (give-up keeps the
        %% history). Start from an empty history so the first three kills
        %% are sure to restart.
        reset_restart_budget('Counter', P0),
        P1 = defmethod_kill_wait_new('Counter', P0),
        P2 = defmethod_kill_wait_new('Counter', P1),
        P3 = defmethod_kill_wait_new('Counter', P2),
        %% Each restart re-registers Counter, which flushes the cache; warm
        %% the row again so only the give-up branch can be what empties it.
        ?assertMatch(
            {reply, _, _}, beamtalk_dispatch:lookup(increment, [], Self, State, 'Counter')
        ),
        [{_, _, {owner, 'Counter', _}}] = derived_row({defining_method, 'Counter', increment}),
        exit(P3, kill),
        %% Budget is 3 restarts per window: the fourth DOWN gives up.
        %% Restarts land in milliseconds, so 300ms of continued absence
        %% proves give-up rather than a slow restart.
        defmethod_await_gone('Counter'),
        %% sleep: asserts nothing happens within a window (class 4)
        timer:sleep(300),
        ?assertEqual(undefined, beamtalk_class_registry:whereis_class('Counter')),
        ?assertEqual(
            [],
            derived_row({defining_method, 'Counter', increment})
        ),
        ?assertMatch(
            {error, #beamtalk_error{kind = class_not_found}},
            beamtalk_dispatch:lookup(increment, [], Self, State, 'Counter')
        )
    after
        ok = beamtalk_test_class:ensure_counter_loaded(),
        %% Leave no spent budget behind for the next test that kills Counter.
        reset_restart_budget('Counter', beamtalk_class_registry:whereis_class('Counter'))
    end.

%% Purging the cached owner's module out from under it: the export guard
%% fails, the lookup recomputes past the owner, and the answer matches a
%% fresh walk (DNU). The module is reloaded before teardown so the stops
%% and purges there see a live module.
test_purged_module_recomputes_past_owner() ->
    Chain = bt3482_build_chain(3),
    #{names := [Leaf | _] = Names, mods := Mods} = Chain,
    BaseMod = lists:last(Mods),
    Base = lists:last(Names),
    beamtalk_class_derived_cache:invalidate(),
    try
        State = #{'$beamtalk_class' => Leaf},
        Self = make_ref(),
        ?assertMatch(
            {reply, bt3482_deep_result, _},
            beamtalk_dispatch:lookup(bt3482DeepMethod, [], Self, State, Leaf)
        ),
        beamtalk_test_module:unload(BaseMod),
        ?assertNot(erlang:function_exported(BaseMod, dispatch, 4)),
        %% Twice: the guarded-stale row recomputes (correctly) every time.
        ?assertMatch(
            {error, #beamtalk_error{kind = does_not_understand}},
            beamtalk_dispatch:lookup(bt3482DeepMethod, [], Self, State, Leaf)
        ),
        ?assertMatch(
            {error, #beamtalk_error{kind = does_not_understand}},
            beamtalk_dispatch:lookup(bt3482DeepMethod, [], Self, State, Leaf)
        )
    after
        %% Reload from recompiled forms (stubs have no beam file, so
        %% `get_object_code` cannot fetch the binary) before teardown.
        (try
            Forms = bt3482_stub_forms(BaseMod, Base, none, true),
            BaseMod = beamtalk_test_module:load(Forms)
        catch
            _:_ -> error
        end),
        bt3482_teardown_chain(Chain)
    end.

%% Cached and walked resolution agree through skips: a module-less mid
%% chain class claims the method via published instance methods but has
%% no dispatchable module, so both paths must skip it to the base and
%% agree on the owner and the answer.
test_cached_and_walked_agree_through_skips() ->
    BaseChain = bt3482_build_chain(1),
    #{names := [Base]} = BaseChain,
    beamtalk_class_derived_cache:invalidate(),
    MidFun = fun(_S, [], St) -> {reply, mid_claim, St} end,
    {ok, _} = beamtalk_object_class:start_link('DifSkipMid', #{
        superclass => Base,
        instance_methods => #{bt3482DeepMethod => #{block => MidFun, arity => 0}},
        instance_variables => []
    }),
    {ok, _} = beamtalk_object_class:start_link('DifSkipLeaf', #{
        superclass => 'DifSkipMid',
        instance_methods => #{},
        instance_variables => []
    }),
    try
        State = #{'$beamtalk_class' => 'DifSkipLeaf'},
        Self = make_ref(),
        Cold = beamtalk_dispatch:lookup(bt3482DeepMethod, [], Self, State, 'DifSkipLeaf'),
        ?assertMatch({reply, bt3482_deep_result, _}, Cold),
        [{_, _, {owner, Base, _}}] = derived_row(
            {defining_method, 'DifSkipLeaf', bt3482DeepMethod}
        ),
        ?assertEqual(
            Cold, beamtalk_dispatch:lookup(bt3482DeepMethod, [], Self, State, 'DifSkipLeaf')
        )
    after
        defmethod_stop_quietly('DifSkipLeaf'),
        defmethod_stop_quietly('DifSkipMid'),
        bt3482_teardown_chain(BaseChain)
    end.

%% Misses are never cached: a hundred DNU sends leave no row for the key
%% (this is the table's memory bound — hits only).
test_misses_never_cache_rows() ->
    ok = beamtalk_test_class:ensure_counter_loaded(),
    beamtalk_class_derived_cache:invalidate(),
    State = #{'$beamtalk_class' => 'Counter', 'value' => 0},
    Self = make_ref(),
    Results = [
        beamtalk_dispatch:lookup(freshMiss4109, [], Self, State, 'Counter')
     || _ <- lists:seq(1, 100)
    ],
    ?assert(
        lists:all(
            fun
                ({error, _}) -> true;
                (_) -> false
            end,
            Results
        )
    ),
    ?assertEqual(
        [],
        derived_row({defining_method, 'Counter', freshMiss4109})
    ).

%% Reparenting under a chain that lacks the selector flushes the warm
%% owner: the next lookup re-resolves (here, to a DNU that caches
%% nothing) instead of serving the stale row.
test_reparent_invalidates_cached_owner() ->
    Chain = bt3482_build_chain(3),
    #{names := [Leaf | _], mods := [LeafMod | _]} = Chain,
    {ok, _} = beamtalk_object_class:start_link('DifOrphanParent', #{
        superclass => none,
        instance_methods => #{},
        instance_variables => []
    }),
    beamtalk_class_derived_cache:invalidate(),
    try
        State = #{'$beamtalk_class' => Leaf},
        Self = make_ref(),
        ?assertMatch(
            {reply, bt3482_deep_result, _},
            beamtalk_dispatch:lookup(bt3482DeepMethod, [], Self, State, Leaf)
        ),
        ?assertMatch(
            [{_, _, {owner, _, _}}],
            derived_row({defining_method, Leaf, bt3482DeepMethod})
        ),
        %% update_class sources superclass from module meta rather than the
        %% info map, so metadata-less stubs cannot reparent through it; merge
        %% the identity row directly, as the reload path does.
        {ok, LeafMod, LeafSels} = beamtalk_class_metadata:lookup_methods(Leaf),
        beamtalk_test_class_row:merge_identity(
            Leaf, LeafMod, LeafSels, 'DifOrphanParent', false
        ),
        ?assertEqual(
            [],
            derived_row({defining_method, Leaf, bt3482DeepMethod})
        ),
        ?assertMatch(
            {error, #beamtalk_error{kind = does_not_understand}},
            beamtalk_dispatch:lookup(bt3482DeepMethod, [], Self, State, Leaf)
        )
    after
        defmethod_stop_quietly('DifOrphanParent'),
        bt3482_teardown_chain(Chain)
    end.

defmethod_stop_quietly(ClassName) ->
    case beamtalk_class_registry:whereis_class(ClassName) of
        undefined ->
            ok;
        Pid ->
            (try
                gen_server:stop(Pid)
            catch
                _:_ -> ok
            end)
    end.

defmethod_kill_wait_new(ClassName, OldPid) ->
    exit(OldPid, kill),
    ok = beamtalk_test_wait:until(fun() ->
        case beamtalk_class_registry:whereis_class(ClassName) of
            NewPid when is_pid(NewPid), NewPid =/= OldPid -> true;
            _ -> false
        end
    end),
    NewPid = beamtalk_class_registry:whereis_class(ClassName),
    %% The monitor watches a restarted pid through a cast to itself: wait
    %% until the monitor is in place, or the next kill can overtake it.
    ok = beamtalk_test_wait:monitored_by(NewPid, beamtalk_class_monitor),
    NewPid.

%% Drop ClassName's crash history in the class monitor and keep watching
%% Pid. `unwatch/1` is the only API that clears history, and it also
%% demonitors, so the live pid is watched again straight away; the wait
%% makes sure the monitor is in place (and Pid still alive) before a kill.
%% With no live pid (a failed test's clean-up) only the history is dropped.
reset_restart_budget(ClassName, Pid) when is_pid(Pid) ->
    ok = beamtalk_class_monitor:unwatch(ClassName),
    ok = beamtalk_class_monitor:watch(ClassName, Pid),
    ok = beamtalk_test_wait:monitored_by(Pid, beamtalk_class_monitor);
reset_restart_budget(ClassName, undefined) ->
    ok = beamtalk_class_monitor:unwatch(ClassName).

defmethod_await_gone(ClassName) ->
    beamtalk_test_wait:until(fun() ->
        beamtalk_class_registry:whereis_class(ClassName) =:= undefined
    end).

%% A `super` send warms the entry keyed by the class the walk starts at —
%% the same entry a direct send to that class would use — and warms
%% nothing for the class it skips.
test_super_send_warms_shared_entry() ->
    Chain = bt3482_build_chain(3),
    #{names := [Leaf, Mid | _]} = Chain,
    beamtalk_class_derived_cache:invalidate(),
    try
        State = #{'$beamtalk_class' => Leaf},
        Self = make_ref(),
        ?assertMatch(
            {reply, bt3482_deep_result, _},
            beamtalk_dispatch:super(bt3482DeepMethod, [], Self, State, Leaf)
        ),
        [{_, _, {owner, _, _}}] = derived_row({defining_method, Mid, bt3482DeepMethod}),
        ?assertEqual(
            [],
            derived_row({defining_method, Leaf, bt3482DeepMethod})
        )
    after
        bt3482_teardown_chain(Chain)
    end.

%%% ============================================================================
%%% BT-4280: inherited_target/2
%%% ============================================================================

%% `decrement` is defined on Counter (a compiled actor class, so its meta
%% carries `threads_actor_state`) and inherited by LoggingCounter: the verdict
%% is the direct call, and the second ask is a cache hit (the row is present
%% and answers without recomputing).
test_inherited_target_compiled() ->
    ok = beamtalk_test_class:ensure_counter_loaded(),
    ok = beamtalk_test_class:ensure_fixture_loaded('LoggingCounter', 'bt@logging_counter'),
    beamtalk_class_derived_cache:invalidate(),
    ?assertEqual(
        {compiled, 'Counter', 'bt@counter'},
        beamtalk_dispatch:inherited_target('LoggingCounter', decrement)
    ),
    [{_, _, {compiled, 'Counter', 'bt@counter'}}] = derived_row(
        {inherited_target, 'LoggingCounter', decrement}
    ),
    ?assertEqual(
        {compiled, 'Counter', 'bt@counter'},
        beamtalk_dispatch:inherited_target('LoggingCounter', decrement)
    ).

%% BT-4995: the three Actor methods an actor start dispatches are answered
%% `compiled` (the arm calls `invoke_resolved/6`); every other Actor intrinsic
%% keeps the `value` verdict, which an actor's arm treats as `slow`. The test
%% reads `actor.bt` so the names in `state_free_actor_intrinsic/3` cannot drift
%% from the source: each must be a sealed `@intrinsic` of `Actor`, or the
%% `terminate:` method whose body is `nil`.
test_inherited_target_actor_intrinsics() ->
    ok = beamtalk_test_class:ensure_counter_loaded(),
    ok = beamtalk_test_class:ensure_fixture_loaded('LoggingCounter', 'bt@logging_counter'),
    beamtalk_class_derived_cache:invalidate(),
    Direct = {compiled, 'Actor', 'bt@stdlib@actor'},
    Value = {value, 'Actor', 'bt@stdlib@actor'},
    lists:foreach(
        fun(Selector) ->
            ?assertEqual(Direct, beamtalk_dispatch:inherited_target('LoggingCounter', Selector))
        end,
        ['continueWith:', 'stopWith:', 'terminate:']
    ),
    lists:foreach(
        fun(Selector) ->
            ?assertEqual(Value, beamtalk_dispatch:inherited_target('LoggingCounter', Selector))
        end,
        [
            'continueWith:withArguments:',
            'stopWith:timeout:',
            'onExit:',
            monitor,
            delegate,
            stop,
            pid
        ]
    ),
    Root = filename:join(lists:duplicate(4, "..")),
    ActorBt = filename:join([filename:dirname(?FILE), Root, "stdlib", "src", "actor.bt"]),
    {ok, Src} = file:read_file(ActorBt),
    ?assertMatch(
        {match, _},
        re:run(
            Src,
            <<"sealed continueWith: selector :: Symbol -> Symbol =>\\s+@intrinsic \"actorContinueWith\"">>
        )
    ),
    ?assertMatch(
        {match, _},
        re:run(
            Src, <<"sealed stopWith: reason :: Object -> Symbol => @intrinsic \"actorStopWith\"">>
        )
    ),
    ?assertMatch(
        {match, _},
        re:run(Src, <<"\n  terminate: _reason :: Object -> Nil => nil\n">>)
    ).

%% BT-4280: `printString` resolves to Object, an owner without the actor-State
%% flag, so the verdict is not `compiled`. (BT-4260: it is Object's `value`
%% verdict, which an actor's `dispatch/4` arm treats as `slow`.)
test_inherited_target_object_owned_slow() ->
    ok = beamtalk_test_class:ensure_counter_loaded(),
    ok = beamtalk_test_class:ensure_fixture_loaded('LoggingCounter', 'bt@logging_counter'),
    beamtalk_class_derived_cache:invalidate(),
    ?assertEqual(
        {value, 'Object', 'bt@stdlib@object'},
        beamtalk_dispatch:inherited_target('LoggingCounter', printString)
    ),
    ?assertEqual(slow, beamtalk_dispatch:inherited_target('LoggingCounter', bt4280NoSuchSelector)).

%% BT-4260: `isKindOf:` sent to a String is Object's own method; every class
%% between (Binary, Collection, Value) has a local probe that answers false, so
%% the owner is Object and the verdict is its state-less `dispatch/3`. The
%% second ask is a cache hit. A selector nobody defines answers `slow`.
test_inherited_target_value_owner() ->
    beamtalk_class_derived_cache:invalidate(),
    Object = {value, 'Object', 'bt@stdlib@object'},
    ?assertEqual(Object, beamtalk_dispatch:inherited_target('String', 'isKindOf:')),
    ?assertMatch(
        [{_, _, Object}],
        derived_row({inherited_target, 'String', 'isKindOf:'})
    ),
    ?assertEqual(Object, beamtalk_dispatch:inherited_target('String', 'isKindOf:')),
    ?assertEqual(Object, beamtalk_dispatch:inherited_target('Integer', 'isKindOf:')),
    ?assertEqual(slow, beamtalk_dispatch:inherited_target('String', bt4260NoSuchSelector)).

test_inherited_target_unregistered() ->
    beamtalk_class_derived_cache:invalidate(),
    ?assertEqual(slow, beamtalk_dispatch:inherited_target('Bt4280NoSuchClass', anything)),
    ?assertEqual(
        [],
        derived_row({inherited_target, 'Bt4280NoSuchClass', anything})
    ).
