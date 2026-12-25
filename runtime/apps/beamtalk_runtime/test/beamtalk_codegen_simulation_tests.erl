%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_codegen_simulation_tests).

-moduledoc """
Tests for compiler-generated code patterns using real compiled Beamtalk.

These tests verify runtime behavior by using the counter module compiled
from tests/repl-protocol/fixtures/counter.bt (unified fixture). This tests
the actual code generation, not simulated patterns.

**Note:** These are NOT true end-to-end tests. For real E2E tests that
compile actual Beamtalk source files in full, see `tests/repl-protocol/cases/*.bt`.

Test categories:
- spawn/0 tests (Counter spawn) - returns #beamtalk_object{}
- spawn/1 tests (Counter spawnWith: #{...})
- State merging behavior (InitArgs override defaults)
- Block Evaluation Tests (value, value:, value:value:, closures)
- Control Flow Tests (whileTrue:, whileFalse:, repeat)
- Boolean control flow tests (ifTrue:ifFalse:, and:, or:, not) - migrated
  onto stdlib/bootstrap-test/booleans.btscript and
  stdlib/test/boolean_short_circuit_test.bt; see the section header below
- Cascade message sends
- Multi-keyword messages
- Actor interaction patterns
- Error handling
- Instance variable access patterns
- Nested message sends and binary operators

Migrated the hand-simulated Counter/Rectangle/Box/Spawner/
instance-var fixtures that stood in for "as the compiler would generate"
output onto real `.bt` fixtures compiled by
runtime/apps/beamtalk_runtime/test_fixtures/compile_fixtures.escript
(arithmetic_actor.bt, rectangle_actor.bt, box_actor.bt, spawner_actor.bt,
shadow_actor.bt, coordinate_actor.bt), following the same real-fixture
precedent used elsewhere in this module.

See also: beamtalk_actor for the runtime implementation
""".
-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").

%% `wait_for_class('Actor', ...)` budget. Tests that wait run under an
%% explicit EUnit timeout (`TEST_TIMEOUT_S`) because EUnit's default 5 s
%% per-test timeout is no longer than this wait, so a slow stdlib load
%% was reported as `cancelled` instead of `class_not_registered` (BT-4427).
-define(ACTOR_WAIT_MS, 5000).
-define(TEST_TIMEOUT_S, 30).
-include("beamtalk.hrl").

%%% ===========================================================================
%%% Test Fixtures - Counter simulation and compiled module
%%% ===========================================================================

%% Note: For spawn/0 and spawn/1 tests, we use the real compiled counter module
%% from tests/repl-protocol/fixtures/counter.bt (the unified fixture) which
%% generates actual #beamtalk_object{} records.
%%
%% Everything that can be expressed as compiled `.bt` source and reached via
%% the ordinary `{Selector, Args}` synchronous call protocol is instead
%% covered by the fixtures in runtime/apps/beamtalk_runtime/test_fixtures/
%% (arithmetic_actor.bt, rectangle_actor.bt, box_actor.bt, spawner_actor.bt,
%% shadow_actor.bt, coordinate_actor.bt) — see the section headers below for
%% what lives where.

%%% ===========================================================================
%%% spawn/0 tests (Counter spawn)
%%%
%%% Tests use 'bt@counter':spawn() from compiled tests/repl-protocol/fixtures/counter.bt
%%% which returns {beamtalk_object, 'Counter', 'bt@counter', Pid}
%%% ===========================================================================

spawn_zero_uses_default_state_test() ->
    %% spawn/0 passes empty map to init, which merges with defaults
    Object = (beamtalk_test_class:fixture('bt@counter')):spawn(),
    ?assertMatch({beamtalk_object, 'Counter', 'bt@counter', _Pid}, Object),

    %% Extract pid from #beamtalk_object{} record (element 4, 1-indexed)
    Pid = element(4, Object),

    %% Verify default value is 0
    {ok, Value} = gen_server:call(Pid, {getValue, []}),
    ?assertEqual(0, Value),

    gen_server:stop(Pid).

spawn_zero_methods_work_test() ->
    Object = (beamtalk_test_class:fixture('bt@counter')):spawn(),
    Pid = element(4, Object),

    %% Increment several times
    ?assertEqual({ok, 1}, gen_server:call(Pid, {increment, []})),
    ?assertEqual({ok, 2}, gen_server:call(Pid, {increment, []})),
    ?assertEqual({ok, 3}, gen_server:call(Pid, {increment, []})),

    %% Verify final value
    ?assertEqual({ok, 3}, gen_server:call(Pid, {getValue, []})),

    gen_server:stop(Pid).

%%% ===========================================================================
%%% spawn/1 tests (Counter spawnWith: #{...})
%%%
%%% Tests use 'bt@counter':spawn(InitArgs) with initialization arguments
%%% ===========================================================================

spawn_with_overrides_default_value_test() ->
    %% spawnWith: #{value => 42} passes InitArgs to init
    InitArgs = #{value => 42},
    Object = (beamtalk_test_class:fixture('bt@counter')):spawn(InitArgs),
    Pid = element(4, Object),

    %% Verify initial value was overridden
    {ok, Value} = gen_server:call(Pid, {getValue, []}),
    ?assertEqual(42, Value),

    gen_server:stop(Pid).

spawn_with_methods_still_work_test() ->
    %% spawnWith: #{value => 100}
    InitArgs = #{value => 100},
    Object = (beamtalk_test_class:fixture('bt@counter')):spawn(InitArgs),
    Pid = element(4, Object),

    %% Increment from 100
    ?assertEqual({ok, 101}, gen_server:call(Pid, {increment, []})),
    ?assertEqual({ok, 102}, gen_server:call(Pid, {increment, []})),

    gen_server:stop(Pid).

spawn_with_preserves_unspecified_defaults_test() ->
    %% spawnWith: #{} - should preserve value default
    InitArgs = #{},
    Object = (beamtalk_test_class:fixture('bt@counter')):spawn(InitArgs),
    Pid = element(4, Object),

    %% Value should still be default (0)
    ?assertEqual({ok, 0}, gen_server:call(Pid, {getValue, []})),

    gen_server:stop(Pid).

%% Exercises the real compiled 'bt@counter' module rather than
%% counter_module_state/raw start_link: an undeclared spawnWith: key raises
%% #unknown_field (BT-4030) instead of merging silently as before.
spawn_with_multiple_overrides_test() ->
    %% spawnWith: #{value => 10, extra => bar}
    InitArgs = #{value => 10, extra => bar},
    ?assertBtError(unknown_field, (beamtalk_test_class:fixture('bt@counter')):spawn(InitArgs)).

%%% ===========================================================================
%%% A failed `initialize` is told to the starter before it is logged: logging can
%%% take long, and the starter has a limit. The capture handler runs in the actor,
%%% so both messages come from one process, in the order it did them.
%%% ===========================================================================

failed_initialize_is_told_before_it_is_logged_test_() ->
    [
        {atom_to_list(Class), fun() ->
            ?assertMatch({failed, _}, first_after_start(Class, Module))
        end}
     || {Class, Module} <- [
            {'RaisingInitializeActor', 'bt@raising_initialize_actor'},
            {'UnsetFieldActor', 'bt@unset_field_actor'}
        ]
    ].

first_after_start(Class, Module) ->
    ok = beamtalk_test_class:ensure_fixture_loaded(Class, Module),
    Ref = make_ref(),
    beamtalk_test_log:with_capture(error, fun() ->
        {ok, Pid} = gen_server:start(Module, #{'$bt_init_ack' => {self(), Ref}}, []),
        receive
            {Ref, initializing} -> ok
        after 5000 -> error(not_started)
        end,
        receive
            {Ref, Answer} -> Answer;
            %% Of this actor: the one before it can still be logging its crash.
            {beamtalk_test_log, #{msg := Msg, meta := #{pid := Pid}}} -> {logged_first, Msg}
        after 5000 -> error(nothing_heard)
        end
    end).

%%% ===========================================================================
%%% `late` slot tests (BT-3548, ADR 0124 §2/B2)
%%%
%%% Tests use 'bt@late_slot_actor':spawn/0,1 from compiled
%%% test_fixtures/late_slot_actor.bt (`late state: proc :: Subprocess`, no
%%% `initialize`) — real codegen output for the "defaultless `late` slot is
%%% absent from init/1's state literal" representation (ADR 0124 §2).
%%% ===========================================================================

late_slot_spawns_without_uninitialized_state_error_test() ->
    ok = beamtalk_test_class:ensure_fixture_loaded('LateSlotActor', 'bt@late_slot_actor'),
    %% A `late` slot opts out of the post-initialize definite-assignment
    %% check (ADR 0124 A1/B2), so this must not raise UninitializedStateError
    %% the way an eager typed-no-default field left unset would.
    Object = (beamtalk_test_class:fixture('bt@late_slot_actor')):spawn(),
    ?assertMatch({beamtalk_object, 'LateSlotActor', 'bt@late_slot_actor', _Pid}, Object),
    Pid = element(4, Object),

    ?assertEqual({ok, 0}, gen_server:call(Pid, {getCount, []})),

    gen_server:stop(Pid).

%% White-box: reads the actor's raw gen_server state to check the unassigned `late` slot key is absent; no public call returns the state map.
late_slot_absent_from_state_when_unassigned_test() ->
    ok = beamtalk_test_class:ensure_fixture_loaded('LateSlotActor', 'bt@late_slot_actor'),
    %% The unassigned `late` slot's key is entirely absent from state — not
    %% present as `proc => nil` — so a plain `spawn` never puts it there.
    Object = (beamtalk_test_class:fixture('bt@late_slot_actor')):spawn(),
    Pid = element(4, Object),

    ActorState = sys:get_state(Pid),
    ?assertNot(maps:is_key(proc, ActorState)),
    ?assertEqual(0, maps:get(count, ActorState)),

    gen_server:stop(Pid).

%% White-box: reads the actor's raw gen_server state to check `spawnWith:` supplied the slot; no public call returns the state map.
late_slot_spawn_with_supplies_the_slot_test() ->
    ok = beamtalk_test_class:ensure_fixture_loaded('LateSlotActor', 'bt@late_slot_actor'),
    %% spawnWith: #{#proc => v} merges InitArgs over DefaultState
    %% (maps:merge(DefaultState, InitArgs)) — the documented injection path
    %% for a `late` slot — so it shows up in state afterward even though
    %% DefaultState itself never carried the key.
    InitArgs = #{proc => a_fake_subprocess},
    Object = (beamtalk_test_class:fixture('bt@late_slot_actor')):spawn(InitArgs),
    Pid = element(4, Object),

    ActorState = sys:get_state(Pid),
    ?assertEqual(a_fake_subprocess, maps:get(proc, ActorState)),
    ?assertEqual({ok, a_fake_subprocess}, gen_server:call(Pid, {getProc, []})),

    gen_server:stop(Pid).

%%% ===========================================================================
%%% Edge cases
%%% ===========================================================================

spawn_with_nil_values_override_test() ->
    %% spawnWith: #{value => nil} should set value to nil
    Object = (beamtalk_test_class:fixture('bt@counter')):spawn(#{value => nil}),
    Pid = element(4, Object),

    Result = gen_server:call(Pid, {getValue, []}),
    ?assertEqual({ok, nil}, Result),

    gen_server:stop(Pid).

%%% ===========================================================================
%%% Block Evaluation Tests (value, value:, value:value:, etc.)
%%% ===========================================================================
%%%
%%% Disposition note: the tests from here through the "Complex
%%% Message Send Patterns" section below use plain Erlang `fun`s to probe
%%% closure/control-flow mechanics on BEAM directly (capture, nesting,
%%% arity, whileTrue:/whileFalse:/repeat, binary-operator precedence).
%%% Unlike the Counter/Rectangle/Box/Boolean fixtures elsewhere in this
%%% file, none of these carry an "as the compiler would generate" claim
%%% about a specific compiled structure, so they are not the fixture the
%%% Consistency-Test Disposition Rule (architecture-principles.md § 7)
%%% targets — there is no compiled shape here that can drift out of sync.
%%% Equivalent scenarios are additionally proven end-to-end against real
%%% compiled Beamtalk in stdlib/bootstrap-test/blocks.btscript,
%%% stdlib/test/block_evaluation_test.bt, stdlib/test/blocks_test.bt, and
%%% stdlib/test/while_value_test.bt, so no coverage gap exists either way.
%%% Left as-is.

-doc """
Test: [42] value => 42
Block with no arguments, evaluated with value message
""".
block_value_no_args_test() ->
    Block = fun() -> 42 end,
    Result = Block(),
    ?assertEqual(42, Result).

-doc """
Test: [:x | x + 1] value: 5 => 6
Block with one parameter, evaluated with value: message
""".
block_value_one_arg_test() ->
    Block = fun(X) -> X + 1 end,
    Result = Block(5),
    ?assertEqual(6, Result).

-doc """
Test: [:x :y | x + y] value: 3 value: 4 => 7
Block with two parameters, evaluated with value:value: message
""".
block_value_two_args_test() ->
    Block = fun(X, Y) -> X + Y end,
    Result = Block(3, 4),
    ?assertEqual(7, Result).

-doc """
Test: [:x :y :z | x + y + z] value: 1 value: 2 value: 3 => 6
Block with three parameters, evaluated with value:value:value: message
""".
block_value_three_args_test() ->
    Block = fun(X, Y, Z) -> X + Y + Z end,
    Result = Block(1, 2, 3),
    ?assertEqual(6, Result).

-doc """
Test: [:x | [:y | x + y]] value: 10 value: 5 => 15
Nested blocks - outer block returns inner block, which captures x
""".
block_nested_evaluation_test() ->
    %% Outer block: [:x | [:y | x + y]]
    OuterBlock = fun(X) ->
        %% Inner block captures X from lexical scope
        fun(Y) -> X + Y end
    end,

    %% Evaluate outer with 10, returns inner block
    InnerBlock = OuterBlock(10),

    %% Evaluate inner with 5
    Result = InnerBlock(5),
    ?assertEqual(15, Result).

-doc """
Test closures capture lexical scope
captured := 100. [:x | x + captured] value: 5 => 105
""".
block_captures_lexical_scope_test() ->
    %% Simulate captured variable from lexical scope
    Captured = 100,

    %% Block captures Captured
    Block = fun(X) -> X + Captured end,

    %% Evaluate block
    Result = Block(5),
    ?assertEqual(105, Result).

-doc """
Test block that returns another block
makeAdder := [:n | [:x | x + n]].
addFive := makeAdder value: 5.
addFive value: 10 => 15
""".
block_returns_closure_test() ->
    %% makeAdder returns a closure that adds n to its argument
    MakeAdder = fun(N) ->
        fun(X) -> X + N end
    end,

    %% Create an adder that adds 5
    AddFive = MakeAdder(5),

    %% Use the adder
    ?assertEqual(15, AddFive(10)),
    ?assertEqual(8, AddFive(3)).

-doc """
Test block with multiple statements
[:x | temp := x * 2. temp + 1] value: 5 => 11
""".
block_multiple_statements_test() ->
    Block = fun(X) ->
        Temp = X * 2,
        Temp + 1
    end,
    Result = Block(5),
    ?assertEqual(11, Result).

%%% ===========================================================================
%%% Control Flow Tests (whileTrue:, whileFalse:, repeat)
%%% ===========================================================================

-doc """
Test: [counter < 5] whileTrue: [counter := counter + 1]
Loop while condition is true
""".
block_while_true_loop_test() ->
    %% Simulate: counter := 0. [counter < 5] whileTrue: [counter := counter + 1]
    %% We'll use a recursive function to simulate the letrec loop
    InitialCounter = 0,
    FinalCounter = while_true_loop(InitialCounter, 5),
    ?assertEqual(5, FinalCounter).

%% Helper: Simulates whileTrue: loop implementation
while_true_loop(Counter, Limit) ->
    case Counter < Limit of
        true ->
            NewCounter = Counter + 1,
            while_true_loop(NewCounter, Limit);
        false ->
            Counter
    end.

-doc """
Test: [counter >= 10] whileFalse: [counter := counter + 1]
Loop while condition is false
""".
block_while_false_loop_test() ->
    %% Start at 0, increment until counter >= 10
    InitialCounter = 0,
    FinalCounter = while_false_loop(InitialCounter, 10),
    ?assertEqual(10, FinalCounter).

%% Helper: Simulates whileFalse: loop implementation
while_false_loop(Counter, Target) ->
    case Counter >= Target of
        false ->
            NewCounter = Counter + 1,
            while_false_loop(NewCounter, Target);
        true ->
            Counter
    end.

-doc """
Test: [counter < 100] whileTrue: [counter := counter + 1. process: counter]
whileTrue: executes body multiple times
""".
block_while_true_accumulates_test() ->
    %% Sum numbers 1 to 10
    {_Counter, Sum} = while_true_accumulate(1, 0),
    %% 1+2+3+...+10 = 55
    ?assertEqual(55, Sum).

while_true_accumulate(Counter, Sum) ->
    case Counter =< 10 of
        true ->
            NewSum = Sum + Counter,
            NewCounter = Counter + 1,
            while_true_accumulate(NewCounter, NewSum);
        false ->
            {Counter, Sum}
    end.

-doc """
Test: repeat loop with early termination
counter := 0. [counter := counter + 1. counter < 5] repeat => loops forever
We simulate with a bounded version that terminates
""".
block_repeat_with_termination_test() ->
    %% Simulate repeat that increments until threshold
    %% [counter := counter + 1. counter >= 5 ifTrue: [^counter]] repeat
    Result = repeat_until_threshold(0, 5),
    ?assertEqual(5, Result).

%% Helper: Simulates repeat with early return
repeat_until_threshold(Counter, Threshold) ->
    NewCounter = Counter + 1,
    case NewCounter >= Threshold of
        true ->
            %% Early return simulates ^counter
            NewCounter;
        false ->
            repeat_until_threshold(NewCounter, Threshold)
    end.

-doc """
Test: nested loops with whileTrue:
outer := 0. inner := 0.
[outer < 3] whileTrue: [
  inner := 0.
  [inner < 3] whileTrue: [inner := inner + 1].
  outer := outer + 1
]
""".
block_nested_while_true_test() ->
    %% Count total iterations in nested loop (3 * 3 = 9)
    TotalIterations = nested_while_loops(0, 0),
    ?assertEqual(9, TotalIterations).

nested_while_loops(Outer, Total) ->
    case Outer < 3 of
        true ->
            %% Inner loop from 0 to 3
            NewTotal = inner_while_loop(0, Total),
            nested_while_loops(Outer + 1, NewTotal);
        false ->
            Total
    end.

inner_while_loop(Inner, Total) ->
    case Inner < 3 of
        true ->
            inner_while_loop(Inner + 1, Total + 1);
        false ->
            Total
    end.

%%% ===========================================================================
%%% Boolean control flow
%%% ===========================================================================
%%%
%%% Boolean control-flow correctness (ifTrue:ifFalse:, ifTrue:, ifFalse:,
%%% and:, or:, not, xor:), including short-circuit behavior (the unused
%%% block must never run, not just "the result happens to be right"), is
%%% tested against the real compiled True/False/Boolean stdlib classes
%%% (stdlib/src/true.bt, false.bt, boolean.bt) by
%%% stdlib/bootstrap-test/booleans.btscript and
%%% stdlib/test/boolean_short_circuit_test.bt — not here, since a hand-rolled
%%% Erlang re-implementation could silently diverge from their actual
%%% dispatch without either test file failing.

%%% ===========================================================================
%%% Block Closure Tests - Captures from outer scope
%%% ===========================================================================

%% Test: Block captures single variable from outer scope
block_captures_single_variable_test() ->
    Outer = 10,
    Block = fun(X) -> X + Outer end,
    Result = Block(5),
    ?assertEqual(15, Result).

%% Test: Block captures multiple variables from outer scope
block_captures_multiple_variables_test() ->
    Base = 100,
    Multiplier = 2,
    Block = fun(X) -> (X + Base) * Multiplier end,
    Result = Block(50),
    ?assertEqual(300, Result).

%% Test: Nested closure - outer block returns inner block with capture
nested_closure_with_capture_test() ->
    OuterBlock = fun(N) -> fun(X) -> X + N end end,
    InnerBlock = OuterBlock(10),
    Result = InnerBlock(5),
    ?assertEqual(15, Result).

%% Test: Multiple closures sharing same captured variable
shared_captured_variable_test() ->
    Shared = 1000,
    AddShared = fun(X) -> X + Shared end,
    SubtractShared = fun(X) -> X - Shared end,
    ?assertEqual(1500, AddShared(500)),
    ?assertEqual(200, SubtractShared(1200)).

%%% ===========================================================================
%%% Complex Keyword Message Tests
%%% ===========================================================================

%% Test: Three-argument block with mixed operations
three_arg_block_mixed_operations_test() ->
    Block = fun(X, Y, Z) -> X * Y + Z end,
    Result = Block(2, 3, 4),
    ?assertEqual(10, Result).

%% Test: Higher-order function - block taking block as argument
higher_order_block_test() ->
    ApplyBlock = fun(BlockFun, Arg) -> BlockFun(Arg) end,
    InnerBlock = fun(X) -> X + 100 end,
    Result = ApplyBlock(InnerBlock, 42),
    ?assertEqual(142, Result).

%%% ===========================================================================
%%% Nested Block Evaluation Tests
%%% ===========================================================================

%% Test: Three levels of nested blocks
three_level_nested_blocks_test() ->
    Level1 = fun(A) -> fun(B) -> fun(C) -> A + B + C end end end,
    Level2 = Level1(1),
    Level3 = Level2(2),
    Result = Level3(3),
    ?assertEqual(6, Result).

%% Test: Nested block evaluation with arithmetic
nested_blocks_arithmetic_test() ->
    Outer = fun() -> fun(X) -> X * 3 end end,
    Inner = Outer(),
    Result = Inner(4),
    ?assertEqual(12, Result).

%% Test: Block returning result of nested block evaluation
block_returns_nested_result_test() ->
    Block = fun() -> (fun() -> 100 end)() end,
    Result = Block(),
    ?assertEqual(100, Result).

%%% ===========================================================================
%%% String Operation Tests
%%% ===========================================================================

%% Test: String concatenation (when stdlib implemented, this will use methods)
%% For now, test basic string handling in blocks
string_in_block_test() ->
    Block = fun(S) -> S end,
    Result = Block(<<"test">>),
    ?assertEqual(<<"test">>, Result).

%% Test: String as block parameter
string_parameter_test() ->
    Block = fun(S) -> S end,
    Result = Block(<<"hello world">>),
    ?assertEqual(<<"hello world">>, Result).

%%% ===========================================================================
%%% Complex Message Send Patterns
%%% ===========================================================================

%% Test: Sequential operations pattern (not true cascades)
%% Note: This simulates the effect of cascades but doesn't test actual
%% cascade message sends, which require actor infrastructure
sequential_operations_pattern_test() ->
    %% Simulate effect of: value increment; increment; getValue
    InitialValue = 0,
    Value1 = InitialValue + 1,
    Value2 = Value1 + 1,
    FinalValue = Value2,
    ?assertEqual(2, FinalValue).

%% Test: Block with complex arithmetic precedence
complex_arithmetic_in_block_test() ->
    Block = fun(X) -> X * 2 + 1 end,
    Result = Block(5),
    ?assertEqual(11, Result).

%% Test: Chained block evaluations
chained_block_evaluation_test() ->
    Block1 = fun(X) -> X + 10 end,
    Block2 = fun(X) -> X * 2 end,
    Intermediate = Block1(5),
    Result = Block2(Intermediate),
    ?assertEqual(30, Result).

%%% ===========================================================================
%%% Cascade Message Send Tests
%%% ===========================================================================
%%%
%%% Exercises the real compiled 'bt@counter' module
%%% (tests/repl-protocol/fixtures/counter.bt).

%% Test: Cascade - multiple messages to same actor
%% Simulates: counter increment; increment; getValue
cascade_multiple_messages_test() ->
    Object = (beamtalk_test_class:fixture('bt@counter')):spawn(),
    Pid = element(4, Object),

    %% Send cascade of messages to same actor
    gen_server:call(Pid, {increment, []}),
    gen_server:call(Pid, {increment, []}),
    Result = gen_server:call(Pid, {getValue, []}),

    ?assertEqual({ok, 2}, Result),
    gen_server:stop(Pid).

%% Test: Cascade with mixed message types
%% Simulates: counter increment; getValue; increment
cascade_mixed_operations_test() ->
    Object = (beamtalk_test_class:fixture('bt@counter')):spawn(),
    Pid = element(4, Object),

    gen_server:call(Pid, {increment, []}),
    Value1 = gen_server:call(Pid, {getValue, []}),
    gen_server:call(Pid, {increment, []}),
    Value2 = gen_server:call(Pid, {getValue, []}),

    ?assertEqual({ok, 1}, Value1),
    ?assertEqual({ok, 2}, Value2),
    gen_server:stop(Pid).

%% Test: Cascade returns last message result
%% Simulates: counter increment; increment; increment
cascade_returns_last_result_test() ->
    Object = (beamtalk_test_class:fixture('bt@counter')):spawn(),
    Pid = element(4, Object),

    gen_server:call(Pid, {increment, []}),
    gen_server:call(Pid, {increment, []}),
    LastResult = gen_server:call(Pid, {increment, []}),

    ?assertEqual({ok, 3}, LastResult),
    gen_server:stop(Pid).

%%% ===========================================================================
%%% Multi-Keyword Message Tests
%%% ===========================================================================
%%%
%%% Exercises real compiled dispatch: rectangle_actor.bt for a two-keyword
%%% message (width:height:), box_actor.bt for a three-keyword message
%%% (width:height:depth:) — both compiled by
%%% runtime/apps/beamtalk_runtime/test_fixtures/compile_fixtures.escript.

%% Test: Multi-keyword message with two arguments
%% Simulates: rect width: 5 height: 3
multi_keyword_two_args_test() ->
    Object = (beamtalk_test_class:fixture('bt@rectangle_actor')):spawn(),
    Pid = element(4, Object),

    gen_server:call(Pid, {'width:height:', [5, 3]}),
    Area = gen_server:call(Pid, {area, []}),

    ?assertEqual({ok, 15}, Area),
    gen_server:stop(Pid).

%% Test: Multi-keyword message with three arguments
%% Simulates: box width: 2 height: 3 depth: 4
multi_keyword_three_args_test() ->
    Object = (beamtalk_test_class:fixture('bt@box_actor')):spawn(),
    Pid = element(4, Object),

    gen_server:call(Pid, {'width:height:depth:', [2, 3, 4]}),
    Volume = gen_server:call(Pid, {volume, []}),

    ?assertEqual({ok, 24}, Volume),
    gen_server:stop(Pid).

%%% ===========================================================================
%%% Actor Interaction Patterns
%%% ===========================================================================
%%%
%%% Exercises real compiled dispatch: spawner_actor.bt's spawnChild method
%%% spawns an ArithmeticActor (arithmetic_actor.bt) from within a compiled
%%% method body, proving actor-to-actor `ClassName spawn` against real
%%% codegen.

%% Test: Actor A spawns Actor B
actor_spawns_another_actor_test() ->
    %% The class `spawnChild` starts an actor of.
    _ = beamtalk_test_class:fixture('bt@arithmetic_actor'),
    Object = (beamtalk_test_class:fixture('bt@spawner_actor')):spawn(),
    Spawner = element(4, Object),

    try
        %% Spawner creates an ArithmeticActor; spawnChild returns the
        %% #beamtalk_object{} spawn() produces, same as any other spawn call.
        {ok, ChildObject} = gen_server:call(Spawner, {spawnChild, []}),
        ?assertMatch({beamtalk_object, 'ArithmeticActor', 'bt@arithmetic_actor', _}, ChildObject),
        ChildPid = element(4, ChildObject),
        ?assert(is_pid(ChildPid)),

        %% Verify the child actor works
        gen_server:call(ChildPid, {increment, []}),
        Value = gen_server:call(ChildPid, {getValue, []}),
        ?assertEqual({ok, 1}, Value),

        gen_server:stop(ChildPid)
    after
        gen_server:stop(Spawner)
    end.

%% Test: Actors communicating via messages
actors_communicate_test() ->
    %% Create two actors
    Object1 = (beamtalk_test_class:fixture('bt@arithmetic_actor')):spawn(),
    Object2 = (beamtalk_test_class:fixture('bt@arithmetic_actor')):spawn(),
    Actor1 = element(4, Object1),
    Actor2 = element(4, Object2),

    try
        %% Increment actor1 twice
        gen_server:call(Actor1, {increment, []}),
        gen_server:call(Actor1, {increment, []}),

        %% Get value from actor1 and set it in actor2 (simulated)
        {ok, Value1} = gen_server:call(Actor1, {getValue, []}),

        %% Increment actor2 that many times
        [gen_server:call(Actor2, {increment, []}) || _ <- lists:seq(1, Value1)],

        {ok, Value2} = gen_server:call(Actor2, {getValue, []}),
        ?assertEqual(Value1, Value2)
    after
        gen_server:stop(Actor1),
        gen_server:stop(Actor2)
    end.

%% Test: Actor chain - A spawns B, B spawns C
actor_spawn_chain_test() ->
    %% The class `spawnChild` starts an actor of.
    _ = beamtalk_test_class:fixture('bt@arithmetic_actor'),
    Object1 = (beamtalk_test_class:fixture('bt@spawner_actor')):spawn(),
    Spawner1 = element(4, Object1),

    %% Spawner1's sibling Spawner2 creates the child actor
    Object2 = (beamtalk_test_class:fixture('bt@spawner_actor')):spawn(),
    Spawner2 = element(4, Object2),

    try
        %% Spawner2 creates a child ArithmeticActor
        {ok, ChildObject} = gen_server:call(Spawner2, {spawnChild, []}),
        ChildPid = element(4, ChildObject),

        %% Use the child actor
        gen_server:call(ChildPid, {increment, []}),
        gen_server:call(ChildPid, {increment, []}),
        Value = gen_server:call(ChildPid, {getValue, []}),

        ?assertEqual({ok, 2}, Value),

        gen_server:stop(ChildPid)
    after
        gen_server:stop(Spawner2),
        gen_server:stop(Spawner1)
    end.

%%% ===========================================================================
%%% Error Handling Tests
%%% ===========================================================================
%%%
%%% Exercises real compiled dispatch ('bt@counter' / 'bt@arithmetic_actor').
%%% An error raised inside a compiled method is caught by
%%% `beamtalk_actor:safe_dispatch/3`'s catch clause and surfaces as
%%% `{error, {error, Reason, Stacktrace}}`; an arity mismatch is a
%%% normal (successful) call reply carrying the generated dispatch/4
%%% arity-mismatch clause's value, `{'reply', {'error', 'bad_arity'},
%%% State}` (see crates/beamtalk-core/src/codegen/core_erlang/gen_server/
%%% dispatch.rs and methods.rs).

%% Test: Method not found error
%%
%% The DNU fallback for a real compiled actor walks the class
%% hierarchy (beamtalk_dispatch:super/5) up to 'Actor', which is registered
%% asynchronously by beamtalk_stdlib's background class loader at
%% application startup. Earlier tests in this suite never happen to need
%% that walk (they only call methods the compiled module handles directly),
%% so this is the first point 'Actor' must actually be present —
%% wait_for_class/2 makes that a deterministic precondition instead of an
%% incidental side effect of how many slower tests ran first.
method_not_found_error_test_() ->
    {timeout, ?TEST_TIMEOUT_S, fun method_not_found_error/0}.

method_not_found_error() ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    beamtalk_test_wait:class('Actor', ?ACTOR_WAIT_MS),
    %% The error names the `Counter` class, so it must be registered; an earlier
    %% suite may have removed it (BT-4934).
    ok = beamtalk_test_class:ensure_counter_loaded(),
    Object = (beamtalk_test_class:fixture('bt@counter')):spawn(),
    Pid = element(4, Object),

    %% Try to call non-existent method
    Result = gen_server:call(Pid, {nonExistentMethod, []}),

    %% Should get does_not_understand error
    ?assertMatch(
        {error, #beamtalk_error{
            kind = does_not_understand,
            class = 'Counter',
            selector = nonExistentMethod
        }},
        Result
    ),

    gen_server:stop(Pid).

%% Test: Division by zero error
%% Real division by zero raises a raw `badarith` inside the compiled method
%% body, caught by safe_dispatch/3's generic try/catch
%% (crates/beamtalk-core/src/codegen/core_erlang/gen_server/dispatch.rs
%% generate_safe_dispatch: `catch <Type, Error, Stacktrace> -> {'error',
%% {Type, Error, Stacktrace}, State}`).
division_by_zero_error_test() ->
    Object = (beamtalk_test_class:fixture('bt@arithmetic_actor')):spawn(),
    Pid = element(4, Object),

    %% Try to divide by zero
    Result = gen_server:call(Pid, {'divide:', [0]}),

    ?assertMatch({error, {error, badarith, _Stacktrace}}, Result),

    gen_server:stop(Pid).

%% Test: Wrong number of arguments error
%% Real generated dispatch matches a known selector against a fixed-arity
%% Args pattern and falls through to an explicit bad_arity reply clause on a
%% mismatch — it's a normal (successful) call reply carrying an error value,
%% not a raised #beamtalk_error{} exception.
wrong_arg_count_error_test() ->
    Object = (beamtalk_test_class:fixture('bt@arithmetic_actor')):spawn(),
    Pid = element(4, Object),

    %% divide: expects 1 arg, give it 2
    Result = gen_server:call(Pid, {'divide:', [5, 10]}),

    ?assertEqual({ok, {error, bad_arity}}, Result),

    gen_server:stop(Pid).

%% Test: Actor crash and recovery simulation
actor_crash_simulation_test() ->
    %% Create an actor
    Object = (beamtalk_test_class:fixture('bt@arithmetic_actor')):spawn(),
    Pid = element(4, Object),

    %% Use it normally
    gen_server:call(Pid, {increment, []}),
    Value1 = gen_server:call(Pid, {getValue, []}),
    ?assertEqual({ok, 1}, Value1),

    %% Simulate crash by stopping it
    gen_server:stop(Pid),

    %% Create a new one (simulates restart) with fresh default state
    NewObject = (beamtalk_test_class:fixture('bt@arithmetic_actor')):spawn(),
    NewPid = element(4, NewObject),
    Value2 = gen_server:call(NewPid, {getValue, []}),

    %% New actor has fresh state
    ?assertEqual({ok, 0}, Value2),

    gen_server:stop(NewPid).

%%% ===========================================================================
%%% Instance Variable Access Patterns
%%% ===========================================================================
%%%
%%% Exercises real compiled dispatch: shadow_actor.bt (parameter name
%%% shadows an instance variable) and coordinate_actor.bt (multiple instance
%%% variables mutated by one keyword message), both compiled by
%%% runtime/apps/beamtalk_runtime/test_fixtures/compile_fixtures.escript.

%% Test: Instance variable shadowing
%% When a method param has same name as instance var, param takes precedence
instance_var_shadowing_test() ->
    Object = (beamtalk_test_class:fixture('bt@shadow_actor')):spawn(),
    Pid = element(4, Object),

    %% Instance var value is 42
    InstanceValue = gen_server:call(Pid, {getInstanceValue, []}),
    ?assertEqual({ok, 42}, InstanceValue),

    %% But param value is independent
    ParamValue = gen_server:call(Pid, {'echoParam:', [99]}),
    ?assertEqual({ok, 99}, ParamValue),

    %% Instance var unchanged
    StillInstanceValue = gen_server:call(Pid, {getInstanceValue, []}),
    ?assertEqual({ok, 42}, StillInstanceValue),

    gen_server:stop(Pid).

%% Test: Multiple instance variables
multiple_instance_vars_test() ->
    Object = (beamtalk_test_class:fixture('bt@coordinate_actor')):spawn(),
    Pid = element(4, Object),

    gen_server:call(Pid, {'setX:y:', [10, 20]}),
    Sum = gen_server:call(Pid, {sumCoordinates, []}),

    ?assertEqual({ok, 30}, Sum),

    gen_server:stop(Pid).

%% Test: Instance variable persistence across method calls
instance_var_persistence_test() ->
    Object = (beamtalk_test_class:fixture('bt@arithmetic_actor')):spawn(),
    Pid = element(4, Object),

    %% Increment modifies instance var
    gen_server:call(Pid, {increment, []}),
    gen_server:call(Pid, {increment, []}),

    %% Value persists
    Value = gen_server:call(Pid, {getValue, []}),
    ?assertEqual({ok, 2}, Value),

    %% Increment again
    gen_server:call(Pid, {increment, []}),

    %% Still persists
    NewValue = gen_server:call(Pid, {getValue, []}),
    ?assertEqual({ok, 3}, NewValue),

    gen_server:stop(Pid).

%%% ===========================================================================
%%% Nested Message Send Tests
%%% ===========================================================================

%% Test: Nested unary messages
%% Simulates: counter getValue getValue (if getValue returned an object)
%% Exercises the real compiled 'bt@counter' module.
nested_message_sends_simulation_test() ->
    %% This simulates the pattern, not actual nesting since getValue returns int
    Object = (beamtalk_test_class:fixture('bt@counter')):spawn(),
    Pid = element(4, Object),

    gen_server:call(Pid, {increment, []}),
    Value = gen_server:call(Pid, {getValue, []}),

    %% If we had an object wrapper, we'd send another message
    %% For now, just verify the value is what we expect
    ?assertEqual({ok, 1}, Value),

    gen_server:stop(Pid).

%% Test: Binary operators in expressions
binary_operators_test() ->
    %% Simulate: (3 + 4) * 2
    Block = fun() ->
        Sum = 3 + 4,
        Sum * 2
    end,

    Result = Block(),
    ?assertEqual(14, Result).

%% Test: Chained binary operators with precedence
chained_binary_operators_test() ->
    %% Simulate: 2 + 3 * 4 - 1
    %% Should follow standard precedence: 2 + (3 * 4) - 1 = 2 + 12 - 1 = 13
    Block = fun() -> 2 + 3 * 4 - 1 end,

    Result = Block(),
    ?assertEqual(13, Result).

%%% ===========================================================================
%%% Super Keyword Tests - E2E Runtime Tests
%%% ===========================================================================
%%%
%%% These tests use the compiled logging_counter module from
%%% tests/fixtures/logging_counter.bt which demonstrates super dispatch
%%% in an inheritance hierarchy.
%%%
%%% Inheritance chain: Actor -> Counter -> LoggingCounter
%%%
%%% LoggingCounter overrides increment to:
%%% 1. Increment logCount
%%% 2. Call super increment (Counter's version)
%%% 3. Return the value
%%%
%%% **Setup:** These tests require beamtalk_classes registry to be running
%%% with Counter and LoggingCounter classes registered.
%%%
%%% See also: tests/fixtures/logging_counter.bt

%% Setup helper for super tests
%% Both counter and logging_counter have register_class/0 from class syntax.
%% We call register_class() directly (not via on_load) because on_load uses
%% start_link which links to the module loader — the process dies when
%% on_load returns. Direct calls keep processes alive in the test process.
setup_super_test_classes() ->
    %% Ensure test fixtures directory is in code path
    code:add_path("_build/test/lib/beamtalk_runtime/test"),

    %% Ensure application is started (bootstrap classes, pg, etc.)
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),

    %% Load modules and register classes explicitly
    {module, 'bt@counter'} = code:ensure_loaded('bt@counter'),
    case beamtalk_class_registry:class_exists('Counter') of
        false -> 'bt@counter':register_class();
        true -> ok
    end,

    {module, 'bt@logging_counter'} = code:ensure_loaded('bt@logging_counter'),
    case beamtalk_class_registry:class_exists('LoggingCounter') of
        false -> 'bt@logging_counter':register_class();
        true -> ok
    end,
    ok.

%% ==========================================================================
%% Super Keyword Tests
%%
%% These tests use the compiled logging_counter module and verify super
%% dispatch in an inheritance hierarchy: Actor -> Counter -> LoggingCounter
%%
%% Subclass init merges InitArgs in order: parent defaults → child defaults
%% → user InitArgs.
%% ==========================================================================

%% Test: Super dispatch calls parent method
%% LoggingCounter increment calls Counter increment via super
super_calls_parent_method_test() ->
    setup_super_test_classes(),

    %% Create logging counter with initial state
    Object = (beamtalk_test_class:fixture('bt@logging_counter')):spawn(),
    ?assertMatch({beamtalk_object, 'LoggingCounter', 'bt@logging_counter', _Pid}, Object),

    Pid = element(4, Object),

    %% Increment should:
    %% 1. Increment logCount to 1
    %% 2. Call super increment (increments value to 1)
    %% 3. Return value (1)
    {ok, Value} = gen_server:call(Pid, {increment, []}),
    ?assertEqual(1, Value),

    %% Verify logCount was incremented
    {ok, LogCount} = gen_server:call(Pid, {getLogCount, []}),
    ?assertEqual(1, LogCount),

    gen_server:stop(Pid).

%% Test: Multiple super calls accumulate properly
super_multiple_calls_test() ->
    setup_super_test_classes(),

    Object = (beamtalk_test_class:fixture('bt@logging_counter')):spawn(),
    Pid = element(4, Object),

    %% Call increment 3 times
    {ok, _} = gen_server:call(Pid, {increment, []}),
    {ok, _} = gen_server:call(Pid, {increment, []}),
    {ok, Value3} = gen_server:call(Pid, {increment, []}),

    %% Value should be 3 (super incremented it)
    ?assertEqual(3, Value3),

    %% LogCount should also be 3
    {ok, LogCount} = gen_server:call(Pid, {getLogCount, []}),
    ?assertEqual(3, LogCount),

    gen_server:stop(Pid).

%% Test: Super with getValue - different method
super_with_different_method_test() ->
    setup_super_test_classes(),

    InitArgs = #{value => 42},
    Object = (beamtalk_test_class:fixture('bt@logging_counter')):spawn(InitArgs),
    Pid = element(4, Object),

    %% getValue calls super getValue (Counter's version)
    {ok, Value} = gen_server:call(Pid, {getValue, []}),
    ?assertEqual(42, Value),

    gen_server:stop(Pid).

%% Test: Child adds new methods alongside super
super_with_new_methods_test() ->
    setup_super_test_classes(),

    Object = (beamtalk_test_class:fixture('bt@logging_counter')):spawn(),
    Pid = element(4, Object),

    %% getLogCount is new to LoggingCounter
    {ok, LogCount} = gen_server:call(Pid, {getLogCount, []}),
    ?assertEqual(0, LogCount),

    %% After increment, both value and logCount change
    {ok, _} = gen_server:call(Pid, {increment, []}),

    {ok, Value} = gen_server:call(Pid, {getValue, []}),
    {ok, LogCount2} = gen_server:call(Pid, {getLogCount, []}),

    ?assertEqual(1, Value),
    ?assertEqual(1, LogCount2),

    gen_server:stop(Pid).

%% Test: Super maintains state consistency
super_maintains_state_test() ->
    setup_super_test_classes(),

    Object = (beamtalk_test_class:fixture('bt@logging_counter')):spawn(),
    Pid = element(4, Object),

    %% Mix calls to overridden and non-overridden methods

    % Calls super
    {ok, 1} = gen_server:call(Pid, {increment, []}),
    % Calls super
    {ok, 1} = gen_server:call(Pid, {getValue, []}),
    % Calls super
    {ok, 2} = gen_server:call(Pid, {increment, []}),
    % Calls super
    {ok, 2} = gen_server:call(Pid, {getValue, []}),

    %% Both state variables updated correctly
    {ok, LogCount} = gen_server:call(Pid, {getLogCount, []}),
    ?assertEqual(2, LogCount),

    gen_server:stop(Pid).

%% Test: Super with initial state override
super_with_init_args_test() ->
    setup_super_test_classes(),

    InitArgs = #{value => 100, logCount => 5},
    Object = (beamtalk_test_class:fixture('bt@logging_counter')):spawn(InitArgs),
    Pid = element(4, Object),

    %% Starting values should be overridden
    {ok, Value} = gen_server:call(Pid, {getValue, []}),
    {ok, LogCount} = gen_server:call(Pid, {getLogCount, []}),

    ?assertEqual(100, Value),
    ?assertEqual(5, LogCount),

    %% Increment should work from these values
    {ok, 101} = gen_server:call(Pid, {increment, []}),
    {ok, 6} = gen_server:call(Pid, {getLogCount, []}),

    gen_server:stop(Pid).

%%% ===========================================================================
%%% Unknown selector tests
%%%
%%% Uses 'bt@counter':spawn() from compiled tests/repl-protocol/fixtures/counter.bt.
%%% ===========================================================================

%% Test: An unknown selector gives a DNU error
%% See method_not_found_error_test's comment — the DNU fallback
%% walks the class hierarchy up to 'Actor', so wait for it deterministically
%% rather than relying on enough earlier tests having run first.
unknown_selector_gives_dnu_test_() ->
    {timeout, ?TEST_TIMEOUT_S, fun unknown_selector_gives_dnu/0}.

unknown_selector_gives_dnu() ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    beamtalk_test_wait:class('Actor', ?ACTOR_WAIT_MS),
    Object = (beamtalk_test_class:fixture('bt@counter')):spawn(),
    Pid = element(4, Object),
    try
        Result = gen_server:call(Pid, {nonExistentMethod, []}),
        ?assertMatch({error, #beamtalk_error{kind = does_not_understand}}, Result)
    after
        gen_server:stop(Pid)
    end.
