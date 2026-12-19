%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_test_model_fixture).

%%% **DDD Context:** Runtime Context (test support)

-moduledoc """
A trivial model for the self-tests of `beamtalk_test_model` (BT-6423): a counter
held in an `atomics` array, with a switchable bug. It includes no property-library header;
its generators come from the helper, as every model's do.

The counter is linearizable (`atomics:add_get/3`), so the parallel property
passes on it. `set_bug(true)` makes `incr` skip a step once the counter is at 3 or
more, so a failing sequence needs at least four `incr` commands.
`set_bug(hang)` makes that `incr` never return instead (BT-6489).
""".

-export([setup/0, teardown/1, reset/0, around_case/1, cases_run/0, set_bug/1, set_enabled/1]).
-export([
    initial_state/0,
    command/1,
    precondition/2,
    next_state/3,
    postcondition/3,
    pull_request_enabled/0
]).
-export([incr/0, add/1, read/0]).

-define(COUNTER_KEY, {?MODULE, counter}).

setup() ->
    ok = persistent_term:put(?COUNTER_KEY, atomics:new(2, [])),
    reset().

teardown(_) ->
    persistent_term:erase({?MODULE, bug}),
    persistent_term:erase({?MODULE, enabled}),
    persistent_term:erase(?COUNTER_KEY),
    ok.

reset() -> atomics:put(counter(), 1, 0).

%% Optional callback: counts the cases run, so the helper's self-test can see that the
%% helper wraps every case.
around_case(Fun) ->
    atomics:add(counter(), 2, 1),
    Fun().

cases_run() -> atomics:get(counter(), 2).

counter() -> persistent_term:get(?COUNTER_KEY).

set_bug(Flag) -> persistent_term:put({?MODULE, bug}, Flag).

set_enabled(Flag) -> persistent_term:put({?MODULE, enabled}, Flag).

pull_request_enabled() -> persistent_term:get({?MODULE, enabled}, false).

%% The system under test.
incr() ->
    New = atomics:add_get(counter(), 1, 1),
    case {persistent_term:get({?MODULE, bug}, false), New > 3} of
        {true, true} -> atomics:add_get(counter(), 1, 1);
        {hang, true} -> hang();
        _ -> New
    end.

%% A command that never returns: only the soak's case deadline ends it.
hang() ->
    receive
        never_sent -> hang()
    end.

add(N) -> atomics:add_get(counter(), 1, N).

read() -> atomics:get(counter(), 1).

%% The model.
initial_state() -> 0.

command(_State) ->
    M = beamtalk_test_model,
    M:frequency([
        {3, M:call(?MODULE, incr, [])},
        {1, M:call(?MODULE, add, [M:integer(0, 5)])},
        {1, M:call(?MODULE, read, [])}
    ]).

precondition(_State, _Call) -> true.

next_state(State, _Result, {call, _, incr, _}) -> State + 1;
next_state(State, _Result, {call, _, add, [N]}) -> State + N;
next_state(State, _Result, {call, _, read, _}) -> State.

postcondition(State, {call, _, incr, _}, Result) -> Result =:= State + 1;
postcondition(State, {call, _, add, [N]}, Result) -> Result =:= State + N;
postcondition(State, {call, _, read, _}, Result) -> Result =:= State.
