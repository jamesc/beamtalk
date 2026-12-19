%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_test_model_register_fixture).

%%% **DDD Context:** Runtime Context (test support)

-moduledoc """
A register with a deliberately non-linearizable `read`, for the self-tests of the
real-time check in `beamtalk_test_model` (BT-6436).

`write/1` and `read/0` act on an `atomics` cell. With `set_stale(true)`, `read/0`
returns `0`, the register's first value, whatever was written: a read that returns a
value overwritten before the read began. With `set_stale(branches_only)` it does so
only in a process other than the one that called `setup/0`, which is where a parallel
branch runs (the prefix runs in the test process).

`await/1` blocks until the parallel command that bound `{var, N}` has returned. A plain
PropEr run has no timing, so there it returns at once.

The model is the obvious one: the state is the last value written. Plain PropEr
accepts a stale read whenever some interleaving puts the read before every write; the
real-time check rejects it once a write had returned before the read was called.
""".

-export([setup/0, teardown/1, reset/0, set_stale/1, real_time_order/0]).
-export([
    initial_state/0,
    command/1,
    precondition/2,
    next_state/3,
    postcondition/3
]).
-export([write/1, read/0, await/1]).

-define(CELL_KEY, {?MODULE, cell}).
-define(HOME_KEY, {?MODULE, home}).
-define(STALE_KEY, {?MODULE, stale}).

setup() ->
    ok = persistent_term:put(?CELL_KEY, atomics:new(1, [])),
    ok = persistent_term:put(?HOME_KEY, self()),
    reset().

teardown(_) ->
    [persistent_term:erase(K) || K <- [?CELL_KEY, ?HOME_KEY, ?STALE_KEY]],
    ok.

reset() -> atomics:put(cell(), 1, 0).

cell() -> persistent_term:get(?CELL_KEY).

set_stale(Mode) -> persistent_term:put(?STALE_KEY, Mode).

%% Opt in, as the class registry model does.
real_time_order() -> true.

%% The system under test.
write(V) ->
    ok = atomics:put(cell(), 1, V).

read() ->
    case stale() of
        true -> 0;
        false -> atomics:get(cell(), 1)
    end.

stale() ->
    case persistent_term:get(?STALE_KEY, false) of
        branches_only -> self() =/= persistent_term:get(?HOME_KEY);
        Flag -> Flag
    end.

await(VarNumber) -> beamtalk_test_model:await_return(VarNumber).

%% The model.
initial_state() -> 0.

command(_State) ->
    M = beamtalk_test_model,
    M:frequency([
        {2, M:call(?MODULE, write, [M:integer(1, 3)])},
        {2, M:call(?MODULE, read, [])}
    ]).

precondition(_State, _Call) -> true.

next_state(_State, _Result, {call, _, write, [V]}) -> V;
next_state(State, _Result, _Call) -> State.

postcondition(_State, {call, _, write, _}, Result) -> Result =:= ok;
postcondition(State, {call, _, read, _}, Result) -> Result =:= State;
postcondition(_State, {call, _, await, _}, Result) -> Result =:= ok.
