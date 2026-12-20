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
only in a parallel branch of a real-time run (`beamtalk_test_model:concurrent/0`), not
in the prefix, which runs before the branches start. With `set_stale(raise_in_branch)`
`read/0` raises `read_boom` in a parallel branch instead (BT-6511).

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
-define(STALE_KEY, {?MODULE, stale}).

setup() ->
    ok = persistent_term:put(?CELL_KEY, atomics:new(1, [])),
    reset().

teardown(_) ->
    [persistent_term:erase(K) || K <- [?CELL_KEY, ?STALE_KEY]],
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
    case persistent_term:get(?STALE_KEY, false) of
        raise_in_branch -> raise_in_branch();
        _ -> read_value()
    end.

%% `set_stale(raise_in_branch)`: `read` raises in a parallel branch (BT-6511).
raise_in_branch() ->
    case beamtalk_test_model:concurrent() of
        true -> error(read_boom);
        false -> atomics:get(cell(), 1)
    end.

read_value() ->
    case stale() of
        true -> 0;
        false -> atomics:get(cell(), 1)
    end.

stale() ->
    case persistent_term:get(?STALE_KEY, false) of
        branches_only -> beamtalk_test_model:concurrent();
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
