%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_start_waiters).

%%% **DDD Context:** Actor System Context

-moduledoc """
Who waits while an actor or a supervisor starts (BT-7442).

Whoever starts a process waits for its start, so a call from there back to one of them
can never be answered. The processes that wait are in the dictionary under
`?BT_CALL_STACK_KEY`, the chain that `beamtalk_actor_send` checks before a call and
passes on with it. A process that starts gets it here, before any code of its class runs:

- An actor's or a supervisor's `init/1` takes it from the process that starts it
  (`take_from_starter/0`), which waits until `init/1` has returned.
- A supervisor starts its first children after its `init/1`, but before its own start
  is over. `until_started/1` keeps the chain for as many starts, and `child_start/1`
  counts them.
- `startChild` hands it to the pool with the start (`beamtalk_supervisor_capacity`),
  which holds it only for that start (`while_waited_for/2`).

A restart has nobody that waits for it but the supervisor. `restartChild:` is not
covered: OTP doesn't say for whom it starts a child again.
""".

-include("beamtalk.hrl").

-export([take_from_starter/0, clear/0]).
-export([until_started/1, child_start/1, while_waited_for/2]).

%% In a static supervisor that starts: how many of its children are still to be started.
-define(STARTS_LEFT_KEY, '$beamtalk_sup_starts_left').

-doc """
Called at the beginning of `init/1`: the starter, and whoever waits for it, wait for
this process. `beamtalk_actor_start:async_init_and_loop/2` makes an actor that nobody
waits for its own ancestor, so it gets no chain.
""".
-spec take_from_starter() -> ok.
take_from_starter() ->
    case starter() of
        Pid when is_pid(Pid), Pid =/= self(), node(Pid) =:= node() ->
            Waiting =
                case beamtalk_process_dictionary:read(Pid, ?BT_CALL_STACK_KEY) of
                    {ok, Chain} -> [Pid | Chain];
                    _ -> [Pid]
                end,
            _ = put(?BT_CALL_STACK_KEY, Waiting),
            ok;
        _ ->
            ok
    end.

%% `proc_lib` records the starter first, by its name if it has one.
-spec starter() -> pid() | port() | undefined.
starter() ->
    case get('$ancestors') of
        [Pid | _] when is_pid(Pid) -> Pid;
        [Name | _] when is_atom(Name) -> whereis(Name);
        _ -> undefined
    end.

-doc "Nobody waits for this process any more.".
-spec clear() -> ok.
clear() ->
    _ = erase(?BT_CALL_STACK_KEY),
    ok.

-doc """
At the end of a supervisor's `init/1`: OTP now starts `Children` children, one after the
other and each once, and then the start is over.
""".
-spec until_started(non_neg_integer()) -> ok.
until_started(0) ->
    clear();
until_started(Children) ->
    _ = put(?STARTS_LEFT_KEY, Children),
    ok.

-doc "Run `Start`, the start or restart of a static supervisor's child, in the supervisor.".
-spec child_start(fun(() -> Result)) -> Result.
child_start(Start) ->
    case get(?STARTS_LEFT_KEY) of
        undefined ->
            Start();
        Left ->
            try
                Start()
            after
                case Left of
                    1 ->
                        _ = erase(?STARTS_LEFT_KEY),
                        clear();
                    _ ->
                        put(?STARTS_LEFT_KEY, Left - 1)
                end
            end
    end.

-doc "Run `Start` in a pool, for which the processes of `Waiting` wait.".
-spec while_waited_for([pid()], fun(() -> Result)) -> Result.
while_waited_for([], Start) ->
    Start();
while_waited_for(Waiting, Start) ->
    Before = put(?BT_CALL_STACK_KEY, Waiting),
    try
        Start()
    after
        case Before of
            undefined -> clear();
            _ -> put(?BT_CALL_STACK_KEY, Before)
        end
    end.
