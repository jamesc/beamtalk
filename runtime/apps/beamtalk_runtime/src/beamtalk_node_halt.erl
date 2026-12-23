%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_node_halt).

%%% **DDD Context:** Runtime Context — Program Execution

-moduledoc """
The halt of a node that a program owns, which a child program cannot hold up.

`erlang:halt/1` waits until the output queued to every port is written. A child
program that no longer reads its input never lets that happen (BT-6929). The
emulator can only limit the wait for all ports at once (`+zhft`), which would cut
off a slow reader of the program's own result and change the exit status.

So this module waits before the halt: for a child until it has read nothing for
five seconds, for anything else (standard output, a socket) as long as it takes.
Only if a child is stuck does the node halt without the emulator's own wait.
""".

-export([halt/1, halt_if_stuck/1]).
-ifdef(TEST).
-export([await_children/1]).
-endif.

%% How long a child may read nothing before its output is dropped (ms).
-define(CHILD_TIMEOUT_MS, 5000).
%% A port sends no message when its queue shrinks.
-define(POLL_MS, 10).

-doc "Halt with status `Code`. Output that a stuck child does not read is dropped.".
-spec halt(0..255) -> no_return().
halt(Code) ->
    halt_if_stuck(Code),
    erlang:halt(Code).

-doc """
Halt with status `Code` if a child is stuck, otherwise answer `ok`.

`beamtalk_runtime_app:stop/1` calls it in a graceful stop, whose own halt comes
later, in `init`, and cannot be told about a stuck child.
""".
-spec halt_if_stuck(0..255) -> ok.
halt_if_stuck(Code) ->
    Pending = pending(),
    case await_children(Pending, ?CHILD_TIMEOUT_MS) of
        drained ->
            ok;
        stuck ->
            await_others(Pending),
            erlang:halt(Code, [{flush, false}])
    end.

-ifdef(TEST).
-spec await_children(non_neg_integer()) -> drained | stuck.
await_children(Timeout) ->
    await_children(pending(), Timeout).
-endif.

%% The ports with queued output, and how much each was given so far. Only that
%% much is waited for: a process may go on writing.
-spec pending() -> #{port() => non_neg_integer()}.
pending() ->
    maps:from_list([
        {Port, Given}
     || Port <- erlang:ports(),
        {output, Given} <- [erlang:port_info(Port, output)],
        unwritten(Port, Given)
    ]).

-spec unwritten(port(), non_neg_integer()) -> boolean().
unwritten(Port, Given) ->
    case written(Port) of
        all -> false;
        Written -> Written < Given
    end.

%% How much of its output a port has written; `all` if nothing is queued or the
%% port is gone.
-spec written(port()) -> integer() | all.
written(Port) ->
    case {erlang:port_info(Port, queue_size), erlang:port_info(Port, output)} of
        {{queue_size, Queued}, {output, Given}} when Queued > 0 -> Given - Queued;
        _ -> all
    end.

-spec is_child(port()) -> boolean().
is_child(Port) ->
    case erlang:port_info(Port, os_pid) of
        {os_pid, Pid} when is_integer(Pid) -> true;
        _ -> false
    end.

%% The children are waited for one after the other, so several stuck ones would
%% add up; the first one settles it.
-spec await_children(#{port() => non_neg_integer()}, non_neg_integer()) -> drained | stuck.
await_children(Pending, Timeout) ->
    Children = [Child || {Port, _} = Child <- maps:to_list(Pending), is_child(Port)],
    case lists:all(fun({Port, Given}) -> await(Port, Given, Timeout) end, Children) of
        true -> drained;
        false -> stuck
    end.

-spec await_others(#{port() => non_neg_integer()}) -> ok.
await_others(Pending) ->
    lists:foreach(
        fun({Port, Given}) -> is_child(Port) orelse await(Port, Given, infinity) end,
        maps:to_list(Pending)
    ).

%% Whether the port wrote what it had been given, unless it wrote nothing for `Timeout`.
-spec await(port(), non_neg_integer(), timeout()) -> boolean().
await(Port, Given, Timeout) ->
    await(Port, Given, Timeout, written(Port), erlang:monotonic_time(millisecond)).

await(Port, Given, Timeout, Before, Since) ->
    Now = erlang:monotonic_time(millisecond),
    case written(Port) of
        Written when Written =:= all; Written >= Given ->
            true;
        Before when is_integer(Timeout), Now - Since >= Timeout ->
            false;
        Written ->
            receive
            after ?POLL_MS -> ok
            end,
            Progress =
                case Written of
                    Before -> Since;
                    _ -> Now
                end,
            await(Port, Given, Timeout, Written, Progress)
    end.
