%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_eval_limits).

%%% **DDD Context:** Runtime Context

-moduledoc """
Per-evaluation resource limits for a workspace (BT-5418).

A workspace evaluation runs in its own worker process. Two limits stop a
runaway evaluation with a structured `resource_limit` error, and the
workspace keeps answering:

* **Heap.** The worker caps its own heap with [`limit_heap/1`](`limit_heap/1`),
  counted from what it already holds (the session state copied in at spawn),
  so the limit is on what the evaluation allocates. Deep recursion that is
  not a tail call grows the stack, which counts towards the heap. Binaries
  (large strings) live off the heap and are not counted. Past the limit the
  VM kills the worker, and the shell reports
  [`heap_limit_error/1`](`heap_limit_error/1`).
* **Output.** The worker holds an output budget in its process dictionary
  ([`start_output_budget/1`](`start_output_budget/1`)). `Transcript show:`
  and friends [`charge_output/1`](`charge_output/1`) against it, and the
  write that would overspend it raises
  [`output_limit_error/1`](`output_limit_error/1`) in the worker. Captured
  stdout is held to the same limit by `beamtalk_io_capture`, which refuses
  the worker's writes past it and reports the overflow
  ([`mark_output_exceeded/0`](`mark_output_exceeded/0`)). Either way the
  evaluation ends normally (its cleanup runs) and its result becomes the
  output-limit error ([`output_exceeded/0`](`output_exceeded/0`)), even if
  user code caught the error and carried on.

Limits are in MB; `0` means unlimited. A process with no budget (anything
but an evaluation worker) is never charged.
""".

-include("beamtalk.hrl").

-export([
    limit_heap/1,
    start_output_budget/1,
    output_limit_bytes/0,
    charge_output/1,
    mark_output_exceeded/0,
    output_exceeded/0,
    heap_limit_error/1,
    output_limit_error/1,
    mb_to_bytes/1
]).

-define(BUDGET_KEY, '$beamtalk_eval_output_budget').

-type mb() :: non_neg_integer().
-export_type([mb/0]).

-doc """
Cap the calling process's heap (and stack) at `LimitMb` MB more than it holds
now: the VM kills it, quietly, past that. `0` means unlimited. What it holds
is counted twice, since a garbage collection briefly holds a copy of it.
""".
-spec limit_heap(mb()) -> ok.
limit_heap(0) ->
    ok;
limit_heap(LimitMb) when is_integer(LimitMb), LimitMb > 0 ->
    {total_heap_size, HeldWords} = erlang:process_info(self(), total_heap_size),
    Words = 2 * HeldWords + mb_to_bytes(LimitMb) div erlang:system_info(wordsize),
    _ = erlang:process_flag(
        max_heap_size, #{size => Words, kill => true, error_logger => false}
    ),
    ok.

-doc """
Give the calling process (an evaluation worker) an output budget of `LimitMb`
MB. `0` means unlimited: no budget is kept.
""".
-spec start_output_budget(mb()) -> ok.
start_output_budget(0) ->
    _ = erase(?BUDGET_KEY),
    ok;
start_output_budget(LimitMb) when is_integer(LimitMb), LimitMb > 0 ->
    put(?BUDGET_KEY, {LimitMb, mb_to_bytes(LimitMb)}),
    ok.

-doc """
The calling process's output limit in bytes, or `unlimited` when it has no
budget.
""".
-spec output_limit_bytes() -> pos_integer() | unlimited.
output_limit_bytes() ->
    case get(?BUDGET_KEY) of
        {LimitMb, _Remaining} -> mb_to_bytes(LimitMb);
        undefined -> unlimited
    end.

-doc """
Charge `Bytes` of output against the calling process's budget. Raises
[`output_limit_error/1`](`output_limit_error/1`) when the budget cannot cover
it, and on every write after that. A process with no budget is not charged.
""".
-spec charge_output(non_neg_integer()) -> ok.
charge_output(Bytes) ->
    case get(?BUDGET_KEY) of
        undefined ->
            ok;
        {LimitMb, spent} ->
            beamtalk_error:raise(output_limit_error(LimitMb));
        {LimitMb, Remaining} when Bytes =< Remaining ->
            put(?BUDGET_KEY, {LimitMb, Remaining - Bytes}),
            ok;
        {LimitMb, _Remaining} ->
            put(?BUDGET_KEY, {LimitMb, spent}),
            beamtalk_error:raise(output_limit_error(LimitMb))
    end.

-doc """
Record that the calling process's output went past its limit somewhere it
could not be charged as it was written (captured stdout). Every later
[`charge_output/1`](`charge_output/1`) raises.
""".
-spec mark_output_exceeded() -> ok.
mark_output_exceeded() ->
    case get(?BUDGET_KEY) of
        {LimitMb, _Remaining} -> put(?BUDGET_KEY, {LimitMb, spent});
        undefined -> ok
    end,
    ok.

-doc """
`{true, LimitMb}` when the calling process's output went past its limit, so
its evaluation's result is the output-limit error; else `false`.
""".
-spec output_exceeded() -> {true, pos_integer()} | false.
output_exceeded() ->
    case get(?BUDGET_KEY) of
        {LimitMb, spent} -> {true, LimitMb};
        _ -> false
    end.

-doc """
The error for an evaluation killed while its heap limit was `LimitMb` MB.
Reaching the limit is the likely cause, not a certain one: a worker killed
from outside (an `exit(Pid, kill)` reaching it through a link) exits the
same way.
""".
-spec heap_limit_error(mb()) -> #beamtalk_error{}.
heap_limit_error(LimitMb) ->
    limit_error(
        io_lib:format(
            "Evaluation was killed, most likely for exceeding the process heap limit "
            "(~B MB): deep recursion, or a very large list or map?",
            [LimitMb]
        ),
        <<"eval-max-heap-mb">>
    ).

-doc "The error for an evaluation stopped at the output limit of `LimitMb` MB.".
-spec output_limit_error(mb()) -> #beamtalk_error{}.
output_limit_error(LimitMb) ->
    limit_error(
        io_lib:format(
            "Evaluation output limit (~B MB) reached: the evaluation wrote more than "
            "~B MB to Transcript or stdout and was stopped; output truncated",
            [LimitMb, LimitMb]
        ),
        <<"eval-max-output-mb">>
    ).

-doc "`Mb` megabytes (MiB) in bytes.".
-spec mb_to_bytes(mb()) -> non_neg_integer().
mb_to_bytes(Mb) ->
    Mb * 1024 * 1024.

-spec limit_error(iodata(), binary()) -> #beamtalk_error{}.
limit_error(Message, Key) ->
    Err0 = beamtalk_error:new(resource_limit, 'Workspace'),
    Err1 = beamtalk_error:with_message(Err0, beamtalk_error:chars_to_binary(Message)),
    beamtalk_error:with_hint(
        Err1,
        iolist_to_binary([
            <<"The workspace is still running. To allow more, set ">>,
            Key,
            <<
                " under [workspace] in beamtalk.toml (0 means unlimited) "
                "and restart the workspace (or the REPL)."
            >>
        ])
    ).
