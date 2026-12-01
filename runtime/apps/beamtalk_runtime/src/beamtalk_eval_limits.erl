%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_eval_limits).

%%% **DDD Context:** Runtime Context

-moduledoc """
Per-evaluation resource limits for a workspace (BT-5418).

A workspace evaluation runs in its own worker process. Two limits stop a
runaway evaluation with a structured `resource_limit` error, and the
workspace keeps answering:

* **Heap.** The worker is spawned with `max_heap_size`
  ([`heap_spawn_opts/1`](`heap_spawn_opts/1`)). Deep recursion that is not a
  tail call grows the stack, which counts towards the heap, so it is stopped
  too. The VM kills the worker, and the shell reports
  [`heap_limit_error/1`](`heap_limit_error/1`).
* **Output.** The worker holds an output budget in its process dictionary
  ([`start_output_budget/1`](`start_output_budget/1`)). `Transcript show:`
  and friends [`charge_output/1`](`charge_output/1`) against it, and the
  write that would overspend it raises
  [`output_limit_error/1`](`output_limit_error/1`) in the worker. The
  evaluation's captured stdout is held to the same limit
  (`beamtalk_io_capture`).

Limits are in MB; `0` means unlimited. A process with no budget (anything
but an evaluation worker) is never charged.
""".

-include("beamtalk.hrl").

-export([
    start_output_budget/1,
    output_limit_bytes/0,
    charge_output/1,
    heap_spawn_opts/1,
    heap_limit_error/1,
    output_limit_error/1,
    mb_to_bytes/1
]).

-define(BUDGET_KEY, '$beamtalk_eval_output_budget').

-type mb() :: non_neg_integer().
-export_type([mb/0]).

-doc """
Give the calling process (an evaluation worker) an output budget of `LimitMb`
MB. `0` means unlimited: no budget is kept.
""".
-spec start_output_budget(mb()) -> ok.
start_output_budget(0) ->
    _ = erase(?BUDGET_KEY),
    ok;
start_output_budget(LimitMb) when is_integer(LimitMb), LimitMb > 0 ->
    Bytes = mb_to_bytes(LimitMb),
    put(?BUDGET_KEY, {LimitMb, Bytes}),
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
The `spawn_opt/2` options that cap a process's heap at `LimitMb` MB: the VM
kills it, quietly, when it grows past that. `[]` for `0` (unlimited).
""".
-spec heap_spawn_opts(mb()) -> [{max_heap_size, map()}].
heap_spawn_opts(0) ->
    [];
heap_spawn_opts(LimitMb) when is_integer(LimitMb), LimitMb > 0 ->
    Words = mb_to_bytes(LimitMb) div erlang:system_info(wordsize),
    [{max_heap_size, #{size => Words, kill => true, error_logger => false}}].

-doc "The error for an evaluation stopped at the heap limit of `LimitMb` MB.".
-spec heap_limit_error(mb()) -> #beamtalk_error{}.
heap_limit_error(LimitMb) ->
    limit_error(
        io_lib:format(
            "Evaluation exceeded the process heap limit (~B MB) and was stopped: "
            "deep recursion, or a very large value?",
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
                "and restart the workspace."
            >>
        ])
    ).
