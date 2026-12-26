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

A third limit is on what the evaluation leaves behind
([`check_copies/1`](`check_copies/1`), BT-7178). The variables of a session move
between processes with every evaluation, and a copy does not keep what they
share: a value that is reachable in many ways is there as many times
afterwards. A stored block holds the variables it reads, so blocks that each
use two or more earlier ones grow exponentially.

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
    mb_to_bytes/1,
    check_copies/1,
    try_copies/1,
    check_variables/2
]).

%% What `check_copies/1` lets a term take once it is copied. Past that, it may take
%% `?COPIES_FACTOR` times what it takes here, so data that shares nothing is never refused.
-define(COPIES_MB, 32).
-define(COPIES_FACTOR, 4).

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
        <<"max-heap-mb">>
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
        <<"max-output-mb">>
    ).

-doc """
Raise a `resource_limit` error when a session can't afford to keep `Term`. That is so when a
copy of it is large and

* takes far more memory than `Term` does here, because it shares much, or
* is large because of what blocks hold that other blocks hold. These grow with each input
  that stores such a block. The copy that the input got shares nothing any more, so the first
  rule does not see them.

What a block holds itself, such as a long list, doesn't count for the second rule. Nor does a
collection that is made larger by each input (`p := #(p, p)`): it is as large as it looks.

`erts_debug:flat_size/1` answers the size of the copy but visits every path to a value, which
never ends for 50 blocks that use each other. So this counts itself, and stops at the limit.
""".
-spec check_copies(term()) -> ok.
check_copies(Term) ->
    case try_copies(Term) of
        ok -> ok;
        {error, Error} -> beamtalk_error:raise(Error)
    end.

-doc "`check_copies/1` that answers the error.".
-spec try_copies(term()) -> ok | {error, #beamtalk_error{}}.
try_copies(Term) ->
    Limit = mb_to_bytes(?COPIES_MB) div erlang:system_info(wordsize),
    maybe
        true ?= is_larger(fun copied/2, Term, Limit),
        Here = erts_debug:size_shared(Term),
        %% The second rule visits all of the copy, so the first one goes before it.
        true ?=
            is_larger(fun copied/2, Term, max(Limit, ?COPIES_FACTOR * Here)) orelse
            is_larger(fun in_nested_blocks/2, Term, Limit),
        {error, copies_error()}
    else
        false -> ok
    end.

-spec is_larger(fun((term(), integer()) -> integer()), term(), pos_integer()) -> boolean().
is_larger(Count, Term, Words) ->
    try Count(Term, Words) of
        _Left -> false
    catch
        throw:copy_is_larger -> true
    end.

%% What is left of `Left` words after a copy of the term.
-spec copied(term(), integer()) -> integer().
copied(_Term, Left) when Left < 0 ->
    throw(copy_is_larger);
copied(Term, Left) ->
    count_parts(fun copied/2, Term, Left - own_words(Term)).

%% The same, for what a block in a block holds only.
-spec in_nested_blocks(term(), integer()) -> integer().
in_nested_blocks(Term, Left) when is_function(Term) ->
    count_parts(fun in_block/2, Term, Left);
in_nested_blocks(Term, Left) ->
    count_parts(fun in_nested_blocks/2, Term, Left).

-spec in_block(term(), integer()) -> integer().
in_block(Term, Left) when is_function(Term) ->
    copied(Term, Left);
in_block(Term, Left) ->
    count_parts(fun in_block/2, Term, Left).

-spec own_words(term()) -> non_neg_integer().
own_words([_ | _]) -> 2;
own_words(Term) when is_tuple(Term) -> tuple_size(Term) + 1;
own_words(Term) when is_map(Term) -> 2 * map_size(Term) + 3;
own_words(Term) when is_function(Term) -> 4;
own_words(_Term) -> 0.

-spec count_parts(fun((term(), integer()) -> integer()), term(), integer()) -> integer().
count_parts(Count, [Head | Tail], Left) ->
    %% The tail of a list has the same count, and stays a tail call.
    Count(Tail, Count(Head, Left));
count_parts(Count, Term, Left) when is_tuple(Term) ->
    count_elements(Count, Term, tuple_size(Term), Left);
count_parts(Count, Term, Left) when is_map(Term) ->
    maps:fold(fun(Key, Value, Acc) -> Count(Value, Count(Key, Acc)) end, Left, Term);
count_parts(Count, Term, Left) when is_function(Term) ->
    {env, Env} = erlang:fun_info(Term, env),
    Count(Env, Left);
count_parts(_Count, _Term, Left) ->
    Left.

-spec count_elements(fun((term(), integer()) -> integer()), tuple(), non_neg_integer(), integer()) ->
    integer().
count_elements(_Count, _Term, 0, Left) ->
    Left;
count_elements(Count, Term, N, Left) ->
    count_elements(Count, Term, N - 1, Count(element(N, Term), Left)).

-spec copies_error() -> #beamtalk_error{}.
copies_error() ->
    Err0 = beamtalk_error:new(resource_limit, 'Workspace'),
    Err1 = beamtalk_error:with_message(
        Err0,
        beamtalk_error:chars_to_binary(
            io_lib:format(
                "The result, the error or a variable holds the same values so many times that it would "
                "take more than ~B MB",
                [?COPIES_MB]
            )
        )
    ),
    beamtalk_error:with_hint(
        Err1,
        <<
            "The variables are as they were before the input. A stored block keeps a copy of the "
            "variables it reads, other stored blocks too, so blocks that each use two or more "
            "earlier ones double in size with each step. Write them as methods of a class."
        >>
    ).

-doc """
`check_copies/1` for the variables of a session after an input: `Changed` are those that the
input has set, `Kept` the others. Each of `Changed` is checked alone, and what blocks hold in
other blocks is counted for all together. If only `Kept` makes that too much, the error names
those that take the most: the session could not set any variable otherwise, and not say why.
""".
-spec check_variables(Changed :: map(), Kept :: map()) -> ok.
check_variables(Changed, _Kept) when map_size(Changed) =:= 0 ->
    ok;
check_variables(Changed, Kept) ->
    lists:foreach(fun check_copies/1, maps:values(Changed)),
    Limit = mb_to_bytes(?COPIES_MB) div erlang:system_info(wordsize),
    IsTooLarge = fun(Term) -> is_larger(fun in_nested_blocks/2, Term, Limit) end,
    case IsTooLarge(Changed) of
        true ->
            beamtalk_error:raise(copies_error());
        false ->
            IsTooLarge([Changed, Kept]) andalso beamtalk_error:raise(kept_error(Kept, Limit)),
            ok
    end.

-spec kept_error(map(), pos_integer()) -> #beamtalk_error{}.
kept_error(Kept, Limit) ->
    Sizes = [{nested_words(Value, Limit), Name} || {Name, Value} <- maps:to_list(Kept)],
    Largest = [atom_to_binary(N) || {Size, N} <- lists:reverse(lists:sort(Sizes)), Size > 0],
    Err = beamtalk_error:with_message(
        beamtalk_error:new(resource_limit, 'Workspace'),
        beamtalk_error:format_text(
            "The session's variables hold the same values so many times that they would take more "
            "than ~B MB. These take the most: ~ts",
            [?COPIES_MB, lists:join(<<", ">>, lists:sublist(Largest, 3))]
        )
    ),
    beamtalk_error:with_hint(
        Err,
        <<
            "The variables are as they were before the input. Set those that are named to nil "
            "first. A stored block keeps a copy of the variables it reads, other stored blocks too."
        >>
    ).

-spec nested_words(term(), pos_integer()) -> non_neg_integer().
nested_words(Term, Limit) ->
    try
        Limit - in_nested_blocks(Term, Limit)
    catch
        throw:copy_is_larger -> Limit
    end.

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
                " under [eval] in beamtalk.toml (0 means unlimited) "
                "and restart the workspace (or the REPL)."
            >>
        ])
    ).
