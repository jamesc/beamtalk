#!/usr/bin/env escript
%%! -smp enable
%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0
%%
%% Micro-benchmark: cost of a type guard on the argument of `Integer +` and
%% `List at:` (BT-6065 question 4). Each variant is a tight loop of 20M calls.
%%
%% Variants, each looped N times over a fixed argument:
%%   plus_bare     A + B                       (what a guard-less primitive does)
%%   plus_guard    is_number(B) check, then A + B   (inline guard, generated-clause shape)
%%   plus_call     guard in a separate non-inlined function (a generated check helper)
%%   at_bare       lists:nth(N, L)
%%   at_guard      is_integer(N) andalso N >= 1 check, then lists:nth
%%   at_call       guard in a separate non-inlined function
-mode(compile).
-export([main/1]).

-define(N, 20000000).
-define(RUNS, 7).

main(_) ->
    L = lists:seq(1, 10),
    Results = [
        {plus_bare, best(fun() -> plus_bare(?N, 3, 4, 0) end)},
        {plus_guard, best(fun() -> plus_guard(?N, 3, 4, 0) end)},
        {plus_call, best(fun() -> plus_call(?N, 3, 4, 0) end)},
        {at_bare, best(fun() -> at_bare(?N, L, 5, 0) end)},
        {at_guard, best(fun() -> at_guard(?N, L, 5, 0) end)},
        {at_call, best(fun() -> at_call(?N, L, 5, 0) end)}
    ],
    [io:format("~-12s ~8.2f ns/op~n", [K, V * 1000 / ?N]) || {K, V} <- Results],
    Base = fun(K) -> proplists:get_value(K, Results) end,
    io:format("~nExtra cost per call vs bare (ns):~n"),
    [io:format("  ~-12s ~6.2f~n", [K, (Base(K) - Base(B)) * 1000 / ?N])
     || {K, B} <- [{plus_guard, plus_bare}, {plus_call, plus_bare}, {at_guard, at_bare}, {at_call, at_bare}]].

%% best-of-RUNS wall time in microseconds
best(F) ->
    lists:min([element(1, timer:tc(F)) || _ <- lists:seq(1, ?RUNS)]).

plus_bare(0, _, _, Acc) -> Acc;
plus_bare(I, A, B, Acc) -> plus_bare(I - 1, A, B, Acc bxor (A + B)).

plus_guard(0, _, _, Acc) -> Acc;
plus_guard(I, A, B, Acc) when is_number(B) -> plus_guard(I - 1, A, B, Acc bxor (A + B));
plus_guard(_, _, _, _) -> error(type_error).

plus_call(0, _, _, Acc) -> Acc;
plus_call(I, A, B, Acc) ->
    ok = check_number(B),
    plus_call(I - 1, A, B, Acc bxor (A + B)).

at_bare(0, _, _, Acc) -> Acc;
at_bare(I, L, N, Acc) -> at_bare(I - 1, L, N, Acc bxor lists:nth(N, L)).

at_guard(0, _, _, Acc) -> Acc;
at_guard(I, L, N, Acc) when is_integer(N), N >= 1 ->
    at_guard(I - 1, L, N, Acc bxor lists:nth(N, L));
at_guard(_, _, _, _) -> error(type_error).

at_call(0, _, _, Acc) -> Acc;
at_call(I, L, N, Acc) ->
    ok = check_index(N),
    at_call(I - 1, L, N, Acc bxor lists:nth(N, L)).

-compile({inline, []}).
-compile({no_inline, [check_number/1, check_index/1]}).
check_number(B) when is_number(B) -> ok;
check_number(_) -> error(type_error).
check_index(N) when is_integer(N), N >= 1 -> ok;
check_index(_) -> error(type_error).
