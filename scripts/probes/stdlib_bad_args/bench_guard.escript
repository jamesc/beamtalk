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
%%
%% The variants above loop over constant arguments in module-local functions,
%% so the BEAM type pass can prove the argument's type and delete the inline
%% guard (ADR 0160, "Caveat found in review"): their inline figures are a lower
%% bound. BT-6207 adds the opaque variants, whose argument is read out of a
%% tuple at a run-time index (the compiler cannot know its type) and whose loop
%% functions are exported (no specialisation on the caller):
%%   plus_bare_o / plus_guard_o / at_bare_o / at_guard_o
%% BT-6210 adds the shapes the String/Binary/Symbol class PR introduces, over the same
%% opaque argument and a `is_reference` body: tag_bare_o (no guard), str_guard_o (`is_record(B, beamtalk_string, 2)`),
%% bin_guard_o (`is_binary(B) or is_record(...)`), sym_guard_o (`is_atom(B)` and not true/false/nil), sym_guard_sc_o (the BT-6249 short-circuit form).
%% Both sides of each pair pay for the same `element/2`, so the difference is
%% the guard alone.
%%
%% `escript bench_guard.escript generated OffDir OnDir [Ebin ...]` instead times
%% a real generated function: the `bt@stdlib@guard_probe` module compiled with
%% and without the ADR 0160 prologue (see
%% `core_erlang::argument_guard::tests::bench_modules`), called directly and
%% through `dispatch/3` with an opaque argument. The `Ebin` paths put the
%% runtime on the code path (the module's `on_load` registers its class).
-mode(compile).
-export([main/1, plus_bare_o/4, plus_guard_o/4, at_bare_o/4, at_guard_o/4,
         tag_bare_o/3, str_guard_o/3, bin_guard_o/3, bin_guard_sc_o/3, sym_guard_o/3, sym_guard_sc_o/3]).

-define(N, 20000000).
-define(RUNS, 7).

main(["generated", OffDir, OnDir | Ebins]) ->
    generated(OffDir, OnDir, Ebins);
main(_) ->
    L = lists:seq(1, 10),
    Strs = {{beamtalk_string, <<"ab">>}, {beamtalk_string, <<"cd">>}, {beamtalk_string, <<"e">>}, {beamtalk_string, <<>>}},
    Bins = {<<"ab">>, <<"cd">>, <<"e">>, <<>>},
    Syms = {abc, def, ghi, jkl},
    Results = [
        {plus_bare, best(fun() -> plus_bare(?N, 3, 4, 0) end)},
        {plus_guard, best(fun() -> plus_guard(?N, 3, 4, 0) end)},
        {plus_call, best(fun() -> plus_call(?N, 3, 4, 0) end)},
        {at_bare, best(fun() -> at_bare(?N, L, 5, 0) end)},
        {at_guard, best(fun() -> at_guard(?N, L, 5, 0) end)},
        {at_call, best(fun() -> at_call(?N, L, 5, 0) end)},
        {plus_bare_o, best(fun() -> plus_bare_o(?N, 3, {4, 5, 6, 7}, 0) end)},
        {plus_guard_o, best(fun() -> plus_guard_o(?N, 3, {4, 5, 6, 7}, 0) end)},
        {at_bare_o, best(fun() -> at_bare_o(?N, L, {2, 3, 4, 5}, 0) end)},
        {at_guard_o, best(fun() -> at_guard_o(?N, L, {2, 3, 4, 5}, 0) end)},
        {tag_bare_o_s, best(fun() -> tag_bare_o(?N, Strs, 0) end)},
        {str_guard_o, best(fun() -> str_guard_o(?N, Strs, 0) end)},
        {tag_bare_o_b, best(fun() -> tag_bare_o(?N, Bins, 0) end)},
        {bin_guard_o_s, best(fun() -> bin_guard_o(?N, Strs, 0) end)},
        {bin_guard_o_b, best(fun() -> bin_guard_o(?N, Bins, 0) end)},
        {bin_guard_sc_s, best(fun() -> bin_guard_sc_o(?N, Strs, 0) end)},
        {bin_guard_sc_b, best(fun() -> bin_guard_sc_o(?N, Bins, 0) end)},
        {tag_bare_o_y, best(fun() -> tag_bare_o(?N, Syms, 0) end)},
        {sym_guard_o, best(fun() -> sym_guard_o(?N, Syms, 0) end)},
        {sym_guard_sc_o, best(fun() -> sym_guard_sc_o(?N, Syms, 0) end)}
    ],
    [io:format("~-12s ~8.2f ns/op~n", [K, V * 1000 / ?N]) || {K, V} <- Results],
    Base = fun(K) -> proplists:get_value(K, Results) end,
    io:format("~nExtra cost per call vs bare (ns):~n"),
    [io:format("  ~-12s ~6.2f~n", [K, (Base(K) - Base(B)) * 1000 / ?N])
     || {K, B} <- [{plus_guard, plus_bare}, {plus_call, plus_bare}, {at_guard, at_bare}, {at_call, at_bare},
                   {plus_guard_o, plus_bare_o}, {at_guard_o, at_bare_o},
                   {str_guard_o, tag_bare_o_s}, {bin_guard_o_s, tag_bare_o_s}, {bin_guard_o_b, tag_bare_o_b},
                   {bin_guard_sc_s, tag_bare_o_s}, {bin_guard_sc_b, tag_bare_o_b},
                   {sym_guard_o, tag_bare_o_y}, {sym_guard_sc_o, tag_bare_o_y}]].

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

%% Opaque variants: the argument is `element(_, T)` of a tuple the caller
%% supplies, so its type is unknown to the compiler.
plus_bare_o(0, _, _, Acc) -> Acc;
plus_bare_o(I, A, T, Acc) ->
    B = element((I band 3) + 1, T),
    plus_bare_o(I - 1, A, T, Acc bxor (A + B)).

plus_guard_o(0, _, _, Acc) -> Acc;
plus_guard_o(I, A, T, Acc) ->
    B = element((I band 3) + 1, T),
    case is_number(B) of
        true -> plus_guard_o(I - 1, A, T, Acc bxor (A + B));
        false -> error(type_error)
    end.

at_bare_o(0, _, _, Acc) -> Acc;
at_bare_o(I, L, T, Acc) ->
    N = element((I band 3) + 1, T),
    at_bare_o(I - 1, L, T, Acc bxor lists:nth(N, L)).

at_guard_o(0, _, _, Acc) -> Acc;
at_guard_o(I, L, T, Acc) ->
    N = element((I band 3) + 1, T),
    case is_integer(N) of
        true -> at_guard_o(I - 1, L, T, Acc bxor lists:nth(N, L));
        false -> error(type_error)
    end.

%% BT-6210: the String / Binary / Symbol guard shapes. The body (`use_/1`, one cheap BIF) is shared
%% by the bare and guarded loops, so the difference is the guard.
use_(B) ->
    case erlang:is_reference(B) of
        true -> 1;
        false -> 0
    end.

tag_bare_o(0, _, Acc) -> Acc;
tag_bare_o(I, T, Acc) ->
    B = element((I band 3) + 1, T),
    tag_bare_o(I - 1, T, Acc bxor use_(B)).

str_guard_o(0, _, Acc) -> Acc;
str_guard_o(I, T, Acc) ->
    B = element((I band 3) + 1, T),
    case is_record(B, beamtalk_string, 2) of
        true -> str_guard_o(I - 1, T, Acc bxor use_(B));
        false -> error(type_error)
    end.

bin_guard_o(0, _, Acc) -> Acc;
bin_guard_o(I, T, Acc) ->
    B = element((I band 3) + 1, T),
    case is_binary(B) or is_record(B, beamtalk_string, 2) of
        true -> bin_guard_o(I - 1, T, Acc bxor use_(B));
        false -> error(type_error)
    end.

%% Short-circuit form of the Binary test: a bare binary costs one test.
bin_guard_sc_o(0, _, Acc) -> Acc;
bin_guard_sc_o(I, T, Acc) ->
    B = element((I band 3) + 1, T),
    case is_binary(B) of
        true -> bin_guard_sc_o(I - 1, T, Acc bxor use_(B));
        false ->
            case is_record(B, beamtalk_string, 2) of
                true -> bin_guard_sc_o(I - 1, T, Acc bxor use_(B));
                false -> error(type_error)
            end
    end.

sym_guard_o(0, _, Acc) -> Acc;
sym_guard_o(I, T, Acc) ->
    B = element((I band 3) + 1, T),
    case is_atom(B) and (B =/= true) and (B =/= false) and (B =/= nil) of
        true -> sym_guard_o(I - 1, T, Acc bxor use_(B));
        false -> error(type_error)
    end.

%% BT-6249: the short-circuit form the generator now emits for a Symbol parameter:
%% `is_atom` first, then one `case` on the three non-Symbol atoms.
sym_guard_sc_o(0, _, Acc) -> Acc;
sym_guard_sc_o(I, T, Acc) ->
    B = element((I band 3) + 1, T),
    Ok = case is_atom(B) of
             true ->
                 case B of
                     nil -> false;
                     true -> false;
                     false -> false;
                     _ -> true
                 end;
             false -> false
         end,
    case Ok of
        true -> sym_guard_sc_o(I - 1, T, Acc bxor use_(B));
        false -> error(type_error)
    end.

%% ── A real generated function ────────────────────────────────────────────────
-define(GM, 'bt@stdlib@guard_probe').

generated(OffDir, OnDir, Ebins) ->
    [code:add_pathz(E) || E <- Ebins],
    Off = measure_generated(OffDir),
    On = measure_generated(OnDir),
    io:format("generated `GuardProbe at: index :: Integer` (best of ~p, ~p calls, opaque argument)~n", [?RUNS, ?N]),
    [io:format("  ~-22s off ~7.2f ns   on ~7.2f ns   extra ~6.2f ns~n",
               [K, O, N1, N1 - O])
     || {K, O, N1} <- lists:zipwith(fun({K, O}, {_, N1}) -> {K, O, N1} end, Off, On)].

measure_generated(Dir) ->
    code:purge(?GM),
    code:delete(?GM),
    code:purge(?GM),
    {module, ?GM} = code:load_abs(filename:join(Dir, "bt@stdlib@guard_probe")),
    T = {2, 3, 4, 5},
    [{"direct at:/2", ns(best(fun() -> direct(?N, T, 0) end))},
     {"dispatch/3", ns(best(fun() -> via_dispatch(?N, T, 0) end))}].

ns(Micros) -> Micros * 1000 / ?N.

direct(0, _, Acc) -> Acc;
direct(I, T, Acc) ->
    direct(I - 1, T, Acc bxor ?GM:'__method_at:'(self_placeholder, element((I band 3) + 1, T))).

via_dispatch(0, _, Acc) -> Acc;
via_dispatch(I, T, Acc) ->
    via_dispatch(I - 1, T, Acc bxor ?GM:dispatch('at:', [element((I band 3) + 1, T)], self_placeholder)).
