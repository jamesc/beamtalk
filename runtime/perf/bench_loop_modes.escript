#!/usr/bin/env escript
%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

%% Relative to this script (epp resolves it from the script's directory).
-include("../apps/beamtalk_runtime/include/beamtalk_sentinel_tags.hrl").

%% BT-5918: are the Hybrid and TupleAcc loop modes worth their verifier cost?
%% Times the existing simulations in `bench_block_threading.erl` (hand-written Erlang
%% of each calling convention) against the always-correct `StateAcc` map fallback and
%% against `DirectParams`, interleaved, each call in a fresh process.
%%
%%   StateAcc      locals and fields ride one map through the loop
%%   DirectParams  locals are loop parameters (no field written in the body)
%%   TupleAcc      a flat tuple accumulator in a list fold
%%   Hybrid        locals and the written field are loop parameters, the map is
%%                 rebuilt once at loop exit (`mixed_full_extract`)
%%
%% Usage:
%%   erlc -I runtime/apps -o $TMPDIR runtime/perf/bench_block_threading.erl
%%   escript runtime/perf/bench_loop_modes.escript $TMPDIR <batches> [min heap words]
main([Dir, BatchesS]) -> main([Dir, BatchesS, "0"]);
main([Dir, BatchesS, HeapS]) ->
    true = code:add_patha(Dir),
    Batches = list_to_integer(BatchesS),
    Heap = list_to_integer(HeapS),
    N = 1000000,
    List = lists:seq(1, 100000),
    Cell = fun(Kind) -> fun() -> cell_field_loop(Kind, N) end end,
    Rows = [
        {"counted loop, 1 local", [
            {"StateAcc", N, fun() -> bench_block_threading:sum_stateacc(N) end},
            {"DirectParams", N, fun() -> bench_block_threading:sum_direct_params(N) end},
            {"native", N, fun() -> bench_block_threading:sum_native(N) end}]},
        {"local + 1 field loop", [
            {"StateAcc (status quo fallback)", N, fun() -> bench_block_threading:mixed_stateacc(N) end},
            {"Hybrid (fields as loop params)", N, fun() -> bench_block_threading:mixed_full_extract(N) end},
            {"opt 1: cell get/put + DirectParams local", N, Cell(bare)},
            {"opt 1: cell get/put, tagged cell", N, Cell(tagged)},
            {"native", N, fun() -> bench_block_threading:mixed_native(N) end}]},
        {"do: with a local", [
            {"StateAcc", length(List), fun() -> bench_block_threading:do_stateacc_mutation(List) end},
            {"TupleAcc", length(List), fun() -> bench_block_threading:do_tuple_acc_mutation(List) end},
            {"native", length(List), fun() -> bench_block_threading:do_native_mutation(List) end}]},
        {"collect: with a local", [
            {"StateAcc", length(List), fun() -> bench_block_threading:collect_stateacc_mutation(List) end},
            {"TupleAcc", length(List), fun() -> bench_block_threading:collect_tuple_acc_mutation(List) end}]},
        {"inject:into:", [
            {"StateAcc", length(List), fun() -> bench_block_threading:fold_stateacc_mutation(List) end},
            {"TupleAcc", length(List), fun() -> bench_block_threading:fold_tuple_acc_mutation(List) end}]}
    ],
    Flat = [{G ++ " / " ++ M, G, U, F} || {G, Ms} <- Rows, {M, U, F} <- Ms],
    io:format("OTP ~s, schedulers_online ~p, batches ~p, min_heap_size ~p~n", [
        erlang:system_info(otp_release), erlang:system_info(schedulers_online), Batches, Heap]),
    io:format("~-62s ~9s ~9s ~9s ~9s~n", [row, "med ns/it", "min", "max", "vs first"]),
    Samples = lists:foldl(
        fun(I, Acc) ->
            lists:foldl(
                fun({L, _, U, F}, A) ->
                    T = timed(F, Heap) / U,
                    maps:update_with(L, fun(X) -> [T | X] end, [T], A)
                end,
                Acc, rotate(Flat, I rem length(Flat)))
        end, #{}, lists:seq(0, Batches - 1)),
    lists:foldl(
        fun({L, G, _, _}, Base) ->
            S = lists:sort(maps:get(L, Samples)),
            Med = lists:nth(max(1, round(0.5 * length(S))), S),
            B = case Base of {G, M} -> M; _ -> Med end,
            io:format("~-62s ~9.2f ~9.2f ~9.2f ~8.2fx~n", [L, Med, hd(S), lists:last(S), Med / B]),
            {G, B}
        end, none, Flat),
    ok.

%% Option 1 for a loop that writes one field and one local: the local is a loop
%% parameter (DirectParams), the field is a cell read and a cell write per iteration.
cell_field_loop(Kind, N) ->
    Base = #{?BT_CLASS_TAG_KEY => 'MyActor', ?BT_CLASS_MOD_KEY => test, '__methods__' => #{}, n => 0},
    case Kind of
        bare -> erlang:put(cell, Base), cell_bare(1, N), maps:get(n, erlang:get(cell));
        tagged -> erlang:put('$bt_actor_state', {self(), Base}), cell_tagged(1, N), maps:get(n, element(2, erlang:get('$bt_actor_state')))
    end.
cell_bare(I, N) when I > N -> ok;
cell_bare(I, N) ->
    M = erlang:get(cell),
    erlang:put(cell, maps:put(n, maps:get(n, M) + 1, M)),
    cell_bare(I + 1, N).
cell_tagged(I, N) when I > N -> ok;
cell_tagged(I, N) ->
    {O, M} = erlang:get('$bt_actor_state'),
    erlang:put('$bt_actor_state', {O, maps:put(n, maps:get(n, M) + 1, M)}),
    cell_tagged(I + 1, N).

timed(F, Heap) ->
    Parent = self(), Ref = make_ref(),
    Opts = case Heap of 0 -> []; _ -> [{min_heap_size, Heap}] end,
    {Pid, MRef} = spawn_opt(
        fun() -> T0 = erlang:monotonic_time(nanosecond), _ = F(), Parent ! {Ref, erlang:monotonic_time(nanosecond) - T0} end,
        [monitor | Opts]
    ),
    receive
        {Ref, T} -> erlang:demonitor(MRef, [flush]), T;
        {'DOWN', MRef, process, Pid, Why} -> io:format("worker died: ~p~n", [Why]), halt(4)
    end.

rotate(L, N) -> {A, B} = lists:split(N, L), B ++ A.
