#!/usr/bin/env escript
%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

%% BT-5918: actor-state home, measured through a REAL, warmed, long-lived gen_server.
%%
%% Each workload is a real compiled Beamtalk actor (`beamtalk build` output: the real
%% generated handle_call, safe_dispatch, install/uninstall of the cell, notify_state_change,
%% reply encoding). Variant `sq` is the compiler's output unchanged. `o1` and `o2` are the
%% same .core rewritten by `lower_actor_state.py` (see its header for exactly what is
%% rewritten), compiled with erlc, renamed so all variants live in one VM.
%%
%% Per variant and workload it reports, from a single actor process that is warmed first:
%%   - latency of one synchronous call from one client: median and p99, ns
%%   - throughput at saturation: N concurrent client processes calling the same actor
%%   - minor GCs of the actor process per 1,000 calls (latency run and saturation run)
%% Every variant must return the same answers and end in the same actor state, or the
%% run aborts.
%%
%% Usage (see runtime/perf/actor_real_bench/README.md for how the beams are built):
%%   escript runtime/perf/bench_actor_real.escript <runtime lib dir> <variant dir> \
%%       <rounds> <latency calls> <saturation ms> <callers> <workload>...
%%   <variant dir> holds <module>.beam (sq), <module>_o1.beam, <module>_o2.beam
%%   workload: gate1 | selfsend | orch | eventstore
-include("../apps/beamtalk_runtime/include/beamtalk_sentinel_tags.hrl").
-define(VARIANTS, [sq, ctl, o1, o2]).

main([Lib, Dir, RoundsS, CallsS, SatMsS, CallersS | Workloads]) ->
    [code:add_pathz(D) || D <- filelib:wildcard(Lib ++ "/*/ebin")],
    [code:add_pathz(D) || D <- filelib:wildcard(Dir ++ "/*/")],
    code:add_pathz(Dir),
    {ok, _} = application:ensure_all_started(beamtalk_runtime),
    {ok, _} = application:ensure_all_started(beamtalk_stdlib),
    Rounds = list_to_integer(RoundsS),
    Calls = list_to_integer(CallsS),
    SatMs = list_to_integer(SatMsS),
    Callers = list_to_integer(CallersS),
    io:format("OTP ~s, schedulers ~p, rounds ~p, latency calls ~p, saturation ~p ms x ~p callers~n", [
        erlang:system_info(otp_release), erlang:system_info(schedulers_online), Rounds, Calls, SatMs, Callers
    ]),
    io:format("~-14s ~-4s ~9s ~9s ~7s ~11s ~7s ~9s ~9s~n", [
        workload, var, "med ns", "p99 ns", "vs sq", "calls/s", "vs sq", "GC/1k lat", "GC/1k sat"
    ]),
    [run(list_to_atom(W), Rounds, Calls, SatMs, Callers) || W <- Workloads].

%%% Workloads: {module, spawn args, [{Selector, Args}] cycled per call}.
spec(gate1) -> {'bt@rb@rb_gate1', [], [{body, []}]};
spec(selfsend) -> {'bt@rb@rb_self_send', [], [{'process:', [7]}]};
%% shaped on symphony's Orchestrator.onCodexEvent:event: (see rb_orch_shaped.bt)
spec(orch) -> {'bt@rb@rb_orch_shaped', [], [{'onEvent:tokens:', [<<"a">>, 5]}, {'onEvent:tokens:', [<<"b">>, 3]}]};
%% shaped on exdura's EventStore.appendEvents:events: (see rb_event_store_shaped.bt)
spec(eventstore) -> {'bt@rb@rb_event_store_shaped', [], [{'appendTo:events:', [<<"wf-1">>, [1, 2, 3]]}, {'appendTo:events:', [<<"wf-2">>, [1, 2]]}]}.

modname(M, sq) -> M;
modname(M, V) -> list_to_atom(atom_to_list(M) ++ "_" ++ atom_to_list(V)).

run(W, Rounds, Calls, SatMs, Callers) ->
    {Mod, SpawnArgs, Msgs} = spec(W),
    %% one long-lived actor per variant, spawned once and warmed
    Actors = [{V, spawn_actor(modname(Mod, V), SpawnArgs)} || V <- ?VARIANTS],
    agree(W, Actors, Msgs),
    [warm(A, Msgs, 20000) || {_, A} <- Actors],
    Rot = [rotate(?VARIANTS, I rem length(?VARIANTS)) || I <- lists:seq(0, Rounds - 1)],
    Res = lists:foldl(
        fun(Order, Acc) ->
            lists:foldl(
                fun(V, A) ->
                    Obj = proplists:get_value(V, Actors),
                    {Med, P99, GcLat} = latency(Obj, Msgs, Calls),
                    {Cps, GcSat} = saturate(Obj, Msgs, SatMs, Callers),
                    maps:update_with(V, fun(L) -> [{Med, P99, GcLat, Cps, GcSat} | L] end, [{Med, P99, GcLat, Cps, GcSat}], A)
                end,
                Acc,
                Order
            )
        end,
        #{},
        Rot
    ),
    Med = fun(V, I) -> median([element(I, X) || X <- maps:get(V, Res)]) end,
    BaseLat = Med(sq, 1),
    BaseCps = Med(sq, 4),
    [
        io:format("~-14s ~-4s ~9.1f ~9.1f ~6.3fx ~11.1f ~6.3fx ~9.2f ~9.2f~n", [
            W, V, Med(V, 1) * 1.0, Med(V, 2) * 1.0, Med(V, 1) / BaseLat, Med(V, 4) * 1.0, Med(V, 4) / BaseCps, Med(V, 3), Med(V, 5)
        ])
     || V <- ?VARIANTS
    ],
    [stop(A) || {_, A} <- Actors],
    ok.

spawn_actor(Mod, []) -> Mod:spawn();
spawn_actor(Mod, Args) -> apply(Mod, spawn, Args).

stop({beamtalk_object, _, _, Pid}) -> catch gen_server:stop(Pid, normal, 5000).

send({beamtalk_object, _, _, _} = O, {Sel, Args}) -> beamtalk_message_dispatch:send(O, Sel, Args).

warm(O, Msgs, N) -> loop(O, Msgs, N).

loop(_, _, 0) -> ok;
loop(O, [M | _] = Msgs, N) -> _ = send(O, M), loop(O, Msgs, N - 1).

%% Every variant answers the same values and ends with the same state after the same calls.
agree(W, Actors, Msgs) ->
    Outs = [{V, [send(O, M) || _ <- lists:seq(1, 50), M <- Msgs], state_of(O)} || {V, O} <- Actors],
    [{_, R0, S0} | Rest] = Outs,
    [
        case {R, S} of
            {R0, S0} -> ok;
            _ ->
                io:format("MISMATCH ~p ~p~n  sq ~p ~p~n  ~p ~p ~p~n", [W, V, R0, S0, V, R, S]),
                halt(3)
        end
     || {V, R, S} <- Rest
    ],
    ok.

state_of({beamtalk_object, _, _, Pid}) ->
    St = sys:get_state(Pid),
    maps:filter(fun(K, _) -> is_atom(K) andalso not lists:member(K, [?BT_CLASS_MOD_KEY, '__shape_version__']) end, St).

%% Minor + major GCs of the actor process per 1,000 calls, counted by a tracer in a separate
%% pass (tracing perturbs timing, so it is never on during the timed runs).
gc_per_1k({beamtalk_object, _, _, Pid} = O, Msgs, Callers, N) ->
    Me = self(),
    Tracer = spawn_link(fun() -> tcount(0, Me) end),
    erlang:trace(Pid, true, [garbage_collection, {tracer, Tracer}]),
    Per = N div Callers,
    [spawn_link(fun() -> loop(O, Msgs, Per), Me ! fin end) || _ <- lists:seq(1, Callers)],
    [receive fin -> ok end || _ <- lists:seq(1, Callers)],
    erlang:trace(Pid, false, [garbage_collection]),
    Tracer ! {report, Me},
    receive {gcs, G} -> G * 1000 / (Per * Callers) end.

tcount(N, Me) ->
    receive
        {trace, _, gc_minor_start, _} -> tcount(N + 1, Me);
        {trace, _, gc_major_start, _} -> tcount(N + 1, Me);
        {report, To} -> To ! {gcs, N};
        _ -> tcount(N, Me)
    end.

latency({beamtalk_object, _, _, Pid} = O, Msgs, N) ->
    _ = Pid,
    Samples = lat_loop(O, Msgs, N, []),
    S = lists:sort(Samples),
    {pct(S, 0.5) * 1.0, pct(S, 0.99) * 1.0, gc_per_1k(O, Msgs, 1, 20000)}.

lat_loop(_, _, 0, Acc) -> Acc;
lat_loop(O, [M | _] = Msgs, N, Acc) ->
    T0 = erlang:monotonic_time(nanosecond),
    _ = send(O, M),
    T1 = erlang:monotonic_time(nanosecond),
    lat_loop(O, Msgs, N - 1, [T1 - T0 | Acc]).

saturate({beamtalk_object, _, _, Pid} = O, Msgs, Ms, Callers) ->
    Parent = self(),
    _ = Pid,
    Stop = erlang:monotonic_time(millisecond) + Ms,
    [spawn_link(fun() -> Parent ! {done, sat_loop(O, Msgs, Stop, 0)} end) || _ <- lists:seq(1, Callers)],
    Total = lists:sum([
        receive
            {done, C} -> C
        end
     || _ <- lists:seq(1, Callers)
    ]),
    {Total * 1000 / Ms, gc_per_1k(O, Msgs, Callers, 20000)}.

sat_loop(O, [M | _] = Msgs, Stop, N) ->
    case erlang:monotonic_time(millisecond) >= Stop of
        true -> N;
        false -> _ = send(O, M), sat_loop(O, Msgs, Stop, N + 1)
    end.

rotate(L, N) -> {A, B} = lists:split(N, L), B ++ A.
median(L) -> pct(lists:sort(L), 0.5).
pct(Sorted, P) -> lists:nth(max(1, round(P * length(Sorted))), Sorted).
