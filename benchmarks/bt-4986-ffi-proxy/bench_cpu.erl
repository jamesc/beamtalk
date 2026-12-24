%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0
%% BT-4986 spike: server scheduler time per GET (microstate accounting in the
%% server node), a fixed number of requests on 1 and on 10 connections.
-module(bench_cpu).
-export([main/0, reset/0, read/0]).
main() ->
    [Tag | _] = init:get_plain_arguments(),
    Peer = bench_peer:start(buccaneer),
    {ok, Port} = bench_peer:call(Peer, bench_node, start_server, [#{tls => false}]),
    bench_load:wait_ready(Port, false, 120000),
    _ = run(Port, 10, 3000),
    [begin
         _ = run(Port, C, 1000),
         ok = bench_peer:call(Peer, ?MODULE, reset, []),
         {T, ok} = timer:tc(fun() -> run(Port, C, N) end),
         M = bench_peer:call(Peer, ?MODULE, read, []),
         R = C * N,
         io:format("CPU ~s c~p wall_us ~.2f emulator_us ~.3f gc_us ~.3f port_us ~.3f~n",
                   [Tag, C, T / R | [maps:get(K, M) / R || K <- [emulator, gc, port]]])
     end || _ <- [1, 2, 3], {C, N} <- [{1, 15000}, {10, 6000}]],
    halt(0).
run(Port, Conns, N) ->
    Req = bench_http:get(<<"/">>),
    Ps = [spawn_monitor(fun() ->
        {ok, C} = bench_conn:connect(Port, false),
        loop(C, Req, N, <<>>), bench_conn:close(C) end) || _ <- lists:seq(1, Conns)],
    [receive {'DOWN', Ref, process, P, Why} -> normal = Why end || {P, Ref} <- Ps],
    ok.
loop(_, _, 0, _) -> ok;
loop(C, Req, N, B) ->
    ok = bench_conn:send(C, Req),
    {ok, {200, _, _}, R} = bench_http:read_response(C, B),
    loop(C, Req, N - 1, R).
reset() ->
    erlang:system_flag(microstate_accounting, reset),
    erlang:system_flag(microstate_accounting, true), ok.
read() ->
    erlang:system_flag(microstate_accounting, false),
    Cs = [Cn || #{type := scheduler, counters := Cn} <- erlang:statistics(microstate_accounting)],
    maps:from_list([{K, erlang:convert_time_unit(lists:sum([maps:get(K, X) || X <- Cs]), perf_counter, nanosecond) / 1000}
                    || K <- [emulator, gc, port]]).
