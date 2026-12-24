%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0
%% BT-4986 spike: proxy calls per request with target, caller and argument kinds,
%% over every process of the server node. bench_ffi [h1|h2]
-module(bench_ffi).
-export([main/0, begin_trace/0, end_trace/0]).
-define(N, 50).
-define(P, beamtalk_erlang_proxy).
main() ->
    [Kind | _] = init:get_plain_arguments(),
    Peer = bench_peer:start(buccaneer),
    {ok, Port} = bench_peer:call(Peer, bench_node, start_server, [#{tls => false}]),
    bench_load:wait_ready(Port, false, 120000),
    Run = case Kind of
        "h1" ->
            {ok, C} = bench_conn:connect(Port, false),
            Req = bench_http:get(<<"/">>),
            put(buf, <<>>),
            fun(K) -> [begin ok = bench_conn:send(C, Req),
                {ok, {200, _, _}, R} = bench_http:read_response(C, get(buf)), put(buf, R) end || _ <- lists:seq(1, K)] end;
        "h2" ->
            {ok, H0} = bench_h2:connect(Port), put(h, H0),
            fun(K) -> [begin {Id, H1} = bench_h2:request(get(h), <<"/">>),
                {done, Id, 200, H2} = bench_h2:next_event(H1), put(h, H2) end || _ <- lists:seq(1, K)] end
    end,
    Run(300),
    ok = bench_peer:call(Peer, ?MODULE, begin_trace, []),
    Run(?N),
    timer:sleep(300),
    {Counts, Sites} = bench_peer:call(Peer, ?MODULE, end_trace, []),
    io:format("== ~s per request~n", [Kind]),
    [io:format("~8.2f ~w~n", [C / ?N, K]) || {K, C} <- lists:reverse(lists:keysort(2, maps:to_list(Counts)))],
    io:format("-- sites: count target(argkinds) mode <- caller~n"),
    [io:format("~8.2f ~w:~w ~w ~w <- ~w~n", [C / ?N, M, F, As, Md, Cl])
        || {{M, F, As, Md, Cl}, C} <- lists:reverse(lists:keysort(2, maps:to_list(Sites)))],
    halt(0).
begin_trace() ->
    Sink = spawn(fun() -> sink(#{}, #{}) end),
    persistent_term:put(?MODULE, Sink),
    MS = [{'_', [], [{message, {caller}}]}],
    erlang:trace_pattern({?P, '_', '_'}, MS, [local]),
    erlang:trace_pattern({beamtalk_primitive, deep_unwrap_strings, 1}, MS, [local]),
    erlang:trace(all, true, [call, {tracer, Sink}]),
    ok.
end_trace() ->
    erlang:trace(all, false, [call]),
    erlang:trace_pattern({'_', '_', '_'}, false, [local]),
    Sink = persistent_term:get(?MODULE), Sink ! {done, self()},
    receive {r, A, B} -> {A, B} end.
sink(C, S) ->
    receive
        {trace, _, call, {?P, apply_with_coercion, [M, F, As, _, _, Md]}, Cl} ->
            K = {M, F, [kind(A) || A <- As], Md, Cl},
            sink(up(apply_with_coercion, C), up(K, S));
        {trace, _, call, {beamtalk_primitive, deep_unwrap_strings, _}, Cl} ->
            sink(up({deep_unwrap_strings, Cl}, C), S);
        {trace, _, call, {_, F, _}, _} -> sink(up(F, C), S);
        {done, P} -> P ! {r, C, S}
    end.
up(K, M) -> maps:update_with(K, fun(X) -> X + 1 end, 1, M).
kind(X) when is_integer(X) -> int;
kind(X) when is_atom(X) -> atom;
kind(X) when is_binary(X) -> bin;
kind([]) -> nil_list;
kind(X) when is_list(X) -> list;
kind(X) when is_port(X) -> port;
kind(X) when is_pid(X) -> pid;
kind(X) when is_reference(X) -> ref;
kind(X) when is_function(X) -> 'fun';
kind(#{'$beamtalk_class' := K}) -> {bt, K};
kind(X) when is_map(X) -> map;
kind(X) when is_tuple(X) -> {tuple, tuple_size(X), if tuple_size(X) > 0, is_atom(element(1, X)) -> element(1, X); true -> x end};
kind(_) -> other.
