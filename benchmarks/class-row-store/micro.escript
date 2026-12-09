#!/usr/bin/env escript
%%! +S 4:4
%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0
%% ADR 0158 measurements. Run: benchmarks/class-row-store/run.sh
-mode(compile).
-define(N, 3000000).
%% 24 fields + key = 25-field row
main(_) ->
    io:format("OTP ~s, schedulers ~p, logical cpus ~p~n", [erlang:system_info(otp_release), erlang:system_info(schedulers_online), erlang:system_info(logical_processors)]),
    Row = list_to_tuple([row, key | [{f, I, [I]} || I <- lists:seq(1, 23)]]),
    ets:new(t, [named_table, public, set, {read_concurrency, true}, {keypos, 2}]),
    ets:insert(t, Row),
    persistent_term:put(m_k, #{a => 1, b => {x, y}, c => [1,2,3]}),
    {ok, G} = gs:start(),
    Bench = [
      {"empty loop (subtracted)", fun loop_base/1, ?N},
      {"ets:lookup_element, 1 field of 25-field row", fun loop_ets/1, ?N},
      {"persistent_term:get", fun loop_pt/1, ?N},
      {"pdict memo hit", fun loop_pd/1, ?N},
      {"atomics:get", fun loop_at/1, ?N},
      {"gen_server:call trivial", fun(Nn) -> loop_gs(G, Nn) end, 300000},
      {"ets:insert 25-field row", fun loop_ins/1, 1000000}
    ],
    io:format("~n| op | readers | ns/op (median of 5, wall per proc) |~n|---|--:|--:|~n"),
    [begin
        [begin
            Rs = [run(K, F, Nn) || _ <- lists:seq(1, 5)],
            io:format("| ~s | ~p | ~.1f |~n", [Name, K, med(Rs)])
         end || K <- [1, 4, 8]]
     end || {Name, F, Nn} <- Bench],
    gc_cost(),
    ok.

med(L) -> lists:nth(3, lists:sort(L)).

%% K processes each run F(N); report mean ns/op per process (wall).
run(K, F, N) ->
    Self = self(),
    Pids = [spawn_link(fun() ->
        receive go -> ok end,
        T0 = erlang:monotonic_time(nanosecond),
        F(N),
        T1 = erlang:monotonic_time(nanosecond),
        Self ! {done, self(), (T1 - T0) / N}
      end) || _ <- lists:seq(1, K)],
    [P ! go || P <- Pids],
    Ts = [receive {done, P, T} -> T end || P <- Pids],
    lists:sum(Ts) / K.

loop_base(0) -> ok; loop_base(N) -> loop_base(N - 1).
loop_ets(N) -> loop_ets(N, 0).
loop_ets(0, A) -> A; loop_ets(N, _) -> loop_ets(N - 1, ets:lookup_element(t, key, 14)).
loop_pt(N) -> loop_pt(N, 0).
loop_pt(0, A) -> A; loop_pt(N, _) -> loop_pt(N - 1, persistent_term:get(m_k)).
loop_pd(N) -> put(memo, {7, {owner, a, b}}), loop_pd1(N).
loop_pd1(N) -> loop_pd2(N, 0).
loop_pd2(0, A) -> A;
loop_pd2(N, _) -> case get(memo) of {7, V} -> loop_pd2(N - 1, V); _ -> ok end.
loop_at(N) -> R = atomics:new(1, []), loop_at1(R, N).
loop_at1(R, N) -> loop_at2(R, N, 0).
loop_at2(_, 0, A) -> A; loop_at2(R, N, _) -> loop_at2(R, N - 1, atomics:get(R, 1)).
loop_gs(_, 0) -> ok; loop_gs(G, N) -> ok = gen_server:call(G, ping), loop_gs(G, N - 1).
loop_ins(N) -> Row = list_to_tuple([row, key | [{f, I, [I]} || I <- lists:seq(1, 23)]]), loop_ins1(Row, N).
loop_ins1(_, 0) -> ok; loop_ins1(Row, N) -> ets:insert(t, Row), loop_ins1(Row, N - 1).

%% global GC cost of persistent_term replacement
gc_cost() ->
    io:format("~n| persistent_term:put REPLACING a value | live procs | put call latency (median of 15, us) | until all procs scanned (median, us) |~n|---|--:|--:|--:|~n"),
    [begin
        Ps = [spawn(fun() -> H = lists:seq(1, 1200), %% ~10KB (1200 conses = 19KB on 64-bit? 2 words each=16B => 19KB)
                              hold(H) end) || _ <- lists:seq(1, Np)],
        timer:sleep(300),
        persistent_term:put(gckey, {0, make_big(0)}),
        Rs = [begin
                T0 = erlang:monotonic_time(nanosecond),
                persistent_term:put(gckey, {I, make_big(I)}),
                T1 = erlang:monotonic_time(nanosecond),
                %% force scan completion: a round-trip to all procs
                [P ! {ping, self()} || P <- Ps],
                [receive {pong, P} -> ok end || P <- Ps],
                T2 = erlang:monotonic_time(nanosecond),
                {(T1 - T0) / 1000, (T2 - T0) / 1000}
              end || I <- lists:seq(1, 15)],
        io:format("| replace {Int, 3-elem big term} | ~p | ~.1f | ~.1f |~n",
                  [Np, med15([A || {A, _} <- Rs]), med15([B || {_, B} <- Rs])]),
        persistent_term:erase(gckey),
        [exit(P, kill) || P <- Ps]
     end || Np <- [0, 100, 1000]],
    %% new key (no replace) for comparison
    Ps2 = [spawn(fun() -> hold(lists:seq(1, 1200)) end) || _ <- lists:seq(1, 1000)],
    timer:sleep(300),
    Ts = [begin T0 = erlang:monotonic_time(nanosecond),
                persistent_term:put({newk, I}, {I, make_big(I)}),
                (erlang:monotonic_time(nanosecond) - T0) / 1000 end || I <- lists:seq(1, 15)],
    io:format("| put NEW key (no replace), for comparison | 1000 | ~.1f | - |~n", [med15(Ts)]),
    [persistent_term:erase({newk, I}) || I <- lists:seq(1, 15)],
    [exit(P, kill) || P <- Ps2],
    ok.
med15(L) -> lists:nth(8, lists:sort(L)).
make_big(I) -> {I, [I, I + 1, I + 2], #{a => I}}.
hold(H) -> receive {ping, From} -> From ! {pong, self()}, hold(H) end.
