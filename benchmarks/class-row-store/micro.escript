#!/usr/bin/env escript
%%! +S 4:4
%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0
%% ADR 0158 measurements. Run: benchmarks/class-row-store/run.sh
%%
%% Each case reports ns/op NET of the empty loop measured at the same reader
%% count. 1 and 4 readers on +S 4:4: more readers than schedulers would add
%% descheduling to the wall time. Median of 5.
-mode(compile).
-define(N, 2000000).
-define(ROWKEY, 'Foo').
%% Field positions of the row tuple built in row/0.
-define(F_ATOM, 3).      %% an atom field (like `module`)
-define(F_MAP, 5).       %% a 40-entry map field (like a method-info map)
main(_) ->
    io:format("OTP ~s, schedulers ~p, logical cpus ~p~n",
              [erlang:system_info(otp_release), erlang:system_info(schedulers_online),
               erlang:system_info(logical_processors)]),
    Row = row(),
    io:format("row size: ~p words~n", [erts_debug:flat_size(Row)]),
    Small = list_to_tuple([?ROWKEY | [{f, I, [I]} || I <- lists:seq(1, 24)]]),
    io:format("small (benchmark-only) row size: ~p words~n", [erts_debug:flat_size(Small)]),
    ets:new(rowt, [named_table, public, set, {read_concurrency, true}]),
    ets:insert(rowt, Row),
    ets:new(smallt, [named_table, public, set, {read_concurrency, true}]),
    ets:insert(smallt, Small),
    persistent_term:put(m_k, #{a => 1, b => {x, y}, c => [1, 2, 3]}),
    GenRef = atomics:new(1, []),
    persistent_term:put(gen_ref, GenRef),
    {ok, G} = gs:start(),
    Bench = [
      {"ets:lookup_element, atom field, realistic row", fun loop_el_atom/1, ?N},
      {"ets:lookup_element, 40-entry map field, realistic row", fun loop_el_map/1, ?N},
      {"ets:lookup, whole realistic row", fun loop_lookup/1, 300000},
      {"ets:insert, whole realistic row", fun loop_ins/1, 200000},
      {"ets:lookup_element, 1 field of small 25-field row", fun loop_el_small/1, ?N},
      {"persistent_term:get + map match (today's static path)", fun loop_pt/1, ?N},
      {"pdict get only (a memo hit with NO generation check)", fun loop_pd/1, ?N},
      {"pdict get + generation read (persistent_term:get + atomics:get)", fun loop_pd_gen/1, ?N},
      {"atomics:get", fun loop_at/1, ?N},
      {"gen_server:call, trivial server", fun(Nn) -> loop_gs(G, Nn) end, 200000}
    ],
    io:format("~n| op | readers | ns/op net of empty loop (median of 5) |~n|---|--:|--:|~n"),
    [begin
        [begin
            Base = med([run(K, fun loop_base/1, Nn) || _ <- lists:seq(1, 5)]),
            Rs = [run(K, F, Nn) || _ <- lists:seq(1, 5)],
            io:format("| ~s | ~p | ~.1f |~n", [Name, K, max(0.0, med(Rs) - Base)])
         end || K <- [1, 4]]
     end || {Name, F, Nn} <- Bench],
    gc_cost(),
    ok.

%% A row shaped like #class_metadata{}: scalars, a 40-selector list, two
%% 40-entry maps and a few small lists.
row() ->
    Sels = [list_to_atom("sel" ++ integer_to_list(I)) || I <- lists:seq(1, 40)],
    Map = maps:from_list([{S, {info, S, <<"src">>, [a, b]}} || S <- Sels]),
    list_to_tuple([?ROWKEY, 'class_meta', some_module, Sels, Map, Map, none, true, false,
                   [x, y, z], <<"doc text">>, 1, #{}, [], [], [], [], []]).

med(L) -> lists:nth(3, lists:sort(L)).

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
loop_el_atom(N) -> loop_el_atom(N, 0).
loop_el_atom(0, A) -> A; loop_el_atom(N, _) -> loop_el_atom(N - 1, ets:lookup_element(rowt, ?ROWKEY, ?F_ATOM)).
loop_el_map(N) -> loop_el_map(N, 0).
loop_el_map(0, A) -> A; loop_el_map(N, _) -> loop_el_map(N - 1, ets:lookup_element(rowt, ?ROWKEY, ?F_MAP)).
loop_lookup(N) -> loop_lookup(N, 0).
loop_lookup(0, A) -> A; loop_lookup(N, _) -> loop_lookup(N - 1, ets:lookup(rowt, ?ROWKEY)).
loop_ins(N) -> Row = row(), loop_ins1(Row, N).
loop_ins1(_, 0) -> ok; loop_ins1(Row, N) -> ets:insert(rowt, Row), loop_ins1(Row, N - 1).
loop_el_small(N) -> loop_el_small(N, 0).
loop_el_small(0, A) -> A; loop_el_small(N, _) -> loop_el_small(N - 1, ets:lookup_element(smallt, ?ROWKEY, 14)).
loop_pt(N) -> loop_pt(N, 0).
loop_pt(0, A) -> A;
loop_pt(N, _) -> #{a := V} = persistent_term:get(m_k), loop_pt(N - 1, V).
loop_pd(N) -> put(memo, {7, {owner, a, b}}), loop_pd2(N, 0).
loop_pd2(0, A) -> A;
loop_pd2(N, _) -> case get(memo) of {7, V} -> loop_pd2(N - 1, V); _ -> ok end.
loop_pd_gen(N) -> atomics:put(persistent_term:get(gen_ref), 1, 7), put(memo, {7, {owner, a, b}}), loop_pd_gen2(N, 0).
loop_pd_gen2(0, A) -> A;
loop_pd_gen2(N, _) ->
    Gen = atomics:get(persistent_term:get(gen_ref), 1),
    case get(memo) of {Gen, V} -> loop_pd_gen2(N - 1, V); _ -> ok end.
loop_at(N) -> R = atomics:new(1, []), loop_at1(R, N).
loop_at1(R, N) -> loop_at2(R, N, 0).
loop_at2(_, 0, A) -> A; loop_at2(R, N, _) -> loop_at2(R, N - 1, atomics:get(R, 1)).
loop_gs(_, 0) -> ok; loop_gs(G, N) -> ok = gen_server:call(G, ping), loop_gs(G, N - 1).

%% Cost of REPLACING a persistent_term value. Three numbers per row:
%%  - put call latency (what the replacing process waits);
%%  - ping round trip to every holder with NO put (the baseline of the next column);
%%  - ping round trip right after the put;
%% and the delta in the node-wide GC count after the put settles, for holders
%% that never fetched the key and for holders that fetched it and kept the term.
gc_cost() ->
    io:format("~n| holders | kind | put call (us) | ping RTT, no put (us) | ping RTT after put (us) | extra GCs after put |~n|--:|---|--:|--:|--:|--:|~n"),
    [gc_row(Np, Kind) || Np <- [100, 1000], Kind <- [not_fetched, fetched_and_kept]],
    ok.
gc_row(Np, Kind) ->
    persistent_term:put(gckey, {0, make_big(0)}),
    Ps = [spawn(fun() -> hold(Kind, lists:seq(1, 1200)) end) || _ <- lists:seq(1, Np)],
    timer:sleep(300), %% sleep: let the holders start and fetch before measuring
    Rtt = fun() ->
        T0 = erlang:monotonic_time(nanosecond),
        [P ! {ping, self()} || P <- Ps],
        [receive {pong, P} -> ok end || P <- Ps],
        (erlang:monotonic_time(nanosecond) - T0) / 1000
    end,
    Base = med15([Rtt() || _ <- lists:seq(1, 15)]),
    Rs = [begin
            {GC0, _, _} = erlang:statistics(garbage_collection),
            T0 = erlang:monotonic_time(nanosecond),
            persistent_term:put(gckey, {I, make_big(I)}),
            T1 = erlang:monotonic_time(nanosecond),
            After = Rtt(),
            timer:sleep(200), %% sleep: let the post-put scan and GCs finish
            {GC1, _, _} = erlang:statistics(garbage_collection),
            {(T1 - T0) / 1000, After, GC1 - GC0}
          end || I <- lists:seq(1, 9)],
    io:format("| ~p | ~p | ~.1f | ~.1f | ~.1f | ~p |~n",
              [Np, Kind, med9([A || {A, _, _} <- Rs]), Base, med9([B || {_, B, _} <- Rs]),
               med9([C || {_, _, C} <- Rs])]),
    [exit(P, kill) || P <- Ps],
    persistent_term:erase(gckey).
med15(L) -> lists:nth(8, lists:sort(L)).
med9(L) -> lists:nth(5, lists:sort(L)).
make_big(I) -> {I, [I, I + 1, I + 2], #{a => I}}.
%% fetched_and_kept holders re-fetch the key on every ping and keep the term,
%% so each replacement orphans a term that every holder references.
hold(Kind, H) ->
    hold_loop(Kind, H, fetch(Kind)).
hold_loop(Kind, H, T) ->
    receive {ping, From} -> From ! {pong, self()}, hold_loop(Kind, H, fetch(Kind, T)) end.
fetch(fetched_and_kept) -> persistent_term:get(gckey);
fetch(not_fetched) -> none.
fetch(fetched_and_kept, _Old) -> persistent_term:get(gckey);
fetch(not_fetched, Old) -> Old.
