#!/usr/bin/env escript
%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0
%% ETS table-option cost for a 25-field row (ADR 0158).
-mode(compile).
main(_) ->
  Row = list_to_tuple([key | [{f, I, [I]} || I <- lists:seq(1, 24)]]),
  Small = {key, 1, 2, 3},
  [begin
    T = ets:new(t, Opts), ets:insert(T, Row), ets:insert(T, {k2, {f,1,[1]}, 2}),
    io:format("~p: lookup_element row f14 ~.1f | lookup(whole row) ~.1f | lookup_element small ~.1f | insert row ~.1f ns~n",
      [Opts, bench(fun() -> ets:lookup_element(T, key, 14) end), bench(fun() -> ets:lookup(T, key) end),
       bench(fun() -> ets:lookup_element(T, k2, 3) end), bench(fun() -> ets:insert(T, Row) end)])
   end || Opts <- [[set, public], [set, public, {read_concurrency, true}], [set, public, named_table, {read_concurrency, true}]]], Small.
bench(F) -> N = 2000000, 
  lists:nth(3, lists:sort([begin T0 = erlang:monotonic_time(nanosecond), l(F, N), (erlang:monotonic_time(nanosecond) - T0) / N end || _ <- lists:seq(1,5)])).
l(_, 0) -> ok; l(F, N) -> F(), l(F, N - 1).
