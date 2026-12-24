#!/usr/bin/env escript
%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0
%% ns per call: proxy against a direct call with the spike's try and result check
main(Paths) ->
    code:add_pathsa(Paths),
    P = beamtalk_erlang_proxy, code:ensure_loaded(P), code:ensure_loaded(beamtalk_process_ops),
    {ok, Ts, _} = erl_scan:string(src()), Fs = split(Ts, [], []),
    {ok, M, B} = compile:forms([element(2, erl_parse:parse_form(F)) || F <- Fs]),
    {module, M} = code:load_binary(M, "m", B),
    N = 3000000, put(k, v),
    [begin
         T = fun(F) -> lists:min([element(1, timer:tc(M, F, [N, x])) || _ <- lists:seq(1, 7)]) * 1000 / N end,
         E = T(empty), A = T(Pr) - E, D = T(Di) - E,
         io:format("~-28s proxy ~6.1f ns  direct ~6.1f ns  saved ~6.1f ns~n", [L, A, D, A - D])
     end || {L, Pr, Di} <- [{"process_ops:dictGet (bt)", p1, d1}, {"erlang:put (stock, 2 args)", p2, d2}, {"makeRef (bt)", p3, d3}]].
split([], _, R) -> lists:reverse(R);
split([{dot, _} = D | T], A, R) -> split(T, [], [lists:reverse([D | A]) | R]);
split([H | T], A, R) -> split(T, [H | A], R).
src() -> "-module(m). -export([empty/2,p1/2,d1/2,p2/2,d2/2,p3/2,d3/2]).
empty(0,_) -> ok; empty(N,X) -> _ = i(X), empty(N-1,X).
i(X) -> X.
c(R) when is_map(R); is_binary(R); is_integer(R); is_reference(R); is_atom(R), R =/= ok, R =/= error -> R;
c(R) -> beamtalk_erlang_proxy:coerce_ffi_result(erlang, R, stock).
p1(0,_) -> ok; p1(N,X) -> _ = beamtalk_erlang_proxy:direct_call(beamtalk_process_ops,dictGet,[X],beamtalk), p1(N-1,X).
d1(0,_) -> ok; d1(N,X) -> _ = (try c(beamtalk_process_ops:dictGet(X)) catch C:E:S -> {C,E,S} end), d1(N-1,X).
p2(0,_) -> ok; p2(N,X) -> _ = beamtalk_erlang_proxy:direct_call(erlang,put,[X,N],stock), p2(N-1,X).
d2(0,_) -> ok; d2(N,X) -> _ = (try c(erlang:put(X,N)) catch C:E:S -> {C,E,S} end), d2(N-1,X).
p3(0,_) -> ok; p3(N,X) -> _ = beamtalk_erlang_proxy:direct_call(beamtalk_process_ops,makeRef,[],beamtalk), p3(N-1,X).
d3(0,_) -> ok; d3(N,X) -> _ = (try c(beamtalk_process_ops:makeRef()) catch C:E:S -> {C,E,S} end), d3(N-1,X).
".
