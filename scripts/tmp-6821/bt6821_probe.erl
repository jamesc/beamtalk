%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0
%% TEMPORARY (BT-6821): cost of each part of a super send, in ns.
-module(bt6821_probe).
-export([run/2]).
-define(N, 300000).
run(S, Text) ->
    out("~ts~n", [Text]),
    Sub = 'bt@super_send_bench@bt6570super_sub',
    Base = 'bt@super_send_bench@bt6570super_base',
    A = {super_owner, 'Bt6570SuperSub', 'foo:'},
    persistent_term:put({x, A}, {1, {value, a, b}}),
    Rows = [
        {empty, fun(I) -> I end},
        {bar_ext, fun(I) -> Sub:'bar:'(S, I) end},
        {foo_super, fun(I) -> Sub:'foo:'(S, I) end},
        {super_value, fun(I) -> beamtalk_dispatch:super_value('foo:', [I], S, 'Bt6570SuperSub') end},
        {base_dispatch3, fun(I) -> Base:dispatch('foo:', [I], S) end},
        {persistent_term_tuple_key, fun(_) -> persistent_term:get({x, {super_owner, id('Bt6570SuperSub'), id('foo:')}}, u) end},
        {persistent_term_atom_key, fun(_) -> persistent_term:get(id('nokey'), u) end},
        {old_walk, fun(I) -> bt6821_dispatch:super_walk('foo:', [I], S, #{}, 'Bt6570SuperSub') end}
    ],
    out("PROBE ~s ~s~n", [erlang:system_info(system_architecture), string:trim(erlang:system_info(system_version))]),
    [out("PROBE ~s ~.1f ns~n", [K, median([time(F) || _ <- lists:seq(1, 9)])]) || {K, F} <- Rows],
    nil.
id(X) -> X.
median(L) -> lists:nth(5, lists:sort(L)).
time(F) ->
    {T, _} = timer:tc(fun() -> loop(F, ?N) end),
    T * 1000 / ?N.
loop(_, 0) -> ok;
loop(F, N) -> F(N), loop(F, N - 1).
out(F, A) -> file:write_file("probe.out", io_lib:format(F, A), [append]).
