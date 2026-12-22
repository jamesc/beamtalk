%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0
%% TEMPORARY (BT-6821): a super send against a self send and a cached lookup.
-module(bt6821_probe).
-export([key/0, walk/2, report/3]).
key() ->
    K = {bt6821, {super_owner, 'Bt6570SuperSub', 'foo:'}},
    persistent_term:put(K, {1, {value, 'Bt6570SuperBase', 'bt@super_send_bench@bt6570super_base'}}),
    K.
walk(S, I) -> bt6821_dispatch:super_walk('foo:', [I], S, #{}, 'Bt6570SuperSub').
report(Su, Lo, Wa) ->
    [S, L, W] = [lists:nth(4, X) || X <- [Su, Lo, Wa]],
    file:write_file("probe.out", io_lib:format(
        "PROBE super ~p lookup ~p walk ~p | super/lookup ~.2f  walk/lookup ~.2f~n",
        [S, L, W, S / L, W / L]), [append]),
    nil.
