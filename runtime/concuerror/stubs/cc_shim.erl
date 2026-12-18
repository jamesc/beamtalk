%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0
-module(cc_shim).
%% Concuerror does not support process_info(Pid, parent): the test records the
%% job's parent (its owner) in ETS and this answers from there.
-export([parent/1]).
parent(Pid) ->
    case ets:lookup(cc_pg, {parent, Pid}) of
        [{_, Owner}] -> {parent, Owner};
        [] -> undefined
    end.
