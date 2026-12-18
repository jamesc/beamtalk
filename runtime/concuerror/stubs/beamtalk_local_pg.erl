%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0
-module(beamtalk_local_pg).
%% Concuerror stub for the node-local pg scope: an ETS bag owned by the test.
-export([join/2, local_members/1]).
-define(T, cc_pg).
join(G, Pid) -> true = ets:insert(?T, {G, Pid}), ok.
local_members(G) -> [P || {_, P} <- ets:lookup(?T, G)].
