%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(gs).
-behaviour(gen_server).
-export([start/0, init/1, handle_call/3, handle_cast/2]).
start() -> gen_server:start(?MODULE, [], []).
init(_) -> {ok, s}.
handle_call(ping, _, S) -> {reply, ok, S}.
handle_cast(_, S) -> {noreply, S}.
