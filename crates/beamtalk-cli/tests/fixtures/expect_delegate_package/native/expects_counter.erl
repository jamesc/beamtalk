%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(expects_counter).
-moduledoc "Backs ExpectsCounter.".
-behaviour(gen_server).
-export([start_link/1, start_link/2, init/1, handle_call/3, handle_cast/2]).
-doc "Starts it.".
start_link(Config) -> start_link(Config, []).
-doc "Starts it with gen_server options.".
start_link(Config, Options) -> gen_server:start_link(?MODULE, Config, Options).
-doc false.
init(_Config) -> {ok, 0}.
-doc false.
handle_call({Sel, Args, Ctx}, From, N) when is_map(Ctx) -> handle_call({Sel, Args}, From, N);
handle_call({increment, []}, _From, N) -> {reply, {ok, N + 1}, N + 1};
handle_call({'add:', [M]}, _From, N) -> {reply, {ok, N + M}, N + M}.
-doc false.
handle_cast(_Msg, N) -> {noreply, N}.
