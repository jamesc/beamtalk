%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_test_native_counter).
-behaviour(gen_server).

%%% **DDD Context:** Object System Context

-moduledoc """
Test backing gen_server for native: facade e2e tests.

A minimal counter gen_server used by NativeCounter.bt to validate
that dispatch functions correctly route through beamtalk_actor:sync_send/3.
""".

-export([start_link/1]).
-export([init/1, handle_call/3, handle_cast/2]).

-include_lib("kernel/include/logger.hrl").

start_link(Config) ->
    gen_server:start_link(?MODULE, Config, []).

%% `initFailure` makes the start fail the way a real backing `init/1` can.
init(#{initFailure := stop}) ->
    {stop,
        beamtalk_error:with_hint(
            beamtalk_error:new(type_error, 'Actor', 'spawnWith:'),
            <<"initFailure requested">>
        )};
init(#{initFailure := crash}) ->
    error(init_failure_requested);
init(#{initFailure := ignore}) ->
    ignore;
%% BT-6933: a rejection of the caller's options, and an `argument_error` that
%% some code inside `init/1` raised, which is a failed start like any other.
init(#{initFailure := rejectOptions}) ->
    {stop, beamtalk_error:as_config_rejection(argument_error())};
init(#{initFailure := raiseArgumentError}) ->
    beamtalk_error:raise(argument_error());
init(Config) ->
    InitialValue = maps:get(initial, Config, 0),
    {ok, #{value => InitialValue}}.

argument_error() ->
    beamtalk_error:new(argument_error, 'Bt4577NativeCounter', 'spawnWith:').

%% Strip propagated context from 3-tuple messages (ADR 0069 Phase 2b)
handle_call({Selector, Args, PropCtx}, From, State) when is_map(PropCtx) ->
    beamtalk_actor:restore_propagated_ctx(PropCtx),
    handle_call({Selector, Args}, From, State);
handle_call({increment, []}, _From, #{value := V} = State) ->
    NewV = V + 1,
    {reply, {ok, NewV}, State#{value := NewV}};
handle_call({'getValue', []}, _From, #{value := V} = State) ->
    {reply, {ok, V}, State};
handle_call({'add:', [N]}, _From, #{value := V} = State) ->
    NewV = V + N,
    {reply, {ok, NewV}, State#{value := NewV}};
handle_call({'failWith:', [Reason]}, _From, State) ->
    {reply, {error, Reason}, State};
handle_call({Selector, _Args}, _From, State) ->
    ?LOG_ERROR("Unknown selector: ~p", [Selector], #{domain => [beamtalk, runtime]}),
    {reply, {error, {unknown_selector, Selector}}, State}.

handle_cast(_Msg, State) ->
    {noreply, State}.
