%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_actor_class_travel_tests).

%%% **DDD Context:** Actor System Context

-moduledoc """
BT-4949 (ADR 0150): the class travels with a send. A bare-pid send reads the
`'$beamtalk_actor'` marker (`lookup_class/1`); a caller that holds the class
passes it to a `*_known` function. `beamtalk_object_instances` is deleted
(BT-4953), so a send path that still asked it would fail with `undef`.
""".
-include_lib("eunit/include/eunit.hrl").

-define(CLASS_STATS_KEY(Class), {beamtalk_string, <<"class:", Class/binary>>}).

setup() ->
    ok = beamtalk_test_boot:telemetry(),
    {module, telemetry} = code:ensure_loaded(telemetry),
    {Kind, _} = beamtalk_test_boot:ensure_server(beamtalk_trace_store),
    beamtalk_trace_store:clear(),
    %% BT-6101: class aggregates are recorded only while stats are on
    %% (BT-5984); remember the prior flag so cleanup restores it.
    WasOn = beamtalk_trace_store:stats_enabled(),
    ok = beamtalk_trace_store:enable_stats(),
    {Kind =:= started, WasOn}.

%% A bare `beamtalk_trace_store` left running makes the next module's
%% `ensure_all_started(beamtalk_runtime)` fail with `already_started` (BT-4962).
cleanup({Started, StatsWasOn}) ->
    case StatsWasOn of
        true -> ok;
        false -> ok = beamtalk_trace_store:disable_stats()
    end,
    Started andalso beamtalk_test_proc:stop_registered(beamtalk_trace_store),
    ok.

class_travel_test_() ->
    {foreach, fun setup/0, fun cleanup/1, [
        {"bare-pid sends need no instance registry module", fun no_instance_registry/0},
        {"bare-pid send reports the marker class", fun bare_pid_reports_marker_class/0},
        {"async_send_known reports the caller's class", fun async_known_reports_hint/0},
        {"remote and non-actor pids resolve to unknown", fun unknown_pids/0},
        {"TimeoutProxy bare pid keeps an infinite call timeout", fun timeout_proxy_infinity/0},
        {"other bare pids keep the default call timeout", fun other_class_default_timeout/0}
    ]}.

no_instance_registry() ->
    ?assertEqual(non_existing, code:which(beamtalk_object_instances)),
    {ok, Pid} = test_counter:start(0),
    try
        0 = beamtalk_actor:sync_send(Pid, getValue, []),
        ok = beamtalk_actor:cast_send(Pid, increment, []),
        F = beamtalk_future:new(),
        ok = beamtalk_actor:async_send(Pid, increment, [], F),
        _ = beamtalk_future:await(F),
        %% `kill` goes through kill_and_wait/1, which also read the class.
        ok = beamtalk_actor:sync_send(Pid, kill, []),
        ok
    after
        try
            gen_server:stop(Pid)
        catch
            _:_ -> ok
        end
    end.

bare_pid_reports_marker_class() ->
    {ok, Pid} = test_counter:start_link(0),
    try
        0 = beamtalk_actor:sync_send(Pid, getValue, []),
        ok = beamtalk_test_wait:sync(Pid),
        Stats = beamtalk_trace_store:get_stats(),
        ?assert(maps:is_key(?CLASS_STATS_KEY(<<"Counter">>), Stats)),
        ?assertNot(maps:is_key(?CLASS_STATS_KEY(<<"unknown">>), Stats))
    after
        gen_server:stop(Pid)
    end.

async_known_reports_hint() ->
    {ok, Pid} = test_counter:start_link(0),
    try
        F = beamtalk_future:new(),
        ok = beamtalk_actor:async_send_known(Pid, 'Hinted', increment, [], F),
        _ = beamtalk_future:await(F),
        ok = beamtalk_test_wait:sync(Pid),
        Stats = beamtalk_trace_store:get_stats(),
        ?assert(maps:is_key(?CLASS_STATS_KEY(<<"Hinted">>), Stats))
    after
        gen_server:stop(Pid)
    end.

unknown_pids() ->
    Remote = binary_to_term(<<131, 88, 119, 10, "nohost@xxx", 0, 0, 0, 1, 0, 0, 0, 0, 0, 0, 0, 1>>),
    ?assertNotEqual(node(), node(Remote)),
    ?assertEqual(unknown, beamtalk_actor:lookup_class(Remote)),
    ?assertEqual(unknown, beamtalk_actor:lookup_class(self())).

timeout_proxy_infinity() ->
    {ok, Pid} = test_marked_server:start_link('TimeoutProxy'),
    try
        ?assertEqual(infinity, traced_call_timeout(Pid))
    after
        gen_server:stop(Pid)
    end.

other_class_default_timeout() ->
    {ok, Pid} = test_marked_server:start_link('Counter'),
    try
        ?assertEqual(default, traced_call_timeout(Pid))
    after
        gen_server:stop(Pid)
    end.

%% The timeout `sync_send/3` gives `gen_server:call` for a bare pid: `default`
%% for call/2, the explicit value for call/3. A process cannot receive its own
%% trace messages, so a helper process relays them.
traced_call_timeout(Pid) ->
    Self = self(),
    Tracer = spawn_link(fun relay/0),
    erlang:trace_pattern({gen_server, call, 2}, true, [local]),
    erlang:trace_pattern({gen_server, call, 3}, true, [local]),
    erlang:trace(Self, true, [call, {tracer, Tracer}]),
    try
        pong = beamtalk_actor:sync_send(Pid, ping, []),
        erlang:trace(Self, false, [call]),
        receive
            {traced, {trace, Self, call, {gen_server, call, [Pid, _Req]}}} -> default;
            {traced, {trace, Self, call, {gen_server, call, [Pid, _Req, Timeout]}}} -> Timeout
        after 1000 -> no_call_traced
        end
    after
        try
            erlang:trace(Self, false, [call])
        catch
            _:_ -> ok
        end,
        erlang:trace_pattern({gen_server, call, 2}, false, [local]),
        erlang:trace_pattern({gen_server, call, 3}, false, [local]),
        unlink(Tracer),
        exit(Tracer, kill)
    end.

relay() ->
    receive
        {trace, Traced, _, _} = Msg ->
            Traced ! {traced, Msg},
            relay()
    end.
