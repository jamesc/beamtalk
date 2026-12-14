%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_trace_flag_tests).

%%% **DDD Context:** Runtime Context

-moduledoc """
BT-5984: the per-class aggregates are opt-in. With stats off (the default) an
actor send reads one flag and does no ETS or atomics work for tracing, and the
aggregate readers answer empty. `enableStats` records exact counts and
durations only (no per-actor rows, no trace events); `enable` implies it;
the app env `{beamtalk_runtime, tracing_stats, true}` turns it on at boot.
""".
-include_lib("eunit/include/eunit.hrl").

-define(CLASS, 'BT5984Probe').
-define(SEL, probe).
-define(CLASS_KEY, {beamtalk_string, <<"class:BT5984Probe">>}).

flag_test_() ->
    {foreach, fun setup/0, fun cleanup/1, [
        {"off by default: a send records nothing", fun off_by_default/0},
        {"off: a raising send records nothing and re-raises", fun off_raise/0},
        {"enableStats records exact counts and durations, nothing per actor",
            fun enable_stats_records/0},
        {"disableStats stops recording and serving", fun disable_stats_stops/0},
        {"enable implies stats", fun enable_implies_stats/0},
        {"disable leaves stats on", fun disable_leaves_stats/0},
        {"readers answer empty while stats are off", fun readers_empty_when_off/0},
        {"enableStats while a send is in flight", fun enabled_during_in_flight_send/0},
        {"disableStats while a send is in flight", fun disabled_during_in_flight_send/0},
        {"the app env turns stats on at boot", fun app_env_turns_stats_on/0},
        {"a restart keeps the runtime choice over the env",
            fun restart_keeps_the_runtime_choice_over_the_env/0},
        {"the Tracing shim switches the flag", fun shim_switches_flag/0},
        {"tracing on with the events path skipped still writes per-actor rows",
            fun tracing_on_events_flag_stale/0},
        {"a fresh stats window drops per-actor rows too", fun fresh_window_drops_pid_rows/0},
        {"a non-atom class or selector drops the sample", fun malformed_metadata_dropped/0},
        {"lifecycle aggregates follow the flag", fun lifecycle_follows_flag/0}
    ]}.

setup() ->
    {ok, _} = application:ensure_all_started(telemetry),
    {ok, _} = application:ensure_all_started(telemetry_poller),
    {module, telemetry} = code:ensure_loaded(telemetry),
    beamtalk_test_boot:ensure_server(beamtalk_trace_store),
    ok = beamtalk_trace_store:disable(),
    ok = beamtalk_trace_store:disable_stats(),
    ok = beamtalk_trace_store:clear().

%% White-box: erases the `'$beamtalk_trace_id'` / `'$beamtalk_span_id'` process-dictionary keys that dispatch propagates, so no causal context leaks into the next test.
cleanup(_) ->
    application:unset_env(beamtalk_runtime, tracing_stats),
    try
        ok = beamtalk_trace_store:disable(),
        ok = beamtalk_trace_store:disable_stats(),
        ok = beamtalk_trace_store:clear()
    catch
        _:_ -> ok
    end,
    erase('$beamtalk_trace_id'),
    erase('$beamtalk_span_id'),
    ok = beamtalk_test_proc:stop_if_bare(beamtalk_trace_store),
    ok = beamtalk_test_proc:stop_if_bare(beamtalk_ets_heir).

send() ->
    beamtalk_telemetry:dispatch_span(self(), ?CLASS, ?SEL, sync, fun() -> {done, ok} end).

%% The class entry's call count, read straight from the store (bypassing the
%% off-gate) so "records nothing" is checked on the data, not on the reader.
%% White-box: reads the class-stats table directly, bypassing the off-gate, so "records nothing" is checked on the stored data and not on the reader.
raw_class_calls() ->
    case ets:lookup(beamtalk_agg_class_stats, {?CLASS, ?SEL}) of
        [{_Key, Ref, Base}] -> atomics:get(Ref, Base + 1);
        [] -> 0
    end.

served_calls() ->
    case maps:find(?CLASS_KEY, beamtalk_trace_store:get_stats()) of
        {ok, #{{beamtalk_string, <<"methods">>} := Methods}} ->
            lists:sum([
                maps:get({beamtalk_string, <<"calls">>}, M)
             || M <- maps:values(Methods)
            ]);
        error ->
            0
    end.

%% White-box: reads the per-pid aggregate table directly; the public reader hides the rows the test checks for.
pid_rows() ->
    length(ets:lookup(beamtalk_agg_pid, {self(), ?SEL})).

traces() ->
    beamtalk_trace_store:get_traces(#{selector => ?SEL}).

off_by_default() ->
    ?assertNot(beamtalk_trace_store:stats_enabled()),
    ?assertEqual(done, send()),
    ?assertEqual(done, send()),
    ?assertEqual(0, raw_class_calls()),
    ?assertEqual(0, pid_rows()),
    ?assertEqual([], traces()),
    ?assertEqual(#{}, beamtalk_trace_store:get_stats()).

off_raise() ->
    ?assertError(
        boom,
        beamtalk_telemetry:dispatch_span(self(), ?CLASS, ?SEL, sync, fun() -> error(boom) end)
    ),
    ?assertEqual(0, raw_class_calls()).

enable_stats_records() ->
    ok = beamtalk_trace_store:enable_stats(),
    ?assert(beamtalk_trace_store:stats_enabled()),
    ?assertNot(beamtalk_trace_store:is_enabled()),
    [send() || _ <- lists:seq(1, 5)],
    ?assertEqual(5, raw_class_calls()),
    ?assertEqual(5, served_calls()),
    %% Stats only: no per-actor row, no trace event.
    ?assertEqual(0, pid_rows()),
    ?assertEqual([], traces()),
    ?assertEqual(#{}, beamtalk_trace_store:get_stats(self())).

disable_stats_stops() ->
    ok = beamtalk_trace_store:enable_stats(),
    send(),
    ok = beamtalk_trace_store:disable_stats(),
    send(),
    ?assertEqual(1, raw_class_calls()),
    %% Not served while off, even though the number is kept.
    ?assertEqual(0, served_calls()),
    %% Switching stats back on starts a fresh window: the numbers from before
    %% the gap are not merged with the new ones.
    ok = beamtalk_trace_store:enable_stats(),
    ?assertEqual(0, raw_class_calls()),
    send(),
    ?assertEqual(1, raw_class_calls()),
    ?assertEqual(1, served_calls()).

enable_implies_stats() ->
    ok = beamtalk_trace_store:enable(),
    ?assert(beamtalk_trace_store:stats_enabled()),
    send(),
    ?assertEqual(1, served_calls()),
    %% Tracing on records everything it did before.
    ?assertEqual(1, pid_rows()),
    ?assertMatch([_], traces()).

disable_leaves_stats() ->
    ok = beamtalk_trace_store:enable(),
    send(),
    ok = beamtalk_trace_store:disable(),
    ?assert(beamtalk_trace_store:stats_enabled()),
    send(),
    ?assertEqual(2, served_calls()),
    ?assertEqual(0, pid_rows()).

readers_empty_when_off() ->
    ok = beamtalk_trace_store:enable_stats(),
    send(),
    ok = beamtalk_trace_store:disable_stats(),
    ?assertEqual(#{}, beamtalk_trace_store:get_stats()),
    ?assertEqual(#{}, beamtalk_trace_store:get_stats(self())),
    ?assertEqual([], beamtalk_trace_store:slow_methods(5)),
    ?assertEqual([], beamtalk_trace_store:hot_methods(5)),
    ?assertEqual([], beamtalk_trace_store:error_methods(5)),
    %% Live process queries are untouched.
    ?assert(is_list(beamtalk_trace_store:bottlenecks(5))),
    ?assert(is_map(beamtalk_trace_store:system_health())).

enabled_during_in_flight_send() ->
    %% The flag is read when the send starts: a send that began with stats off
    %% records nothing, the next one does.
    ?assertEqual(
        done,
        beamtalk_telemetry:dispatch_span(self(), ?CLASS, ?SEL, sync, fun() ->
            ok = beamtalk_trace_store:enable_stats(),
            {done, ok}
        end)
    ),
    ?assertEqual(0, raw_class_calls()),
    send(),
    ?assertEqual(1, raw_class_calls()).

disabled_during_in_flight_send() ->
    ok = beamtalk_trace_store:enable_stats(),
    ?assertEqual(
        done,
        beamtalk_telemetry:dispatch_span(self(), ?CLASS, ?SEL, sync, fun() ->
            ok = beamtalk_trace_store:disable_stats(),
            {done, ok}
        end)
    ),
    %% It started with stats on, so it is counted once; the next is not.
    ?assertEqual(1, raw_class_calls()),
    send(),
    ?assertEqual(1, raw_class_calls()).

restart_keeps_the_runtime_choice_over_the_env() ->
    %% The env decides the first boot only: a runtime disableStats survives a
    %% store restart even with the env set.
    application:set_env(beamtalk_runtime, tracing_stats, true),
    ok = beamtalk_trace_store:disable_stats(),
    ok = restart_store(),
    ?assertNot(beamtalk_trace_store:stats_enabled()).

app_env_turns_stats_on() ->
    persistent_term:erase(beamtalk_tracing_stats),
    application:set_env(beamtalk_runtime, tracing_stats, true),
    ok = restart_store(),
    ?assert(beamtalk_trace_store:stats_enabled()),
    send(),
    ?assertEqual(1, served_calls()).

%% Restart the trace store so init/1 runs again: a bare store is stopped and
%% started afresh, a supervised one is killed and its replacement awaited.
%%
%% A supervised replacement registers its name before its `init/1` has run (that
%% is where the stats flag is decided), so the pid showing up is not enough: a
%% read of the flag right after could still see the old value (BT-6105, as
%% BT-6102). `beamtalk_test_wait:sync/1` (a `sys:get_state/2` underneath) is handled only once `init/1` has returned.
restart_store() ->
    Before = whereis(beamtalk_trace_store),
    case beamtalk_test_proc:stop_if_bare(beamtalk_trace_store) of
        ok ->
            case whereis(beamtalk_trace_store) of
                undefined ->
                    _ = beamtalk_test_boot:ensure_server(beamtalk_trace_store),
                    ok;
                Old ->
                    MRef = erlang:monitor(process, Old),
                    exit(Old, kill),
                    receive
                        {'DOWN', MRef, process, Old, _} -> ok
                    end,
                    wait_restart(Old)
            end
    end,
    ok = beamtalk_test_wait:sync(beamtalk_trace_store),
    ?assertNotEqual(Before, whereis(beamtalk_trace_store)).

wait_restart(Old) ->
    wait_restart(Old, 100).
wait_restart(_Old, 0) ->
    error(trace_store_not_restarted);
wait_restart(Old, N) ->
    case whereis(beamtalk_trace_store) of
        New when is_pid(New), New =/= Old ->
            ok;
        _ ->
            %% sleep: wait for the supervisor to restart the killed store
            timer:sleep(20),
            wait_restart(Old, N - 1)
    end.

shim_switches_flag() ->
    ?assertEqual(nil, beamtalk_tracing:enableStats()),
    ?assert(beamtalk_tracing:isStatsEnabled()),
    ?assertEqual(nil, beamtalk_tracing:disableStats()),
    ?assertNot(beamtalk_tracing:isStatsEnabled()).

%% White-box: reads the per-pid aggregate table directly to check the fresh window dropped the rows; the public reader hides them.
fresh_window_drops_pid_rows() ->
    %% enable, send, disableStats (tracing stays on), enableStats, send: the
    %% per-actor rows hold only the send after the gap.
    ok = beamtalk_trace_store:enable(),
    send(),
    ok = beamtalk_trace_store:disable_stats(),
    ?assert(beamtalk_trace_store:is_enabled()),
    send(),
    ok = beamtalk_trace_store:enable_stats(),
    send(),
    [{_Key, Ref, Base, _Class}] = ets:lookup(beamtalk_agg_pid, {self(), ?SEL}),
    ?assertEqual(1, atomics:get(Ref, Base + 1)),
    ?assertEqual(1, raw_class_calls()).

tracing_on_events_flag_stale() ->
    %% The window between the trace store's enabled flag and the dispatch
    %% events flag (or no `telemetry` module): the events-off path must still
    %% write the per-actor row while tracing is on.
    ok = beamtalk_trace_store:enable(),
    persistent_term:put(beamtalk_dispatch_events, false),
    try
        send(),
        ?assertEqual(1, raw_class_calls()),
        ?assertEqual(1, pid_rows())
    after
        ok = beamtalk_telemetry:refresh_dispatch_events()
    end.

malformed_metadata_dropped() ->
    ok = beamtalk_trace_store:enable_stats(),
    ?assertEqual(ok, beamtalk_trace_store:record_dispatch(self(), ?SEL, 1, ok, sync, "NotAnAtom")),
    ?assertEqual(ok, beamtalk_trace_store:record_dispatch(self(), <<"sel">>, 1, ok, sync, ?CLASS)),
    ?assertEqual(0, raw_class_calls()).

%% White-box: reads the class-stats table directly to check rows appear and disappear with the flag; the public reader is gated by the same flag.
lifecycle_follows_flag() ->
    ok = beamtalk_trace_store:record_lifecycle(start, self(), ?CLASS, undefined),
    ?assertEqual([], ets:lookup(beamtalk_agg_class_stats, {?CLASS, start})),
    ok = beamtalk_trace_store:enable_stats(),
    ok = beamtalk_trace_store:record_lifecycle(start, self(), ?CLASS, undefined),
    ?assertMatch([_], ets:lookup(beamtalk_agg_class_stats, {?CLASS, start})).
