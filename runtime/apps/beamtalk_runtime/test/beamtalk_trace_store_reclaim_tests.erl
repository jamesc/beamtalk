%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_trace_store_reclaim_tests).

%%% **DDD Context:** Runtime Context

-moduledoc """
BT-6131: a trace store that starts while `beamtalk_ets_heir` is going down must
still end up owning its tables.

The heir holds a dead store's tables. A restarting store takes them back with
`beamtalk_ets_heir:reclaim/1`. When the heir exits during that call (the runtime
supervisor shutting down, as it does when its restart intensity is exceeded),
the call is answered `{error, no_heir}` and the tables the heir owned are gone
with it. `ensure_table/2` used to carry on as if it had reclaimed the table, so
the store came up alive with the tables it had found already destroyed: the
aggregates were missing while the trace events (created after the heir died)
were there, and the first `clear/0` crashed the store in `zero_class_slots/0`.
""".
-include_lib("eunit/include/eunit.hrl").

-define(TABLES, [
    beamtalk_agg_class_stats,
    beamtalk_agg_pid,
    beamtalk_agg_pid_keys,
    beamtalk_agg_free_slots,
    beamtalk_trace_events
]).

reclaim_test_() ->
    {setup, fun setup/0, fun cleanup/1, [
        {"a heir that exits during the reclaim leaves the store with all its tables",
            fun heir_exits_during_reclaim/0}
    ]}.

setup() ->
    ok = beamtalk_test_boot:telemetry(),
    %% The runtime app's supervisor would restart a heir or store this test
    %% stops: run against bare ones, and hand the app back afterwards.
    AppWasUp = whereis(beamtalk_runtime_sup) =/= undefined,
    case AppWasUp of
        true -> ok = application:stop(beamtalk_runtime);
        false -> ok
    end,
    ok = beamtalk_test_proc:stop_registered(beamtalk_trace_store),
    ok = beamtalk_test_proc:stop_registered(beamtalk_ets_heir),
    AppWasUp.

cleanup(AppWasUp) ->
    ok = beamtalk_test_proc:stop_registered(beamtalk_trace_store),
    ok = beamtalk_test_proc:stop_registered(beamtalk_ets_heir),
    case AppWasUp of
        true -> {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime);
        false -> ok
    end,
    ok.

heir_exits_during_reclaim() ->
    {started, Heir} = beamtalk_test_boot:ensure_server(beamtalk_ets_heir, [], #{unlink => true}),
    {started, First} = beamtalk_test_boot:ensure_server(beamtalk_trace_store, [], #{unlink => true}),
    %% The first store dies: every table passes to the heir.
    ok = gen_server:stop(First),
    ok = beamtalk_test_wait:sync(Heir),
    ?assertEqual([{T, Heir} || T <- ?TABLES], [{T, ets:info(T, owner)} || T <- ?TABLES]),
    %% A second store starts while the heir cannot answer, so its first
    %% reclaim waits in the heir's mailbox; the heir then exits, as it does
    %% when the runtime supervisor shuts down.
    ok = sys:suspend(Heir),
    Parent = self(),
    Starter = spawn(fun() ->
        Parent ! {started, self(), beamtalk_trace_store:start_link()},
        receive
            stop -> ok
        end
    end),
    ok = beamtalk_test_wait:until(fun() ->
        {message_queue_len, N} = process_info(Heir, message_queue_len),
        N > 0
    end),
    MRef = erlang:monitor(process, Heir),
    exit(Heir, shutdown),
    receive
        {'DOWN', MRef, process, Heir, _} -> ok
    end,
    {ok, Second} =
        receive
            {started, Starter, Result} -> Result
        end,
    try
        ?assertEqual(
            [{T, Second} || T <- ?TABLES],
            [{T, ets:info(T, owner)} || T <- ?TABLES]
        ),
        ?assertEqual(ok, beamtalk_trace_store:clear())
    after
        Starter ! stop
    end.
