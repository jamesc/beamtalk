%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_trace_profile_tests).

%%% **DDD Context:** Runtime Context

-moduledoc """
BT-6061: `Tracing profile:`. One run is profiled by turning the per-class stats
on for it, diffing the counters before and after, and putting the stats flag
back (also when the run raises, or its process dies). Profiles may overlap.
""".
-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").
-include("beamtalk.hrl").

-define(CLASS, 'BT6061Probe').

profile_test_() ->
    {foreach, fun setup/0, fun cleanup/1, [
        {"reports only what the run did", fun reports_only_the_run/0},
        {"stats off before: back off after", fun restores_off/0},
        {"stats already on: stay on, numbers untouched", fun already_on_stays_on/0},
        {"full tracing is left on", fun tracing_stays_on/0},
        {"a raising run restores the flag and re-raises", fun raising_run_restores/0},
        {"a throw (non-local return) passes through", fun throw_passes_through/0},
        {"the value is whatever the run answers", fun value_is_the_runs_answer/0},
        {"rows are ordered by total time, then calls", fun rows_are_ordered/0},
        {"top caps the rows", fun top_caps_the_rows/0},
        {"errors are counted", fun errors_are_counted/0},
        {"nested profiles: the last one out restores", fun nested_profiles/0},
        {"overlapping windows: the last one out restores", fun overlapping_windows/0},
        {"a process that dies mid-profile releases its hold", fun dead_process_releases/0},
        {"enabling stats by hand during a profile keeps them on", fun manual_enable_pins/0},
        {"code_change upgrades the pre-profile state shape", fun code_change_upgrades_state/0},
        {"a store restart during a profile puts the flag back", fun restart_restores_the_flag/0},
        {"a store restart does not keep a stats flag that was on",
            fun restart_keeps_stats_that_were_on/0},
        {"clear inside the window does not break the report", fun clear_inside_the_window/0},
        {"a non-block argument is a type_error", fun non_block_rejected/0},
        {"top must be a positive integer", fun top_must_be_positive/0},
        {"the text report is a table", fun text_report/0},
        {"the JSON report leaves the value out", fun json_report/0}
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

send(Sel) ->
    beamtalk_telemetry:dispatch_span(self(), ?CLASS, Sel, sync, fun() -> {done, ok} end).

row(Sel, #{methods := Rows}) ->
    case [R || #{selector := S} = R <- Rows, S =:= Sel] of
        [R] -> R;
        [] -> none
    end.

reports_only_the_run() ->
    %% Sends before the run, with stats off, record nothing.
    send(probe),
    #{value := V, wall_ms := Wall, methods := [Row]} =
        beamtalk_tracing:run_profiled(
            fun() ->
                send(probe),
                send(probe),
                done
            end,
            10
        ),
    ?assertEqual(done, V),
    ?assert(Wall >= 0),
    ?assertMatch(#{class := <<"BT6061Probe">>, selector := probe, calls := 2, errors := 0}, Row),
    ?assert(maps:get(total_us, Row) >= 0),
    ?assert(maps:get(mean_us, Row) >= 0).

restores_off() ->
    ?assertNot(beamtalk_trace_store:stats_enabled()),
    #{methods := Rows} = beamtalk_tracing:run_profiled(fun() -> send(probe) end, 10),
    ?assertMatch([#{calls := 1}], Rows),
    ?assertNot(beamtalk_trace_store:stats_enabled()).

%% White-box: reads the class-stats table directly to check the entry survives a second enable; the public reader is gated by the same flag.
already_on_stays_on() ->
    ok = beamtalk_trace_store:enable_stats(),
    [send(probe) || _ <- lists:seq(1, 3)],
    Report = beamtalk_tracing:run_profiled(fun() -> send(probe) end, 10),
    ?assertMatch(#{calls := 1}, row(probe, Report)),
    ?assert(beamtalk_trace_store:stats_enabled()),
    %% The earlier numbers are still there: nothing was zeroed.
    [{_, Ref, Base}] = ets:lookup(beamtalk_agg_class_stats, {?CLASS, probe}),
    ?assertEqual(4, atomics:get(Ref, Base + 1)).

tracing_stays_on() ->
    ok = beamtalk_trace_store:enable(),
    _ = beamtalk_tracing:run_profiled(fun() -> send(probe) end, 10),
    ?assert(beamtalk_trace_store:is_enabled()),
    ?assert(beamtalk_trace_store:stats_enabled()).

raising_run_restores() ->
    ?assertError(
        boom,
        beamtalk_tracing:run_profiled(
            fun() ->
                send(probe),
                error(boom)
            end,
            10
        )
    ),
    ?assertNot(beamtalk_trace_store:stats_enabled()).

throw_passes_through() ->
    ?assertEqual(
        {caught, nlr},
        try
            beamtalk_tracing:run_profiled(fun() -> throw(nlr) end, 10)
        catch
            throw:nlr -> {caught, nlr}
        end
    ),
    ?assertNot(beamtalk_trace_store:stats_enabled()).

value_is_the_runs_answer() ->
    ?assertMatch(#{value := #{a := 1}}, beamtalk_tracing:run_profiled(fun() -> #{a => 1} end, 10)),
    ?assertMatch(#{value := nil}, beamtalk_tracing:run_profiled(fun() -> nil end, 10)).

rows_are_ordered() ->
    #{methods := Rows} = beamtalk_tracing:run_profiled(
        fun() ->
            send(quick),
            send(quick),
            beamtalk_telemetry:dispatch_span(self(), ?CLASS, slow, sync, fun() ->
                %% sleep: gives this method a measurably larger total time than the others
                timer:sleep(20),
                {done, ok}
            end),
            send(once)
        end,
        10
    ),
    %% The slow one is first; the rest follow by their (timing dependent) totals.
    ?assertMatch([#{selector := slow} | _], Rows),
    ?assertEqual(3, length(Rows)),
    Totals = [T || #{total_us := T} <- Rows],
    ?assertEqual(lists:reverse(lists:sort(Totals)), Totals).

top_caps_the_rows() ->
    #{methods := Rows} = beamtalk_tracing:run_profiled(
        fun() -> [send(S) || S <- [a, b, c]] end, 2
    ),
    ?assertEqual(2, length(Rows)).

errors_are_counted() ->
    Report = beamtalk_tracing:run_profiled(
        fun() ->
            try
                beamtalk_telemetry:dispatch_span(self(), ?CLASS, bad, sync, fun() -> error(nope) end)
            catch
                error:nope -> ok
            end
        end,
        10
    ),
    ?assertMatch(#{calls := 1, errors := 1}, row(bad, Report)).

nested_profiles() ->
    Outer = beamtalk_tracing:run_profiled(
        fun() ->
            _ = beamtalk_tracing:run_profiled(fun() -> send(inner) end, 10),
            %% The inner one ended: the outer window is still recording.
            ?assert(beamtalk_trace_store:stats_enabled()),
            send(outer)
        end,
        10
    ),
    %% The outer window saw both.
    ?assertMatch(#{calls := 1}, row(inner, Outer)),
    ?assertMatch(#{calls := 1}, row(outer, Outer)),
    ?assertNot(beamtalk_trace_store:stats_enabled()).

overlapping_windows() ->
    {TokenA, BaseA} = beamtalk_trace_store:profile_begin(),
    send(first),
    {TokenB, BaseB} = beamtalk_trace_store:profile_begin(),
    send(second),
    RowsA = beamtalk_trace_store:profile_end(TokenA, BaseA),
    ?assert(beamtalk_trace_store:stats_enabled()),
    RowsB = beamtalk_trace_store:profile_end(TokenB, BaseB),
    ?assertNot(beamtalk_trace_store:stats_enabled()),
    ?assertEqual([first, second], lists:sort([S || #{selector := S} <- RowsA])),
    ?assertEqual([second], [S || #{selector := S} <- RowsB]).

dead_process_releases() ->
    {Pid, Mon} = spawn_monitor(fun() -> _ = beamtalk_trace_store:profile_begin() end),
    receive
        {'DOWN', Mon, process, Pid, _} -> ok
    end,
    %% The store handles its `'DOWN'` before it answers this call.
    ok = beamtalk_test_wait:sync(beamtalk_trace_store),
    ?assertNot(beamtalk_trace_store:stats_enabled()).

manual_enable_pins() ->
    _ = beamtalk_tracing:run_profiled(fun() -> ok = beamtalk_trace_store:enable_stats() end, 10),
    ?assert(beamtalk_trace_store:stats_enabled()).

restart_restores_the_flag() ->
    {_Token, _Baseline} = beamtalk_trace_store:profile_begin(),
    ?assert(beamtalk_trace_store:stats_enabled()),
    restart_store(),
    ?assertNot(beamtalk_trace_store:stats_enabled()).

restart_keeps_stats_that_were_on() ->
    ok = beamtalk_trace_store:enable_stats(),
    {_Token, _Baseline} = beamtalk_trace_store:profile_begin(),
    restart_store(),
    ?assert(beamtalk_trace_store:stats_enabled()).

code_change_upgrades_state() ->
    %% `{state, Timer, Vm, SweepCont}` is what releases before BT-6061 run with.
    lists:foreach(
        fun(SweepCont) ->
            {ok, New} = beamtalk_trace_store:code_change(
                "old", {state, undefined, #{}, SweepCont}, []
            ),
            %% The record grew: sweep timer, vm stats, sweep cont, profiles,
            %% profile restore, generation.
            ?assertEqual(7, tuple_size(New)),
            ?assertEqual(state, element(1, New)),
            ?assertEqual(SweepCont, element(4, New)),
            ?assertEqual(#{}, element(5, New))
        end,
        [undefined, {make_ref(), continuation}]
    ).

%% Stop the store and wait for a new one to be up. A supervised store is
%% restarted asynchronously, and the new process is registered before its
%% `init/1` (where the lost profile's flag is put back) has run, so a bare
%% `ensure_server` can answer with a store that is still starting. `sys:get_state`
%% is handled only once `init/1` has returned.
restart_store() ->
    Old = whereis(beamtalk_trace_store),
    kill_store(),
    %% A supervised store comes back by itself: starting a bare one here would
    %% race the supervisor's restart (BT-6131), which then fails with
    %% `already_started` until its restart intensity is spent and it takes the
    %% heir down with it. Only a bare store is started by hand.
    case whereis(beamtalk_runtime_sup) of
        undefined ->
            _ = beamtalk_test_boot:ensure_server(beamtalk_trace_store);
        _Sup ->
            ok = beamtalk_test_wait:until(fun() ->
                case whereis(beamtalk_trace_store) of
                    New when is_pid(New) -> New =/= Old;
                    undefined -> false
                end
            end)
    end,
    ok = beamtalk_test_wait:sync(beamtalk_trace_store),
    ?assertNotEqual(Old, whereis(beamtalk_trace_store)).

kill_store() ->
    %% Stopped without a normal-exit cleanup of the profile holds: they live in
    %% the process state, which is gone with it. (`stop` rather than `kill`: the
    %% eunit fixture process is linked to the store.)
    ok = gen_server:stop(whereis(beamtalk_trace_store)).

clear_inside_the_window() ->
    ok = beamtalk_trace_store:enable_stats(),
    send(probe),
    Report = beamtalk_tracing:run_profiled(
        fun() ->
            send(probe),
            ok = beamtalk_trace_store:clear(),
            send(probe)
        end,
        10
    ),
    %% The counters were zeroed mid-window: what ran since the clear is
    %% reported (once), what ran before it in the window is gone.
    ?assertMatch(#{calls := 1}, row(probe, Report)).

non_block_rejected() ->
    ?assertBtError(type_error, 'Tracing', 'profile:', beamtalk_tracing:profile(42)),
    ?assertBtError(
        type_error, 'Tracing', 'profile:', beamtalk_tracing:profile(fun(_) -> ok end, 3)
    ),
    ?assertNot(beamtalk_trace_store:stats_enabled()).

top_must_be_positive() ->
    ?assertError(
        #beamtalk_error{kind = type_error, class = 'Tracing', selector = 'profile:top:'},
        beamtalk_tracing:profile(fun() -> ok end, 0)
    ),
    ?assertNot(beamtalk_trace_store:stats_enabled()).

text_report() ->
    Report = beamtalk_tracing:run_profiled(
        fun() ->
            send(probe),
            3
        end,
        10
    ),
    Text = binary:split(beamtalk_tracing:profile_text(Report), <<"\n">>, [global]),
    [Head, Header, Row] = Text,
    ?assertMatch(<<"Profile: ", _/binary>>, Head),
    ?assertNotEqual(nomatch, binary:match(Head, <<"ms wall, value 3">>)),
    ?assertNotEqual(nomatch, binary:match(Header, <<"calls">>)),
    ?assertNotEqual(nomatch, binary:match(Row, <<"BT6061Probe>>probe">>)),
    Empty = beamtalk_tracing:run_profiled(fun() -> ok end, 10),
    ?assertNotEqual(
        nomatch, binary:match(beamtalk_tracing:profile_text(Empty), <<"no actor methods ran">>)
    ),
    %% The same text through the Beamtalk String wrapper, class as a String.
    #{methods := [R | _]} = Report,
    BtReport = Report#{
        methods := [R#{class := beamtalk_primitive:string_from_binary(maps:get(class, R))}]
    },
    ?assertEqual(
        {beamtalk_string, beamtalk_tracing:profile_text(Report)},
        beamtalk_tracing:profileText(BtReport)
    ).

json_report() ->
    Report = beamtalk_tracing:run_profiled(
        fun() ->
            send(probe),
            secret
        end,
        10
    ),
    Json = beamtalk_tracing:profile_json(Report),
    ?assertNot(maps:is_key(<<"value">>, Json)),
    ?assertMatch(
        #{
            <<"wall_ms">> := _,
            <<"methods">> := [
                #{
                    <<"class">> := <<"BT6061Probe">>,
                    <<"selector">> := <<"probe">>,
                    <<"calls">> := 1,
                    <<"errors">> := 0
                }
            ]
        },
        Json
    ),
    %% It encodes as JSON without help.
    ?assert(is_binary(iolist_to_binary(json:encode(Json)))).
