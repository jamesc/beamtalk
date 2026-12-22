%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_boot_report_tests).

%%% **DDD Context:** REPL Session Context

-moduledoc "EUnit tests for beamtalk_boot_report (BT-6761).".

-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include_lib("eunit/include/eunit.hrl").
-include_lib("kernel/include/logger.hrl").

exit_reports_status_and_logged_messages_test() ->
    with_log(fun(Log) ->
        ok = beamtalk_boot_report:begin_boot(),
        ?LOG_ERROR("X is not set", [], #{domain => [beamtalk, user]}),
        ?LOG_ERROR("runtime noise", [], #{domain => [beamtalk, runtime]}),
        ?LOG_ERROR("otp noise", [], #{domain => [otp, sasl]}),
        Wrapped = {badmatch, {error, {app, {#{reason => {beamtalk_script_exit, 3}}, mfa}}}},
        ?assertEqual(3, beamtalk_boot_report:record_failure(error, Wrapped, [], Log)),
        ?assertEqual(<<"exit 3">>, status(Log)),
        ?assertEqual(
            <<"\n=== startup report ===\n  X is not set\n=== end report ===\n">>,
            read(Log)
        )
    end).

crash_reports_the_beamtalk_error_before_the_trace_test() ->
    with_log(fun(Log) ->
        ok = beamtalk_boot_report:begin_boot(),
        Error = beamtalk_error:with_message(
            beamtalk_error:new(user_error, 'AppSup'), <<"broken\nsecond line">>
        ),
        Reason = {badmatch, {error, {app, {Error, {m, start, []}}}}},
        ?assertEqual(1, beamtalk_boot_report:record_failure(error, Reason, [], Log)),
        ?assertEqual(<<"crash">>, status(Log)),
        ?assertMatch(
            <<"\n=== startup report ===\n  broken\n  second line\n=== end report ===\nerror:",
                _/binary>>,
            read(Log)
        )
    end).

crash_without_a_beamtalk_error_shows_the_innermost_reason_test() ->
    with_log(fun(Log) ->
        ok = beamtalk_boot_report:begin_boot(),
        Reason = {badmatch, {error, {app, {{shutdown, enoent}, {m, start, []}}}}},
        1 = beamtalk_boot_report:record_failure(error, Reason, [], Log),
        ?assertMatch(
            <<"\n=== startup report ===\n  enoent\n=== end report ===\n", _/binary>>, read(Log)
        )
    end).

started_writes_ok_and_stops_capturing_test() ->
    with_log(fun(Log) ->
        ok = beamtalk_boot_report:begin_boot(),
        ok = beamtalk_boot_report:started(Log),
        ?assertEqual(<<"ok">>, status(Log)),
        ?assertMatch({error, _}, logger:get_handler_config(beamtalk_boot_report))
    end).

a_message_logged_after_capture_ended_is_dropped_test() ->
    Event = #{level => error, msg => {string, "late"}, meta => #{time => 0}},
    ?assertEqual(ok, beamtalk_boot_report:log(Event, #{})).

with_log(Test) ->
    Dir = filename:join(
        temp_dir(), "bt_boot_report_" ++ beamtalk_test_unique:id()
    ),
    Log = filename:join(Dir, "startup.log"),
    ok = filelib:ensure_dir(Log),
    try
        Test(Log)
    after
        _ = logger:remove_handler(beamtalk_boot_report),
        _ = file:del_dir_r(Dir)
    end.

temp_dir() ->
    {beamtalk_string, Tmp} = beamtalk_file:'tempDirectory'(),
    binary_to_list(Tmp).

status(Log) ->
    read(filename:join(filename:dirname(Log), "startup.status")).

read(Path) ->
    {ok, Bin} = file:read_file(Path),
    Bin.
