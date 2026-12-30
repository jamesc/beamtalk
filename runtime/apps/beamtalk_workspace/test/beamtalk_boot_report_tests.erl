%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_boot_report_tests).

%%% **DDD Context:** REPL Session Context

-moduledoc "EUnit tests for beamtalk_boot_report (BT-6761).".

-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include_lib("eunit/include/eunit.hrl").
-include_lib("kernel/include/logger.hrl").

a_node_takes_its_permit_once_test() ->
    with_log(fun(Log) ->
        [Permit, Taken, Pid] = [
            filename:join(filename:dirname(Log), Name)
         || Name <- ["node.permit", "node.taken", "pid"]
        ],
        Take = fun() -> beamtalk_boot_report:take_permit(Permit, Taken, Pid) end,
        ?assertEqual(withdrawn, Take()),
        ?assertNot(filelib:is_file(Pid)),
        ok = file:write_file(Permit, ""),
        ?assertEqual(ok, Take()),
        ?assertEqual(list_to_binary(os:getpid()), read(Pid)),
        ?assertNot(filelib:is_file(Taken)),
        ?assertEqual(withdrawn, Take())
    end).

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

%% BT-7500: the CLI prints the report on a terminal as it is.
a_logged_message_has_no_control_characters_test() ->
    with_log(fun(Log) ->
        ok = beamtalk_boot_report:begin_boot(),
        ?LOG_ERROR("X is not set\r\e[2K", [], #{domain => [beamtalk, user]}),
        ?assertEqual(
            3, beamtalk_boot_report:record_failure(error, {beamtalk_script_exit, 3}, [], Log)
        ),
        ?assertEqual(
            <<"\n=== startup report ===\n  X is not set\\r\\e[2K\n=== end report ===\n">>,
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

a_foreground_node_shows_the_beamtalk_error_without_a_trace_test() ->
    Error = beamtalk_error:with_message(
        beamtalk_error:new(compiler_unavailable, 'Workspace'), <<"No compiler.">>
    ),
    {Text, 1} = beamtalk_boot_report:terminal_report(
        error, {badmatch, {error, {shutdown, Error}}}, [{m, f, 1, []}]
    ),
    Shown = unicode:characters_to_list(Text),
    ?assertNotEqual(nomatch, string:find(Shown, "No compiler.")),
    ?assertEqual(nomatch, string:find(Shown, "badmatch")).

a_foreground_node_shows_the_trace_of_an_erlang_error_test() ->
    {Text, 1} = beamtalk_boot_report:terminal_report(error, {badmatch, oops}, [{m, f, 1, []}]),
    Shown = unicode:characters_to_list(Text),
    ?assertMatch("oops\n" ++ _, Shown),
    ?assertNotEqual(nomatch, string:find(Shown, "[{m,f,1,[]}]")).

a_capture_that_was_killed_does_not_stop_the_next_test() ->
    Self = self(),
    Killed = spawn(fun() ->
        beamtalk_boot_report:capture(fun() ->
            Self ! captures,
            receive
                never -> ok
            end
        end)
    end),
    receive
        captures -> ok
    end,
    exit(Killed, kill),
    ok = beamtalk_test_wait:dead(Killed),
    ?assertEqual(done, beamtalk_boot_report:capture(fun() -> done end)).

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
