%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0
%%% **DDD Context:** Runtime Context

-module(beamtalk_json_formatter_tests).

-moduledoc """
EUnit tests for beamtalk_json_formatter module.

Tests JSON log formatting: field inclusion, time formatting, and
metadata extraction.
""".
-include_lib("eunit/include/eunit.hrl").

%%====================================================================
%% Tests
%%====================================================================

check_config_accepts_any_test() ->
    ?assertEqual(ok, beamtalk_json_formatter:check_config(#{})),
    ?assertEqual(ok, beamtalk_json_formatter:check_config(#{custom => true})).

format_returns_iodata_with_newline_test() ->
    Event = #{
        level => info,
        msg => {string, "hello world"},
        meta => #{time => erlang:system_time(microsecond)}
    },
    Result = beamtalk_json_formatter:format(Event, #{}),
    Bin = iolist_to_binary(Result),
    %% Should end with a newline
    ?assertEqual($\n, binary:last(Bin)),
    %% Should be valid JSON (minus the trailing newline)
    JsonBin = binary:part(Bin, 0, byte_size(Bin) - 1),
    Decoded = json:decode(JsonBin),
    ?assert(is_map(Decoded)).

format_includes_required_fields_test() ->
    Event = #{
        level => warning,
        msg => {string, "test message"},
        meta => #{time => erlang:system_time(microsecond)}
    },
    Decoded = decode_event(Event),
    ?assertEqual(<<"warning">>, maps:get(<<"level">>, Decoded)),
    ?assertEqual(<<"test message">>, maps:get(<<"msg">>, Decoded)),
    ?assert(maps:is_key(<<"time">>, Decoded)).

format_includes_beamtalk_class_metadata_test() ->
    Event = #{
        level => info,
        msg => {string, "actor started"},
        meta => #{
            time => erlang:system_time(microsecond),
            beamtalk_class => 'Counter'
        }
    },
    Decoded = decode_event(Event),
    ?assertEqual(<<"Counter">>, maps:get(<<"class">>, Decoded)).

format_includes_beamtalk_selector_metadata_test() ->
    Event = #{
        level => debug,
        msg => {string, "dispatch"},
        meta => #{
            time => erlang:system_time(microsecond),
            beamtalk_selector => increment
        }
    },
    Decoded = decode_event(Event),
    ?assertEqual(<<"increment">>, maps:get(<<"selector">>, Decoded)).

format_includes_domain_metadata_test() ->
    Event = #{
        level => info,
        msg => {string, "domain test"},
        meta => #{
            time => erlang:system_time(microsecond),
            domain => [beamtalk, runtime]
        }
    },
    Decoded = decode_event(Event),
    ?assertEqual(<<"beamtalk.runtime">>, maps:get(<<"domain">>, Decoded)).

format_includes_mfa_metadata_test() ->
    Event = #{
        level => info,
        msg => {string, "mfa test"},
        meta => #{
            time => erlang:system_time(microsecond),
            mfa => {my_module, my_fun, 2}
        }
    },
    Decoded = decode_event(Event),
    ?assertEqual(<<"my_module:my_fun/2">>, maps:get(<<"mfa">>, Decoded)).

format_includes_pid_metadata_test() ->
    Event = #{
        level => info,
        msg => {string, "pid test"},
        meta => #{
            time => erlang:system_time(microsecond),
            pid => self()
        }
    },
    Decoded = decode_event(Event),
    ?assert(maps:is_key(<<"pid">>, Decoded)).

format_omits_absent_optional_fields_test() ->
    Event = #{
        level => error,
        msg => {string, "bare event"},
        meta => #{time => erlang:system_time(microsecond)}
    },
    Decoded = decode_event(Event),
    ?assertNot(maps:is_key(<<"class">>, Decoded)),
    ?assertNot(maps:is_key(<<"selector">>, Decoded)),
    ?assertNot(maps:is_key(<<"domain">>, Decoded)),
    ?assertNot(maps:is_key(<<"mfa">>, Decoded)),
    ?assertNot(maps:is_key(<<"pid">>, Decoded)).

format_handles_format_args_msg_test() ->
    Event = #{
        level => info,
        msg => {"Count is ~B", [42]},
        meta => #{time => erlang:system_time(microsecond)}
    },
    Decoded = decode_event(Event),
    ?assertEqual(<<"Count is 42">>, maps:get(<<"msg">>, Decoded)).

format_time_is_iso8601_test() ->
    Event = #{
        level => info,
        msg => {string, "time test"},
        meta => #{time => erlang:system_time(microsecond)}
    },
    Decoded = decode_event(Event),
    TimeBin = maps:get(<<"time">>, Decoded),
    %% Should match ISO 8601 pattern: YYYY-MM-DDTHH:MM:SS.mmmZ
    ?assertMatch(
        <<_:4/binary, $-, _:2/binary, $-, _:2/binary, $T, _:2/binary, $:, _:2/binary, $:,
            _:2/binary, $., _:3/binary, $Z>>,
        TimeBin
    ).

%%====================================================================
%% OTP Report Tests
%%====================================================================

format_gen_server_terminate_report_test() ->
    Report = #{
        label => {gen_server, terminate},
        name => my_server,
        reason => {error, function_clause}
    },
    Event = #{
        level => error,
        msg => {report, Report},
        meta => #{time => erlang:system_time(microsecond)}
    },
    Decoded = decode_event(Event),
    %% Msg now includes the reason for context
    MsgBin = maps:get(<<"msg">>, Decoded),
    ?assertNotEqual(nomatch, binary:match(MsgBin, <<"gen_server my_server terminated">>)),
    ?assertEqual(<<"gen_server_terminate">>, maps:get(<<"report_type">>, Decoded)),
    ?assert(maps:is_key(<<"reason">>, Decoded)),
    %% Should infer domain as "otp"
    ?assertEqual(<<"otp">>, maps:get(<<"domain">>, Decoded)),
    %% Server name goes in "name" field, not "mfa"
    ?assertEqual(<<"my_server">>, maps:get(<<"name">>, Decoded)),
    ?assertNot(maps:is_key(<<"mfa">>, Decoded)).

format_supervisor_progress_report_test() ->
    Report = #{
        label => {supervisor, progress},
        supervisor => {local, my_sup},
        started => [{id, my_child}, {pid, self()}]
    },
    Event = #{
        level => info,
        msg => {report, Report},
        meta => #{time => erlang:system_time(microsecond)}
    },
    Decoded = decode_event(Event),
    ?assert(binary:match(maps:get(<<"msg">>, Decoded), <<"Supervisor">>) =/= nomatch),
    ?assertEqual(<<"supervisor_progress">>, maps:get(<<"report_type">>, Decoded)),
    ?assertEqual(<<"otp">>, maps:get(<<"domain">>, Decoded)),
    %% Supervisor name goes in "name" field, not "mfa"
    ?assertEqual(<<"{local,my_sup}">>, maps:get(<<"name">>, Decoded)),
    ?assertNot(maps:is_key(<<"mfa">>, Decoded)).

format_supervisor_child_terminated_report_test() ->
    Report = #{
        label => {supervisor, child_terminated},
        supervisor => {local, my_sup},
        reason => normal
    },
    Event = #{
        level => warning,
        msg => {report, Report},
        meta => #{time => erlang:system_time(microsecond)}
    },
    Decoded = decode_event(Event),
    ?assertEqual(<<"supervisor_child_terminated">>, maps:get(<<"report_type">>, Decoded)),
    ?assertEqual(<<"otp">>, maps:get(<<"domain">>, Decoded)).

format_proc_lib_crash_report_test() ->
    Report = #{
        label => {proc_lib, crash},
        report => [
            {error_info, {exit, crashed, []}},
            {initial_call, {my_mod, init, 1}}
        ]
    },
    Event = #{
        level => error,
        msg => {report, Report},
        meta => #{time => erlang:system_time(microsecond)}
    },
    Decoded = decode_event(Event),
    ?assertEqual(<<"proc_lib_crash">>, maps:get(<<"report_type">>, Decoded)),
    ?assertEqual(<<"otp">>, maps:get(<<"domain">>, Decoded)),
    ?assert(maps:is_key(<<"initial_call">>, Decoded)).

format_explicit_domain_overrides_inference_test() ->
    %% When domain is explicitly set, it should take precedence over inference
    Report = #{label => {gen_server, terminate}, name => my_server, reason => normal},
    Event = #{
        level => error,
        msg => {report, Report},
        meta => #{
            time => erlang:system_time(microsecond),
            domain => [beamtalk, runtime]
        }
    },
    Decoded = decode_event(Event),
    ?assertEqual(<<"beamtalk.runtime">>, maps:get(<<"domain">>, Decoded)).

format_unknown_report_no_domain_inference_test() ->
    %% Unknown reports should not get a domain inferred
    Report = #{some_key => some_value},
    Event = #{
        level => info,
        msg => {report, Report},
        meta => #{time => erlang:system_time(microsecond)}
    },
    Decoded = decode_event(Event),
    ?assertNot(maps:is_key(<<"domain">>, Decoded)).

format_report_with_callback_test() ->
    %% Reports with report_cb should use the callback for message formatting
    Report = #{custom => data},
    Event = #{
        level => info,
        msg => {report, Report},
        meta => #{
            time => erlang:system_time(microsecond),
            report_cb => fun(_R) -> {"Custom: ~s", ["formatted"]} end
        }
    },
    Decoded = decode_event(Event),
    ?assertEqual(<<"Custom: formatted">>, maps:get(<<"msg">>, Decoded)).

format_stdlib_domain_test() ->
    Event = #{
        level => info,
        msg => {string, "stdlib domain test"},
        meta => #{
            time => erlang:system_time(microsecond),
            domain => [beamtalk, stdlib]
        }
    },
    Decoded = decode_event(Event),
    ?assertEqual(<<"beamtalk.stdlib">>, maps:get(<<"domain">>, Decoded)).

%%====================================================================
%% Extra Metadata Tests
%%====================================================================

format_includes_extra_metadata_test() ->
    Event = #{
        level => error,
        msg => {string, "handler crashed"},
        meta => #{
            time => erlang:system_time(microsecond),
            reason => badarg,
            error_class => error
        }
    },
    Decoded = decode_event(Event),
    ?assertEqual(<<"badarg">>, maps:get(<<"reason">>, Decoded)),
    ?assertEqual(<<"error">>, maps:get(<<"error_class">>, Decoded)).

format_includes_stacktrace_metadata_test() ->
    Stack = [{my_mod, my_fun, 2, [{file, "my_mod.erl"}, {line, 42}]}],
    Event = #{
        level => error,
        msg => {string, "crashed"},
        meta => #{
            time => erlang:system_time(microsecond),
            stacktrace => Stack
        }
    },
    Decoded = decode_event(Event),
    [Frame] = maps:get(<<"stacktrace">>, Decoded),
    ?assertEqual(<<"my_mod">>, maps:get(<<"module">>, Frame)).

%% BT-4815 / BT-4819: the JSON stacktrace uses the shared frame renderer and
%% carries both forms per frame (display string plus raw module, function and
%% arity); the raw `mfa` log field is unchanged.
format_stacktrace_carries_both_forms_test() ->
    Stack = [
        {lists, foldl, 3, [{file, "lists.erl"}, {line, 2471}]},
        {'bt@user@bt4815_json_miss', '-run/0-fun-0-', 1, [{file, "a.bt"}, {line, 9}]},
        {gen_server, try_handle_call, 4, [{file, "gen_server.erl"}, {line, 1}]}
    ],
    Event = #{
        level => error,
        msg => {string, "crashed"},
        meta => #{
            time => erlang:system_time(microsecond),
            mfa => {lists, foldl, 3},
            stacktrace => Stack
        }
    },
    Decoded = decode_event(Event),
    [First, Second, Third] = maps:get(<<"stacktrace">>, Decoded),
    ?assertEqual(<<"lists:foldl/3 (lists.erl:2471)">>, maps:get(<<"display">>, First)),
    ?assertEqual(<<"lists">>, maps:get(<<"module">>, First)),
    ?assertEqual(<<"foldl">>, maps:get(<<"function">>, First)),
    ?assertEqual(3, maps:get(<<"arity">>, First)),
    ?assertEqual(
        <<"[] in bt@user@bt4815_json_miss>>run (a.bt:9)">>, maps:get(<<"display">>, Second)
    ),
    %% the raw module survives a class-table miss
    ?assertEqual(<<"bt@user@bt4815_json_miss">>, maps:get(<<"module">>, Second)),
    ?assertEqual(<<"-run/0-fun-0-">>, maps:get(<<"function">>, Second)),
    %% hidden frames are present, flagged
    ?assertEqual(true, maps:get(<<"hidden">>, Third)),
    ?assertEqual(<<"lists:foldl/3">>, maps:get(<<"mfa">>, Decoded)).

format_handles_unicode_format_args_test() ->
    %% Unicode arrows (→) in format strings previously crashed iolist_to_binary
    Event = #{
        level => notice,
        msg => {"Migrate: load-file ~ts ~ts", [<<226, 134, 146>>, <<"reload">>]},
        meta => #{time => erlang:system_time(microsecond)}
    },
    Decoded = decode_event(Event),
    ?assert(is_binary(maps:get(<<"msg">>, Decoded))).

format_extra_meta_handles_binary_keys_test() ->
    %% User-supplied metadata (e.g. from Beamtalk Dictionary) may have binary keys
    Event = #{
        level => info,
        msg => {string, "test"},
        meta => #{
            time => erlang:system_time(microsecond),
            <<"prompt_length">> => 42
        }
    },
    Decoded = decode_event(Event),
    ?assertEqual(<<"42">>, maps:get(<<"prompt_length">>, Decoded)).

%% BT-7500: `json` leaves DEL and C1 as they are, and raises on bytes that are no text.
format_escapes_what_a_terminal_acts_on_test() ->
    Event = #{
        level => info,
        msg => {string, <<"a", 16#9B/utf8, "2K", 16#7F, "ü"/utf8>>},
        meta => #{time => 0, body => <<16#FF>>, <<16#FE>> => 1}
    },
    Line = iolist_to_binary(beamtalk_json_formatter:format(Event, #{})),
    ?assertMatch({_, _}, binary:match(Line, <<"a\\u009B2K\\u007Fü"/utf8>>)),
    ?assertMatch(
        #{
            <<"msg">> := <<"a", 16#9B/utf8, "2K", 16#7F, "ü"/utf8>>,
            <<"body">> := <<"<<FF>>">>,
            <<"<<FE>>">> := <<"1">>
        },
        json:decode(string:trim(Line))
    ).

%% BT-7500: a line can't be made to show another level, message or time.
format_extra_meta_replaces_no_field_test() ->
    Decoded = decode_event(#{
        level => warning,
        msg => {string, "real"},
        meta => #{
            time => 0,
            beamtalk_class => 'Shop',
            level => debug,
            msg => <<"forged">>,
            <<"time">> => <<"1999">>,
            class => 'Other',
            %% The new name is taken: neither value is lost.
            meta_level => 7
        }
    }),
    ?assertMatch(
        #{
            <<"level">> := <<"warning">>,
            <<"msg">> := <<"real">>,
            <<"time">> := <<"1970-", _/binary>>,
            <<"class">> := <<"Shop">>,
            <<"meta_msg">> := <<"forged">>,
            <<"meta_time">> := <<"1999">>,
            <<"meta_class">> := <<"Other">>
        },
        Decoded
    ),
    ?assertEqual(
        [<<"7">>, <<"debug">>],
        lists:sort([
            maps:get(Key, Decoded)
         || Key <- [<<"meta_level">>, <<"meta_meta_level">>]
        ])
    ).

%% A String key with the name of a field that this line happens not to have is no field
%% of the log either.
format_string_key_is_no_field_of_the_log_test() ->
    Names = [<<"mfa">>, <<"pid">>, <<"domain">>, <<"class">>, <<"selector">>],
    Decoded = decode_event(#{
        level => info,
        msg => {string, "real"},
        meta => maps:from_list([{time, 0} | [{Name, <<"forged">>} || Name <- Names]])
    }),
    ?assertEqual(
        lists:sort([<<"time">>, <<"level">>, <<"msg">> | [<<"meta_", N/binary>> || N <- Names]]),
        lists:sort(maps:keys(Decoded))
    ).

%% The runtime's own events name a class and a selector with these plain keys.
format_plain_class_and_selector_of_the_runtime_test() ->
    Decoded = decode_event(#{
        level => warning,
        msg => {string, "Class not registered"},
        meta => #{time => 0, class => 'Shop', selector => 'sell:', <<"class">> => <<"forged">>}
    }),
    ?assertMatch(
        #{
            <<"class">> := <<"Shop">>,
            <<"selector">> := <<"sell:">>,
            <<"meta_class">> := <<"forged">>
        },
        Decoded
    ).

format_extra_meta_excludes_standard_keys_test() ->
    Event = #{
        level => info,
        msg => {string, "test"},
        meta => #{
            time => erlang:system_time(microsecond),
            gl => self(),
            file => "test.erl",
            line => 10
        }
    },
    Decoded = decode_event(Event),
    ?assertNot(maps:is_key(<<"gl">>, Decoded)),
    ?assertNot(maps:is_key(<<"file">>, Decoded)),
    ?assertNot(maps:is_key(<<"line">>, Decoded)).

format_time_missing_returns_unknown_test() ->
    Event = #{
        level => info,
        msg => {string, "no time"},
        meta => #{}
    },
    Decoded = decode_event(Event),
    ?assertEqual(<<"unknown">>, maps:get(<<"time">>, Decoded)).

format_supervisor_progress_proplist_report_test() ->
    %% Supervisor progress with data nested in `report` key (OTP format)
    Report = #{
        label => {supervisor, progress},
        report => [
            {supervisor, {local, my_sup}},
            {started, [{id, child_worker}, {pid, self()}]}
        ]
    },
    Event = #{
        level => info,
        msg => {report, Report},
        meta => #{time => erlang:system_time(microsecond)}
    },
    Decoded = decode_event(Event),
    ?assertEqual(<<"supervisor_progress">>, maps:get(<<"report_type">>, Decoded)),
    MsgBin = maps:get(<<"msg">>, Decoded),
    ?assertNotEqual(nomatch, binary:match(MsgBin, <<"Supervisor">>)).

format_supervisor_child_terminated_proplist_report_test() ->
    %% Supervisor child_terminated with data nested in `report` key (OTP format)
    Report = #{
        label => {supervisor, child_terminated},
        report => [
            {supervisor, {local, test_sup}},
            {reason, shutdown},
            {offender, [{id, my_worker}, {pid, self()}]}
        ]
    },
    Event = #{
        level => error,
        msg => {report, Report},
        meta => #{time => erlang:system_time(microsecond)}
    },
    Decoded = decode_event(Event),
    ?assertEqual(<<"supervisor_child_terminated">>, maps:get(<<"report_type">>, Decoded)),
    MsgBin = maps:get(<<"msg">>, Decoded),
    ?assertNotEqual(nomatch, binary:match(MsgBin, <<"test_sup">>)).

format_supervisor_child_terminated_with_offender_test() ->
    %% child_terminated with top-level offender key
    Report = #{
        label => {supervisor, child_terminated},
        supervisor => {local, my_sup},
        reason => normal,
        offender => [{id, my_child}, {pid, self()}]
    },
    Event = #{
        level => warning,
        msg => {report, Report},
        meta => #{time => erlang:system_time(microsecond)}
    },
    Decoded = decode_event(Event),
    ?assertEqual(<<"supervisor_child_terminated">>, maps:get(<<"report_type">>, Decoded)),
    MsgBin = maps:get(<<"msg">>, Decoded),
    ?assertNotEqual(nomatch, binary:match(MsgBin, <<"my_child">>)).

format_non_map_report_test() ->
    %% Non-map report (e.g., a list) should be formatted via fallback
    Event = #{
        level => info,
        msg => {report, [{key, value}]},
        meta => #{time => erlang:system_time(microsecond)}
    },
    Decoded = decode_event(Event),
    ?assert(is_binary(maps:get(<<"msg">>, Decoded))).

format_report_with_arity2_callback_test() ->
    %% report_cb as arity-2 function
    Report = #{data => 42},
    Event = #{
        level => info,
        msg => {report, Report},
        meta => #{
            time => erlang:system_time(microsecond),
            report_cb => fun(_R, _Opts) -> <<"arity2 formatted">> end
        }
    },
    Decoded = decode_event(Event),
    ?assertEqual(<<"arity2 formatted">>, maps:get(<<"msg">>, Decoded)).

format_extra_meta_pid_value_test() ->
    Pid = self(),
    Event = #{
        level => info,
        msg => {string, "pid meta"},
        meta => #{
            time => erlang:system_time(microsecond),
            spawned_by => Pid
        }
    },
    Decoded = decode_event(Event),
    PidBin = maps:get(<<"spawned_by">>, Decoded),
    ?assert(is_binary(PidBin)),
    ?assertNotEqual(nomatch, binary:match(PidBin, <<"<">>)).

format_extra_meta_integer_value_test() ->
    Event = #{
        level => info,
        msg => {string, "integer meta"},
        meta => #{
            time => erlang:system_time(microsecond),
            retry_count => 3
        }
    },
    Decoded = decode_event(Event),
    ?assertEqual(<<"3">>, maps:get(<<"retry_count">>, Decoded)).

format_non_list_stacktrace_test() ->
    %% Non-list stacktrace (e.g., from Core Erlang catch)
    Event = #{
        level => error,
        msg => {string, "crash"},
        meta => #{
            time => erlang:system_time(microsecond),
            stacktrace => {some, tuple, data}
        }
    },
    Decoded = decode_event(Event),
    %% Always an array of frame objects, even for a shape that is not a stack.
    [Frame] = maps:get(<<"stacktrace">>, Decoded),
    ?assert(is_binary(maps:get(<<"display">>, Frame))),
    ?assertEqual(null, maps:get(<<"module">>, Frame)),
    ?assertEqual(0, maps:get(<<"arity">>, Frame)).

format_application_controller_domain_inference_test() ->
    Report = #{label => {application_controller, progress}},
    Event = #{
        level => info,
        msg => {report, Report},
        meta => #{time => erlang:system_time(microsecond)}
    },
    Decoded = decode_event(Event),
    ?assertEqual(<<"otp">>, maps:get(<<"domain">>, Decoded)).

%% A binary in the domain list makes atom_to_list/1 raise inside format_domain/1.
format_falls_back_on_formatter_failure_test() ->
    Decoded = decode_event(#{
        level => info,
        msg => {string, "safe msg"},
        meta => #{time => 0, domain => [<<"not-an-atom">>]}
    }),
    ?assertMatch(
        #{
            <<"time">> := <<"1970-", _/binary>>,
            <<"level">> := <<"info">>,
            <<"msg">> := <<"safe msg">>,
            <<"formatter_error">> := <<"error:", _/binary>>
        },
        Decoded
    ).

%% The message can't start a line of its own there, whatever form it has, nor can what
%% the formatter raised: a stacktrace that is an improper list raises, and is shown.
a_list_that_is_no_text_is_printed_test() ->
    Line = beamtalk_json_formatter:format(
        #{level => error, msg => {string, [foo, bar]}, meta => #{time => 0}}, #{}
    ),
    ?assertMatch(
        #{<<"msg">> := <<"[foo,bar]">>} = Fields when
            not is_map_key(<<"formatter_error">>, Fields),
        json:decode(iolist_to_binary(Line))
    ).

format_fallback_is_one_line_without_control_characters_test_() ->
    Forged = <<"x\r\n{\"level\":\"error\"}\e[2K", 16#9B/utf8, "1A", 16#7F>>,
    Long = [{Forged, N} || N <- lists:seq(1, 40)],
    [
        ?_test(begin
            Line = iolist_to_binary(
                beamtalk_json_formatter:format(
                    #{level => info, msg => Msg, meta => Meta#{time => 0}}, #{}
                )
            ),
            [Body, <<>>] = binary:split(Line, <<"\n">>),
            ?assertEqual(
                [],
                [
                    C
                 || <<C/utf8>> <= Body, C < 16#20 orelse (C >= 16#7F andalso C =< 16#9F)
                ]
            ),
            ?assertMatch(#{<<"formatter_error">> := _}, json:decode(Body))
        end)
     || Msg <- [
            {string, Forged},
            {string, unicode:characters_to_list(Forged)},
            {string, [foo, Forged]},
            {"~ts", [Forged]},
            {"~ts ~ts", [Forged]},
            {report, Long},
            {report, #{text => Forged}}
        ],
        Meta <- [
            #{stacktrace => [{m, f, 1, []} | Forged]},
            #{domain => [Forged | Long]}
        ]
    ].

format_handles_format_args_with_binary_test() ->
    %% The exact pattern produced by the Logger intrinsic codegen
    Event = #{
        level => info,
        msg => {"~ts", [<<"http server started">>]},
        meta => #{time => erlang:system_time(microsecond)}
    },
    Decoded = decode_event(Event),
    ?assertEqual(<<"http server started">>, maps:get(<<"msg">>, Decoded)).

%%====================================================================
%% Error-path Tests
%%====================================================================

%% Exercises format_reason_with_bt_error/2 BtError branch: when the crash
%% reason in a gen_server terminate report contains a beamtalk error, the
%% formatted BT error message is used in the msg field instead of the raw term.
format_gen_server_terminate_with_bt_error_reason_test() ->
    BtError = beamtalk_error:new(does_not_understand, 'Counter', 'increment'),
    WrappedError = #{'$beamtalk_class' => 'NoSuchMethodError', error => BtError},
    Event = #{
        level => error,
        msg =>
            {report, #{
                label => {gen_server, terminate},
                name => my_counter_server,
                reason => WrappedError
            }},
        meta => #{time => erlang:system_time(microsecond)}
    },
    Decoded = decode_event(Event),
    Msg = maps:get(<<"msg">>, Decoded),
    ?assertNotEqual(nomatch, binary:match(Msg, <<"Counter has no">>)),
    %% If the BtError branch was NOT taken, the raw ~tp of WrappedError would
    %% include the '$beamtalk_class' atom key. Its absence confirms extraction.
    ?assertEqual(nomatch, binary:match(Msg, <<"$beamtalk_class">>)).

%% Exercises format_reason_with_bt_error/2 AND format_reason_concise/1 BtError
%% branches (top-level key form): when a supervisor child_terminated report has
%% a beamtalk error as the termination reason both the msg field and the
%% structured reason field use the BT error message.
format_supervisor_child_terminated_with_bt_error_reason_test() ->
    BtError = beamtalk_error:new(does_not_understand, 'Worker', 'process'),
    WrappedError = #{'$beamtalk_class' => 'NoSuchMethodError', error => BtError},
    Event = #{
        level => error,
        msg =>
            {report, #{
                label => {supervisor, child_terminated},
                supervisor => test_sup,
                reason => WrappedError,
                offender => [{id, worker_child}, {pid, self()}]
            }},
        meta => #{time => erlang:system_time(microsecond)}
    },
    Decoded = decode_event(Event),
    Msg = maps:get(<<"msg">>, Decoded),
    ?assertNotEqual(nomatch, binary:match(Msg, <<"Worker has no">>)),
    %% If the BtError branch was NOT taken, the raw ~tp of WrappedError would
    %% include the '$beamtalk_class' atom key. Its absence confirms extraction.
    ?assertEqual(nomatch, binary:match(Msg, <<"$beamtalk_class">>)),
    %% format_reason_concise/1 BtError branch: the reason field also uses the BT error message
    Reason = maps:get(<<"reason">>, Decoded),
    ?assertNotEqual(nomatch, binary:match(Reason, <<"Worker has no">>)),
    ?assertEqual(nomatch, binary:match(Reason, <<"$beamtalk_class">>)).

%% Exercises format_reason_with_bt_error/2 BtError branch in the proplist-form
%% supervisor child_terminated handler (data nested under `report` key).
format_supervisor_child_terminated_proplist_with_bt_error_test() ->
    BtError = beamtalk_error:new(does_not_understand, 'Service', 'call'),
    WrappedError = #{'$beamtalk_class' => 'NoSuchMethodError', error => BtError},
    Event = #{
        level => error,
        msg =>
            {report, #{
                label => {supervisor, child_terminated},
                report => [
                    {supervisor, {local, svc_sup}},
                    {reason, WrappedError},
                    {offender, [{id, svc_worker}]}
                ]
            }},
        meta => #{time => erlang:system_time(microsecond)}
    },
    Decoded = decode_event(Event),
    Msg = maps:get(<<"msg">>, Decoded),
    ?assertNotEqual(nomatch, binary:match(Msg, <<"Service has no">>)),
    %% If the BtError branch was NOT taken, the raw ~tp of WrappedError would
    %% include the '$beamtalk_class' atom key. Its absence confirms extraction.
    ?assertEqual(nomatch, binary:match(Msg, <<"$beamtalk_class">>)),
    %% format_reason_concise/1 BtError branch: the reason field also uses the BT error message
    Reason = maps:get(<<"reason">>, Decoded),
    ?assertNotEqual(nomatch, binary:match(Reason, <<"Service has no">>)),
    ?assertEqual(nomatch, binary:match(Reason, <<"$beamtalk_class">>)).

%% Exercises format_extra_value/2 non-list stacktrace BtError branch: when the
%% stacktrace metadata value is not a list but contains an embedded beamtalk
%% error, the BT error message is extracted and used in the output.
format_non_list_stacktrace_with_bt_error_test() ->
    BtError = beamtalk_error:new(does_not_understand, 'MyClass', 'myMethod'),
    WrappedError = #{'$beamtalk_class' => 'NoSuchMethodError', error => BtError},
    Event = #{
        level => error,
        msg => {string, "error occurred"},
        meta => #{
            time => erlang:system_time(microsecond),
            stacktrace => WrappedError
        }
    },
    Decoded = decode_event(Event),
    [#{<<"display">> := StackBin}] = maps:get(<<"stacktrace">>, Decoded),
    ?assertNotEqual(nomatch, binary:match(StackBin, <<"MyClass has no">>)),
    %% The BtError branch in format_extra_value/2 appends "\n  raw: <term>" after
    %% the error message. Asserting the "raw:" marker proves this branch was taken
    %% rather than the undefined-branch ~tp fallback (which does not append it).
    ?assertNotEqual(nomatch, binary:match(StackBin, <<"raw:">>)).

%% Exercises the inner catch in format_msg_fallback/1: when the outer formatter
%% path crashes (here via a binary domain element) and the log msg is a
%% {Format, Args} pair whose io_lib:format call also fails (mismatched arity),
%% the inner catch renders the {Format, Args} pair as a raw term.
format_msg_fallback_inner_catch_test() ->
    %% A binary in the domain list crashes atom_to_list inside format_domain,
    %% triggering the outer catch in format/2 which calls format_msg_fallback/1.
    %% The msg has 2 format directives but only 1 arg, so io_lib:format raises
    %% inside format_msg_fallback, exercising the inner catch.
    Event = #{
        level => info,
        msg => {"~p ~p", [only_one_arg]},
        meta => #{
            time => erlang:system_time(microsecond),
            domain => [<<"not-an-atom">>]
        }
    },
    %% The outer catch adds the field `formatter_error`; the inner catch in
    %% format_msg_fallback formats {Format,Args} as a term, only_one_arg among it.
    #{<<"formatter_error">> := _, <<"msg">> := Msg} = decode_event(Event),
    ?assertNotEqual(nomatch, binary:match(Msg, <<"only_one_arg">>)).

%% Exercises key_to_binary/1 fallback clause: when an extra metadata key is
%% neither an atom nor a binary (e.g., a tuple), it is formatted via ~tp and
%% used as the JSON key.
format_extra_meta_non_atom_key_test() ->
    Event = #{
        level => info,
        msg => {string, "test"},
        meta => #{
            time => erlang:system_time(microsecond),
            {custom, meta_key} => <<"meta_value">>
        }
    },
    Decoded = decode_event(Event),
    %% Tuple key {custom,meta_key} becomes the string "{custom,meta_key}" in JSON
    ?assertEqual(<<"meta_value">>, maps:get(<<"{custom,meta_key}">>, Decoded)).

%%====================================================================
%% Helpers
%%====================================================================

decode_event(Event) ->
    Result = beamtalk_json_formatter:format(Event, #{}),
    Bin = iolist_to_binary(Result),
    JsonBin = binary:part(Bin, 0, byte_size(Bin) - 1),
    json:decode(JsonBin).
