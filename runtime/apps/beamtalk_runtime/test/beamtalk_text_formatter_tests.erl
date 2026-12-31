%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_text_formatter_tests).

-moduledoc "EUnit tests for `beamtalk_text_formatter` (BT-7500).".

-include_lib("eunit/include/eunit.hrl").

-define(ONE_LINE, #{template => ["[", level, "] ", key, " ", msg, "\n"], single_line => true}).
-define(MANY_LINES, #{template => ["[", level, "] ", msg, "\n"], single_line => false}).

control_characters_are_escaped_test() ->
    ?assertEqual(
        <<"[info]  a\\rb\\e[31mc\\x{0}\\x{7F}\\x{9B}d\te\n"/utf8>>,
        format(<<"a\rb\e[31mc", 0, 16#7F, 16#9B/utf8, "d\te">>, #{}, ?ONE_LINE)
    ).

metadata_is_escaped_too_test() ->
    ?assertEqual(<<"[info] x\\ry m\n">>, format(<<"m">>, #{key => "x\ry"}, ?ONE_LINE)).

other_text_is_as_it_was_test() ->
    Text = <<"Größe → 5 €, \\r, 👍 עברית"/utf8>>,
    ?assertEqual(<<"[info]  ", Text/binary, "\n">>, format(Text, #{}, ?ONE_LINE)).

a_single_line_stays_one_test() ->
    ?assertEqual(
        <<"[info]  a, [error] b\n">>, format(<<"a\r\n[error] b">>, #{}, ?ONE_LINE)
    ).

%% As on stderr: no line of an event looks like the start of another.
further_lines_are_indented_test() ->
    ?assertEqual(
        <<"[info] a\n    [error] b\n    c\n">>, format(<<"a\n[error] b\r\nc">>, #{}, ?MANY_LINES)
    ).

%% The cases that `beamtalk-process` reads for what the CLI shows (BT-7501).
the_cli_escapes_the_same_test_() ->
    #{<<"cases">> := Cases} = beamtalk_test_corpus:load_json_fixture([
        "tests", "conformance", "control_characters_conformance.json"
    ]),
    [
        {
            binary_to_list(What),
            ?_assertEqual(Shown, beamtalk_text_formatter:escape(Text))
        }
     || #{<<"what">> := What, <<"text">> := Text, <<"shown">> := Shown} <- Cases
    ].

the_configuration_is_that_of_otp_test() ->
    ?assertEqual(ok, beamtalk_text_formatter:check_config(?MANY_LINES)),
    ?assertMatch({error, _}, beamtalk_text_formatter:check_config(#{no_such_option => true})).

format(Text, Meta, Config) ->
    Event = #{level => info, msg => {"~ts", [Text]}, meta => Meta#{time => 0}},
    unicode:characters_to_binary(beamtalk_text_formatter:format(Event, Config)).
