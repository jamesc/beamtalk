%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_list_shape_tests).

-moduledoc "Printing never raises on an improper list (BT-6740).".

-include_lib("eunit/include/eunit.hrl").

%% The `signal:reason:` line of an error report.
reason_line(Reason) ->
    Error = beamtalk_error:with_details(
        beamtalk_error:new(user_error, 'Object'), #{signal_reason => Reason}
    ),
    Report = iolist_to_binary(beamtalk_error:format(Error)),
    [_, Line] = binary:split(Report, <<"\nReason: ">>),
    Line.

is_proper_test() ->
    ?assert(beamtalk_list_shape:is_proper([])),
    ?assert(beamtalk_list_shape:is_proper([1, 2])),
    ?assertNot(beamtalk_list_shape:is_proper([1 | 2])),
    ?assertNot(beamtalk_list_shape:is_proper(nil)).

split_test() ->
    ?assertEqual({[1, 2], []}, beamtalk_list_shape:split([1, 2], 2)),
    ?assertEqual({[1, 2], 3}, beamtalk_list_shape:split([1, 2 | 3], 2)),
    ?assertEqual({[1], [2 | 3]}, beamtalk_list_shape:split([1, 2 | 3], 1)).

print_string_test() ->
    ?assertEqual(<<"#()">>, beamtalk_primitive:print_string([])),
    ?assertEqual(<<"#(1, 2)">>, beamtalk_primitive:print_string([1, 2])),
    ?assertEqual(<<"#(1 | 2)">>, beamtalk_primitive:print_string([1 | 2])),
    ?assertEqual(<<"#(0, 1 | 2)">>, beamtalk_primitive:print_string([0, 1 | 2])),
    ?assertEqual(
        <<"{#{#k => #(1 | 2)}}">>,
        beamtalk_primitive:print_string({#{k => [1 | 2]}})
    ).

display_string_test() ->
    ?assertEqual(<<"#(1 | 2)">>, beamtalk_primitive:display_string([1 | 2])),
    ?assertEqual(<<"{#(a | b)}">>, beamtalk_primitive:display_string({[a | b]})).

error_reason_test() ->
    ?assertEqual(<<"#(1 | 2)">>, reason_line([1 | 2])),
    ?assertEqual(<<"{#(#foo | #bar)}">>, reason_line({[foo | bar]})).

%% An over-long improper list is cut with `...`, like a proper one.
error_reason_long_improper_list_test() ->
    Printed = reason_line(lists:seq(1, 100) ++ tail),
    ?assertNotEqual(nomatch, binary:match(Printed, <<"50, ...)">>)).

inspector_summary_test() ->
    Cursor = beamtalk_inspector:on([1 | 2]),
    {beamtalk_string, Printed} = beamtalk_inspector:printString(Cursor, 1),
    ?assertNotEqual(nomatch, binary:match(Printed, <<"#(1 | 2)">>)).
