%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_null_stdin_tests).

-moduledoc """
EUnit tests for `beamtalk_null_stdin` (BT-7004).

`end_input/0` runs in a node of its own whose stdin is a pipe that stays open
and silent, so a read that reached stdin would wait for ever.
""".

-include_lib("eunit/include/eunit.hrl").

is_null_test_() ->
    Windows = {win32, nt},
    [
        {"the null device", ?_assert(beamtalk_null_stdin:is_null(Windows, "1", true))},
        {"no handle", ?_assert(beamtalk_null_stdin:is_null(Windows, "1", ebadf))},
        {"a pipe or a file", ?_assertNot(beamtalk_null_stdin:is_null(Windows, "1", false))},
        {"a console", ?_assertNot(beamtalk_null_stdin:is_null(Windows, false, true))},
        {"Unix", ?_assertNot(beamtalk_null_stdin:is_null({unix, linux}, "1", true))}
    ].

reads_end_and_output_goes_on_test() ->
    Eval =
        "beamtalk_null_stdin:end_input(), "
        %% The runtime and a launcher both call it.
        "beamtalk_null_stdin:end_input(), "
        "io:format(\"~p ~p ~p after\", "
        "[io:get_line(\"\"), io:get_chars(\"\", 10), io:get_line(\"\")]), halt(3).",
    Port = open_port(
        {spawn_executable, os:find_executable("erl")},
        [
            {args, [
                "-noshell",
                "-pa",
                filename:join(code:lib_dir(beamtalk_runtime), "ebin"),
                "-eval",
                Eval
            ]},
            exit_status,
            binary
        ]
    ),
    ?assertEqual({3, <<"eof eof eof after">>}, collect(Port, <<>>)).

collect(Port, Output) ->
    receive
        {Port, {data, Data}} -> collect(Port, <<Output/binary, Data/binary>>);
        {Port, {exit_status, Status}} -> {Status, Output}
    end.
