%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_file_cursor_tests).

%%% **DDD Context:** Object System Context

-moduledoc """
Tests for `File lines:` and `FileHandle lines` on a regular file, which read in
chunks through `beamtalk_file_cursor` (BT-6631): chunk boundaries, and a handle
position that follows the lines answered and not the chunks read.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

%% Bytes in the first read at a position (`?FIRST_READ`), and in later ones.
-define(FIRST_READ, 65536).

with_file(Contents, Fun) ->
    Name = "bt_file_cursor_" ++ os:getpid() ++ "_" ++ beamtalk_test_unique:id(),
    Path = filename:join(beamtalk_test_fs:base_dir(), Name),
    ok = file:write_file(Path, Contents),
    try
        Fun(list_to_binary(Path))
    after
        file:delete(Path)
    end.

with_handle(Contents, Mode, Fun) ->
    with_file(Contents, fun(Path) ->
        #{'isOk' := true, 'okValue' := Value} = beamtalk_file:open(Path, Mode, Fun),
        Value
    end).

stream(Path) ->
    #{'isOk' := true, 'okValue' := Stream} = beamtalk_file:lines(Path),
    Stream.

lines(Contents) ->
    with_file(Contents, fun(Path) -> texts(beamtalk_stream:asList(stream(Path))) end).

texts(Lines) ->
    [Text || {beamtalk_string, Text} <- Lines].

take(Handle, N) ->
    texts(beamtalk_stream:take(beamtalk_file:handleLines(Handle), N)).

ok_value(#{'isOk' := true, 'okValue' := Value}) -> Value.

%%% ============================================================================
%%% Chunk boundaries
%%% ============================================================================

line_across_two_chunks_test() ->
    First = binary:copy(<<"x">>, ?FIRST_READ - 3),
    ?assertEqual([First, <<"across">>, <<"end">>], lines([First, "\nacross\nend\n"])).

character_across_two_chunks_test() ->
    %% The two bytes of `é` are the last of one chunk and the first of the next,
    %% at the first boundary and at the one after a full chunk.
    First = binary:copy(<<"x">>, ?FIRST_READ - 1),
    Second = binary:copy(<<"y">>, beamtalk_line_splitter:chunk_size() - 3),
    ?assertEqual(
        [<<First/binary, "é"/utf8>>, <<Second/binary, "é"/utf8>>],
        lines([First, <<"é\n"/utf8>>, Second, <<"é\n"/utf8>>])
    ).

crlf_across_two_chunks_test() ->
    First = binary:copy(<<"x">>, ?FIRST_READ - 1),
    ?assertEqual([First, <<"b">>], lines([First, "\r\nb\r\n"])).

line_longer_than_a_chunk_without_a_newline_test() ->
    Long = binary:copy(<<"x">>, beamtalk_line_splitter:chunk_size() + ?FIRST_READ),
    ?assertEqual([Long], lines(Long)).

empty_file_test() ->
    ?assertEqual([], lines(<<>>)).

invalid_utf8_line_raises_and_the_next_line_follows_test() ->
    with_handle(<<"ok\nbad", 255, "\nnext\n">>, read, fun(Handle) ->
        ?assertEqual([<<"ok">>], take(Handle, 1)),
        ?assertBtError(parse_error, 'File', 'lines:', take(Handle, 1)),
        ?assertEqual([<<"next">>], take(Handle, 2))
    end).

%%% ============================================================================
%%% Requests, processes, closing
%%% ============================================================================

regular_file_is_not_read_line_by_line_test() ->
    with_file(binary:copy(<<"line\n">>, 1000), fun(Path) ->
        {ok, Fd} = file:open(Path, [read, binary]),
        Test = self(),
        Counter = spawn_link(fun() -> forward(Test, Fd, 0) end),
        Handle = beamtalk_file_handle:new(Counter, read, Path),
        ?assertEqual(1000, length(take(Handle, 2000))),
        Counter ! {count, Test},
        Requests =
            receive
                {requests, N} -> N
            end,
        ok = file:close(Fd),
        ?assert(Requests < 20)
    end).

%% Pass every request on to `Fd`, which answers the requester itself.
forward(Test, Fd, N) ->
    receive
        {count, Test} ->
            Test ! {requests, N};
        Request ->
            Fd ! Request,
            forward(Test, Fd, N + 1)
    end.

stream_consumed_from_another_process_test() ->
    Contents = binary:copy(<<"0123456789\n">>, 10000),
    with_file(Contents, fun(Path) ->
        Stream = stream(Path),
        Test = self(),
        {Pid, Ref} = spawn_monitor(fun() ->
            Test ! {self(), length(beamtalk_stream:asList(Stream))}
        end),
        receive
            {Pid, Count} -> ?assertEqual(10000, Count);
            {'DOWN', Ref, process, Pid, Reason} -> error({consumer_died, Reason})
        end
    end).

stopping_early_closes_the_file_test() ->
    with_file(<<"a\nb\nc\n">>, fun(Path) ->
        lists:foreach(
            fun(Stop) ->
                {monitored_by, Before} = process_info(self(), monitored_by),
                Stream = stream(Path),
                {monitored_by, After} = process_info(self(), monitored_by),
                [Fd] = After -- Before,
                Ref = erlang:monitor(process, Fd),
                Stop(Stream),
                receive
                    {'DOWN', Ref, process, Fd, _} -> ok
                after 2000 -> error(file_still_open)
                end
            end,
            [
                fun(Stream) -> beamtalk_stream:take(Stream, 1) end,
                fun(Stream) ->
                    ?assertError(stop, beamtalk_stream:do(Stream, fun(_) -> error(stop) end))
                end
            ]
        )
    end).

%%% ============================================================================
%%% The handle's position follows the lines answered
%%% ============================================================================

every_read_goes_on_after_the_last_line_answered_test() ->
    with_handle(<<"a\nbb\nccc\ndddd\nrest">>, read, fun(Handle) ->
        ?assertEqual([<<"a">>], take(Handle, 1)),
        ?assertEqual(2, ok_value(beamtalk_file_handle:position(Handle))),
        ?assertEqual([<<"bb">>], take(Handle, 1)),
        ?assertEqual(<<"cc">>, ok_value(beamtalk_file_handle:read(Handle, 2))),
        ?assertEqual([<<"c">>, <<"dddd">>], take(Handle, 2)),
        ?assertEqual(<<"rest">>, ok_value(beamtalk_file_handle:readAll(Handle)))
    end).

one_stream_taken_from_twice_goes_on_test() ->
    with_handle(<<"a\nb\nc\n">>, read, fun(Handle) ->
        Stream = beamtalk_file:handleLines(Handle),
        ?assertEqual([<<"a">>], texts(beamtalk_stream:take(Stream, 1))),
        ?assertEqual([<<"b">>, <<"c">>], texts(beamtalk_stream:asList(Stream)))
    end).

position_and_reads_inside_the_loop_test() ->
    with_handle(<<"3\nabc5\nhello">>, read, fun(Handle) ->
        Self = self(),
        beamtalk_stream:do(beamtalk_file:handleLines(Handle), fun({beamtalk_string, Size}) ->
            At = ok_value(beamtalk_file_handle:position(Handle)),
            Body = ok_value(beamtalk_file_handle:read(Handle, binary_to_integer(Size))),
            Self ! {record, At, Body}
        end),
        ?assertEqual([{record, 2, <<"abc">>}, {record, 7, <<"hello">>}], records())
    end).

records() ->
    receive
        {record, _, _} = Record -> [Record | records()]
    after 0 -> []
    end.

seek_moves_a_running_stream_test() ->
    with_handle(<<"a\nb\nc\n">>, read, fun(Handle) ->
        ?assertEqual([<<"a">>, <<"b">>], take(Handle, 2)),
        ?assertEqual(0, ok_value(beamtalk_file_handle:seek(Handle, 0))),
        ?assertEqual([<<"a">>], take(Handle, 1))
    end).

refused_seek_leaves_the_position_test() ->
    with_handle(<<"a\nb\nc\n">>, read, fun(Handle) ->
        ?assertEqual([<<"a">>], take(Handle, 1)),
        ?assertMatch(#{'isOk' := false}, beamtalk_file_handle:seek(Handle, 1 bsl 64)),
        ?assertEqual(2, ok_value(beamtalk_file_handle:position(Handle))),
        ?assertEqual([<<"b">>, <<"c">>], take(Handle, 2))
    end).

write_lands_after_the_last_line_answered_test() ->
    with_handle(<<"a\nb\nc\n">>, readWrite, fun(Handle) ->
        ?assertEqual([<<"a">>], take(Handle, 1)),
        _ = ok_value(beamtalk_file_handle:write(Handle, <<"X">>)),
        ?assertEqual(3, ok_value(beamtalk_file_handle:position(Handle))),
        _ = ok_value(beamtalk_file_handle:seek(Handle, 0)),
        ?assertEqual(<<"a\nX\nc\n">>, ok_value(beamtalk_file_handle:readAll(Handle)))
    end).

closing_the_handle_ends_a_running_stream_test() ->
    with_handle(<<"a\nb\nc\n">>, read, fun(Handle) ->
        Seen = beamtalk_stream:inject(beamtalk_file:handleLines(Handle), [], fun(Acc, Line) ->
            beamtalk_file_handle:close(Handle),
            [Line | Acc]
        end),
        ?assertEqual([<<"a">>], texts(Seen))
    end).

handle_from_before_a_code_upgrade_still_answers_lines_test() ->
    with_handle(<<"a\nb\nc\n">>, read, fun(Handle0) ->
        Handle = maps:remove(cursor, Handle0),
        ?assertEqual([<<"a">>], take(Handle, 1)),
        ?assertEqual(2, ok_value(beamtalk_file_handle:position(Handle))),
        ?assertEqual([<<"b">>, <<"c">>], take(Handle, 5))
    end).
