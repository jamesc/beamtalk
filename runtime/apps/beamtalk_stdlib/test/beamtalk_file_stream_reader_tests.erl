%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_file_stream_reader_tests).

-moduledoc """
Tests for `beamtalk_file_stream_reader` and the `File` reads that use it
(BT-6643): a FIFO read through `File open:do:` or `File lines:` answers each
line as it arrives, not all of them when the writer closes.

Each test writes to a FIFO from a writer process that waits for the reader to
acknowledge a line before it writes the next. A reader that waits for end of
input never acknowledges, so the writer gives up, writes the rest and closes;
the test then fails on `acked = false` instead of hanging.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("kernel/include/file.hrl").

%%% ============================================================================
%%% Fixtures
%%% ============================================================================

fifo_path(Name) ->
    filename:join(beamtalk_test_fs:base_dir(), "bt_fifo_" ++ os:getpid() ++ "_" ++ Name).

-doc """
Run `Fun(Fifo)` against a fresh FIFO, or skip where there is none (Windows, or
no `mkfifo`).
""".
with_fifo(Name, Fun) ->
    case os:type() of
        {unix, _} ->
            with_fifo_unix(Name, Fun);
        _ ->
            ok
    end.

-doc """
`with_fifo/2` for the `File` entry points, which stream only on Linux (see
`beamtalk_file_stream_reader:wants_stream_reader/1`).
""".
with_linux_fifo(Name, Fun) ->
    case os:type() of
        {unix, linux} -> with_fifo_unix(Name, Fun);
        _ -> ok
    end.

with_fifo_unix(Name, Fun) ->
    Fifo = fifo_path(Name),
    _ = file:delete(Fifo),
    _ = os:cmd("mkfifo " ++ Fifo),
    try
        %% Not `filelib:is_file/1`: it answers false for a FIFO.
        case file:read_file_info(Fifo) of
            {ok, #file_info{type = other}} -> Fun(Fifo);
            _ -> ok
        end
    after
        file:delete(Fifo)
    end.

-doc """
Start a writer that writes `First`, waits for `ack` (up to 2 s), then writes
`Rest` and closes. It reports `{writer_done, Acked}` to the test process.
""".
start_writer(Fifo, First, Rest) ->
    Test = self(),
    spawn(fun() ->
        %% Opening a FIFO for writing blocks until the reader opens it.
        {ok, W} = file:open(Fifo, [write, raw, binary]),
        ok = file:write(W, First),
        Acked =
            receive
                ack -> true
            after 2000 -> false
            end,
        %% The reader may already have closed (the owner-exit test).
        _ = file:write(W, Rest),
        _ = file:close(W),
        Test ! {writer_done, Acked}
    end).

writer_result() ->
    receive
        {writer_done, Acked} -> Acked
        %% Longer than the writer's own 2 s wait, shorter than EUnit's 5 s limit.
    after 3000 -> writer_never_finished
    end.

line_strings(Lines) ->
    [{beamtalk_string, L} || L <- Lines].

%%% ============================================================================
%%% File-level behaviour
%%% ============================================================================

open_do_answers_fifo_lines_as_they_arrive_test() ->
    with_linux_fifo("open_do", fun(Fifo) ->
        Writer = start_writer(Fifo, <<"a\n">>, <<"b\nc">>),
        Result = beamtalk_file:'open:do:'(list_to_binary(Fifo), fun(Handle) ->
            Stream = beamtalk_file:handleLines(Handle),
            beamtalk_stream:do(Stream, fun(Line) ->
                Writer ! ack,
                self() ! {line, Line}
            end),
            collect_lines([])
        end),
        ?assertEqual(true, writer_result()),
        ?assertMatch(#{'isOk' := true}, Result),
        ?assertEqual(line_strings([<<"a">>, <<"b">>, <<"c">>]), maps:get('okValue', Result))
    end).

lines_answers_fifo_lines_as_they_arrive_test() ->
    with_linux_fifo("lines", fun(Fifo) ->
        Writer = start_writer(Fifo, <<"first\n">>, <<"second\n">>),
        #{'isOk' := true, 'okValue' := Stream} = beamtalk_file:lines(list_to_binary(Fifo)),
        beamtalk_stream:do(Stream, fun(Line) ->
            Writer ! ack,
            self() ! {line, Line}
        end),
        ?assertEqual(true, writer_result()),
        ?assertEqual(line_strings([<<"first">>, <<"second">>]), collect_lines([]))
    end).

collect_lines(Acc) ->
    receive
        {line, Line} -> collect_lines([Line | Acc])
    after 0 -> lists:reverse(Acc)
    end.

open_do_still_reads_a_regular_file_through_file_open_test() ->
    Path = fifo_path("regular.txt"),
    ok = file:write_file(Path, <<"x\ny\n">>),
    try
        ?assertNot(beamtalk_file_stream_reader:wants_stream_reader(Path)),
        Result = beamtalk_file:'open:do:'(list_to_binary(Path), fun(Handle) ->
            beamtalk_stream:'asList'(beamtalk_file:handleLines(Handle))
        end),
        ?assertMatch(#{'isOk' := true}, Result)
    after
        file:delete(Path)
    end.

%%% ============================================================================
%%% Reader process
%%% ============================================================================

read_count_waits_for_the_count_or_end_of_file_test() ->
    %% `FileHandle>>read:` answers fewer bytes than asked only at end of file.
    with_fifo("get_chars", fun(Fifo) ->
        Writer = start_writer(Fifo, <<"ab">>, <<"cdef">>),
        {ok, Fd} = beamtalk_file_stream_reader:open(Fifo),
        ?assertEqual({ok, <<"ab">>}, file:read(Fd, 2)),
        Writer ! ack,
        ?assertEqual({ok, <<"cde">>}, file:read(Fd, 3)),
        ?assertEqual({ok, <<"f">>}, file:read(Fd, 3)),
        ?assertEqual(eof, file:read(Fd, 3)),
        ?assertEqual(eof, file:read_line(Fd)),
        ?assertEqual(true, writer_result()),
        ?assertEqual(ok, file:close(Fd))
    end).

unsupported_operations_answer_errors_test() ->
    with_fifo("unsupported", fun(Fifo) ->
        Writer = start_writer(Fifo, <<"z\n">>, <<>>),
        {ok, Fd} = beamtalk_file_stream_reader:open(Fifo),
        ?assertEqual({error, espipe}, file:position(Fd, cur)),
        ?assertEqual({error, ebadf}, file:write(Fd, <<"no">>)),
        ?assertEqual({ok, <<"z\n">>}, file:read_line(Fd)),
        Writer ! ack,
        ?assertEqual(true, writer_result()),
        %% The reader answers `close` before it exits, so wait for its exit.
        ReaderMon = erlang:monitor(process, Fd),
        ?assertEqual(ok, file:close(Fd)),
        receive
            {'DOWN', ReaderMon, process, Fd, Reason} -> ?assertEqual(normal, Reason)
        after 2000 -> error(reader_outlived_close)
        end
    end).

reader_closes_when_its_owner_exits_test() ->
    with_fifo("owner_exit", fun(Fifo) ->
        Writer = start_writer(Fifo, <<"q\n">>, <<>>),
        Test = self(),
        {Owner, OwnerMon} = spawn_monitor(fun() ->
            {ok, Fd} = beamtalk_file_stream_reader:open(Fifo),
            %% Read the writer's first line before exiting, so the writer
            %% has written it before the reader closes.
            {ok, <<"q\n">>} = file:read_line(Fd),
            Test ! {reader, Fd},
            %% The reader closes as soon as this process exits, so stay alive
            %% until the test monitors it: a later monitor answers `noproc`.
            receive
                reader_monitored -> ok
            after 2000 -> error(reader_never_monitored)
            end
        end),
        Reader =
            receive
                {reader, Fd} -> Fd
            after 2000 -> error(no_reader)
            end,
        ReaderMon = erlang:monitor(process, Reader),
        Owner ! reader_monitored,
        receive
            {'DOWN', OwnerMon, process, Owner, OwnerReason} -> ?assertEqual(normal, OwnerReason)
        end,
        receive
            {'DOWN', ReaderMon, process, Reader, Reason} -> ?assertEqual(normal, Reason)
        after 2000 -> error(reader_outlived_owner)
        end,
        Writer ! ack,
        writer_result()
    end).

seekable_devices_keep_file_open_test() ->
    %% `/dev/null` is a character device but not a terminal, so it keeps
    %% `position` and `seek:` through `file:open/2`.
    case os:type() of
        {unix, _} -> ?assertNot(beamtalk_file_stream_reader:wants_stream_reader("/dev/null"));
        _ -> ok
    end.

terminal_majors_test() ->
    %% `st_rdev` of /dev/pts/0 (136:0), /dev/tty (5:0), /dev/ttyS0 (4:64),
    %% /dev/null (1:3), /dev/sda (8:0); and a major above 255 (encoded high).
    Rdev = fun(Major, Minor) ->
        ((Major band 16#fff) bsl 8) bor ((Major band (bnot 16#fff)) bsl 32) bor
            (Minor band 16#ff) bor ((Minor band (bnot 16#ff)) bsl 12)
    end,
    ?assert(beamtalk_file_stream_reader:terminal_device(Rdev(136, 0))),
    ?assert(beamtalk_file_stream_reader:terminal_device(Rdev(143, 1000))),
    ?assert(beamtalk_file_stream_reader:terminal_device(Rdev(5, 0))),
    ?assert(beamtalk_file_stream_reader:terminal_device(Rdev(4, 64))),
    ?assertNot(beamtalk_file_stream_reader:terminal_device(Rdev(1, 3))),
    ?assertNot(beamtalk_file_stream_reader:terminal_device(Rdev(8, 0))),
    ?assertNot(beamtalk_file_stream_reader:terminal_device(Rdev(4096 + 136, 0))).

open_of_a_missing_path_answers_the_posix_reason_test() ->
    ?assertEqual(
        {error, enoent}, beamtalk_file_stream_reader:open(fifo_path("no_such_fifo"))
    ).
