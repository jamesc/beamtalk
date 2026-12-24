%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_console_tests).

%%% **DDD Context:** Object System Context

-moduledoc """
EUnit tests for beamtalk_console module.

Covers all read-side paths, pure internal helpers, and the write-side
error/exit catch — all areas missing coverage in the 28.9%-covered
source module (CI run 28260389429).

## Strategy

Read-side tests (`readLine`, `readLine:`, `readLine/1` FFI shim) use a
**mock group_leader** — a process that replies to `{io_request, ...}` with
a controlled response. `standard_io` resolves to the calling process's
group_leader, so swapping it intercepts all `io:get_line` and
`io:put_chars` calls directed at `standard_io`.

The mock is installed for the duration of each test and restored
atomically in an `after` block so a crashing test never leaks a stale
group_leader.

Pure internal helpers (`closed_device/1`, `to_binary/1`, `strip_eol/1`)
are exported under `-ifdef(TEST)` in the source module and tested
directly.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

%%% ============================================================================
%%% Mock group_leader helpers
%%% ============================================================================

%% Spawn a mock io server that replies to every io_request with Response.
mock_gl(Response) ->
    spawn(fun() -> mock_gl_loop(Response) end).

%% Reads (`get_line`) answer Response. `getopts` / `setopts` and prompt writes
%% (`put_chars`) succeed, as a real device does; every request is reported to
%% the test process as `{mock_gl, Req}` so tests can assert on it.
mock_gl_loop(Response) ->
    Owner = persistent_term:get({?MODULE, owner}, undefined),
    receive
        {io_request, From, ReplyAs, Req} ->
            Reply =
                case Req of
                    getopts -> [{encoding, unicode}];
                    {setopts, _} -> ok;
                    {put_chars, _, _} -> ok;
                    {put_chars, _, _, _, _} -> ok;
                    _ -> Response
                end,
            Owner =/= undefined andalso (Owner ! {mock_gl, Req}),
            From ! {io_reply, ReplyAs, Reply},
            mock_gl_loop(Response)
    end.

%% Run Fun with a mock group_leader that replies with Response to all io requests.
with_mock_gl(Response, Fun) ->
    OldGL = group_leader(),
    ok = beamtalk_test_boot:lock_table(),
    persistent_term:put({?MODULE, owner}, self()),
    MockGL = mock_gl(Response),
    group_leader(MockGL, self()),
    try
        Fun()
    after
        group_leader(OldGL, self()),
        persistent_term:erase({?MODULE, owner}),
        exit(MockGL, kill),
        %% It reports before it replies, so nothing can arrive after this.
        drain_mock_requests()
    end.

%% Run Fun with a group_leader that exits without replying to any io request.
%% Simulates a dead or disconnected io server (broken pipe / detached node).
with_dying_gl(Fun) ->
    OldGL = group_leader(),
    DyingGL = spawn(fun() ->
        receive
            {io_request, _, _, _} -> exit(terminated)
        end
    end),
    group_leader(DyingGL, self()),
    try
        Fun()
    after
        group_leader(OldGL, self())
    end.

%%% ============================================================================
%%% flush/0
%%% ============================================================================

flush_returns_nil_test() ->
    ?assertEqual(nil, beamtalk_console:flush()).

%%% ============================================================================
%%% readLine/0 — all read/2 return paths
%%% ============================================================================

read_line_eof_returns_nil_test() ->
    with_mock_gl(eof, fun() ->
        ?assertEqual(nil, beamtalk_console:readLine())
    end).

read_line_error_terminated_returns_nil_test() ->
    with_mock_gl({error, terminated}, fun() ->
        ?assertEqual(nil, beamtalk_console:readLine())
    end).

read_line_error_ebadf_returns_nil_test() ->
    with_mock_gl({error, ebadf}, fun() ->
        ?assertEqual(nil, beamtalk_console:readLine())
    end).

read_line_error_epipe_returns_nil_test() ->
    with_mock_gl({error, epipe}, fun() ->
        ?assertEqual(nil, beamtalk_console:readLine())
    end).

read_line_genuine_error_raises_io_error_test() ->
    with_mock_gl({error, badarg}, fun() ->
        ?assertBtError(io_error, beamtalk_console:readLine())
    end).

read_line_answers_string_class_test() ->
    %% BT-6389: `Console readLine class` is String, not Binary.
    with_mock_gl(<<"hello\n">>, fun() ->
        ?assertEqual('String', beamtalk_primitive:class_of(beamtalk_console:readLine()))
    end).

read_line_prompt_answers_string_class_test() ->
    with_mock_gl(<<"hello\n">>, fun() ->
        ?assertEqual(
            'String', beamtalk_primitive:class_of(beamtalk_console:readLine(<<"? ">>))
        )
    end).

read_line_invalid_utf8_raises_io_error_test() ->
    with_mock_gl(<<255, 254, $\n>>, fun() ->
        ?assertBtError(io_error, beamtalk_console:readLine())
    end).

str(Bin) -> {beamtalk_string, Bin}.

read_line_binary_strips_lf_test() ->
    with_mock_gl(<<"hello\n">>, fun() ->
        ?assertEqual(str(<<"hello">>), beamtalk_console:readLine())
    end).

read_line_binary_strips_crlf_test() ->
    with_mock_gl(<<"hello\r\n">>, fun() ->
        ?assertEqual(str(<<"hello">>), beamtalk_console:readLine())
    end).

read_line_binary_no_newline_returns_as_is_test() ->
    with_mock_gl(<<"hello">>, fun() ->
        ?assertEqual(str(<<"hello">>), beamtalk_console:readLine())
    end).

read_line_list_data_converted_to_binary_test() ->
    %% io:get_line/2 can return a codepoint list on some io servers.
    with_mock_gl("world\n", fun() ->
        ?assertEqual(str(<<"world">>), beamtalk_console:readLine())
    end).

read_line_exit_from_io_server_returns_nil_test() ->
    %% A dead io server causes io:get_line to raise exit:_ — caught by read/2.
    with_dying_gl(fun() ->
        ?assertEqual(nil, beamtalk_console:readLine())
    end).

%%% ============================================================================
%%% readAll/0 — chunked read to end of input (BT-6630)
%%% ============================================================================

%% A mock io server whose reads answer Replies in order, then `eof` for ever.
%% Each read request is reported to the test process as `{mock_read, Req}`,
%% each option change as `{mock_setopts, Opts}`. `getopts` reports a list-mode
%% device, as `standard_io` is in a Beamtalk process.
mock_gl_seq(Owner, Opts0, Replies) ->
    receive
        {io_request, From, ReplyAs, Req} ->
            {Reply, Rest} =
                case Req of
                    getopts ->
                        {Opts0 ++ [{binary, false}, {encoding, unicode}], Replies};
                    {setopts, Opts} ->
                        Owner ! {mock_setopts, Opts},
                        {ok, Replies};
                    {put_chars, _, _} ->
                        Owner ! {mock_read, Req},
                        {ok, Replies};
                    _ ->
                        Owner ! {mock_read, Req},
                        case Replies of
                            [R | Rs] -> {R, Rs};
                            [] -> {eof, []}
                        end
                end,
            From ! {io_reply, ReplyAs, Reply},
            mock_gl_seq(Owner, Opts0, Rest)
    end.

with_mock_gl_seq(Replies, Fun) ->
    with_mock_gl_seq([], Replies, Fun).

%% `Opts` are further options the device reports.
with_mock_gl_seq(Opts, Replies, Fun) ->
    OldGL = group_leader(),
    Self = self(),
    MockGL = spawn(fun() -> mock_gl_seq(Self, Opts, Replies) end),
    group_leader(MockGL, self()),
    try
        Fun()
    after
        group_leader(OldGL, self()),
        %% White-box: EUnit may run the next test in this process, on another device.
        erase('$beamtalk_console_unread'),
        exit(MockGL, kill),
        %% What the test did not look at must not reach the next one, which may
        %% be another module's in the same process.
        drain_reads(),
        drain_setopts()
    end.

drain_reads() ->
    receive
        {mock_read, Req} -> [Req | drain_reads()]
    after 0 -> []
    end.

drain_setopts() ->
    receive
        {mock_setopts, Opts} -> [Opts | drain_setopts()]
    after 0 -> []
    end.

read_all_reads_in_binary_mode_and_restores_list_mode_test() ->
    with_mock_gl_seq([<<"abc">>], fun() ->
        ?assertEqual(str(<<"abc">>), beamtalk_console:readAll()),
        ?assertEqual([[{binary, true}], [{binary, false}]], drain_setopts())
    end).

read_all_restores_list_mode_after_a_raise_test() ->
    with_mock_gl_seq([<<"partial">>, {error, enotsup}], fun() ->
        ?assertBtError(io_error, beamtalk_console:readAll()),
        ?assertEqual([[{binary, true}], [{binary, false}]], drain_setopts())
    end).

read_all_at_eof_answers_empty_string_test() ->
    with_mock_gl_seq([], fun() ->
        ?assertEqual(str(<<>>), beamtalk_console:readAll())
    end).

read_all_joins_chunks_in_order_keeping_newlines_test() ->
    %% Binary and codepoint-list chunks (both io-server reply shapes) are joined
    %% in order; line endings are kept and a multibyte character survives.
    with_mock_gl_seq([<<"one\ntwo">>, "\nthr", <<"ee café\r\n"/utf8>>], fun() ->
        ?assertEqual(str(<<"one\ntwo\nthree café\r\n"/utf8>>), beamtalk_console:readAll())
    end).

read_all_answers_string_class_test() ->
    with_mock_gl_seq([<<"x">>], fun() ->
        ?assertEqual('String', beamtalk_primitive:class_of(beamtalk_console:readAll()))
    end).

read_all_reads_megabyte_chunks_through_get_chars_test() ->
    %% Large chunks through the standard io server (get_chars), with no prompt:
    %% not a per-line request, and never an fd takeover.
    with_mock_gl_seq([<<"a">>, <<"b">>], fun() ->
        ?assertEqual(str(<<"ab">>), beamtalk_console:readAll()),
        Reads = drain_reads(),
        ?assertEqual(3, length(Reads)),
        lists:foreach(
            fun(Req) -> ?assertMatch({get_chars, unicode, _Prompt, 1048576}, Req) end,
            Reads
        )
    end).

read_all_after_read_line_answers_the_rest_test() ->
    with_mock_gl_seq([<<"first\n">>, <<"second\nthird\n">>], fun() ->
        ?assertEqual(str(<<"first">>), beamtalk_console:readLine()),
        ?assertEqual(str(<<"second\nthird\n">>), beamtalk_console:readAll())
    end).

read_all_closed_stdin_answers_empty_string_test() ->
    lists:foreach(
        fun(Reason) ->
            with_mock_gl_seq([{error, Reason}], fun() ->
                ?assertEqual(str(<<>>), beamtalk_console:readAll())
            end)
        end,
        [terminated, ebadf, epipe]
    ).

read_all_closed_mid_read_answers_what_was_read_test() ->
    with_mock_gl_seq([<<"partial">>, {error, terminated}], fun() ->
        ?assertEqual(str(<<"partial">>), beamtalk_console:readAll())
    end).

read_all_genuine_error_raises_io_error_test() ->
    with_mock_gl_seq([<<"partial">>, {error, enotsup}], fun() ->
        ?assertBtError(io_error, beamtalk_console:readAll())
    end).

read_all_invalid_utf8_raises_io_error_test() ->
    with_mock_gl_seq([<<255, 254>>], fun() ->
        ?assertBtError(io_error, beamtalk_console:readAll())
    end).

read_all_exit_from_io_server_answers_empty_string_test() ->
    with_dying_gl(fun() ->
        ?assertEqual(str(<<>>), beamtalk_console:readAll())
    end).

%%% ============================================================================
%%% linesDo:/1 — chunked line reading, and the input it leaves (BT-6631)
%%% ============================================================================

%% The lines `linesDo:` runs its block with.
lines_do() ->
    Self = self(),
    ?assertEqual(nil, beamtalk_console:linesDo(fun(Line) -> Self ! {line, Line} end)),
    drain_lines().

%% `linesDo:` as it reads a stdin that is a regular file. The mock device has no
%% file, so the choice itself is covered end to end by the CLI tests.
chunks_do(Block) ->
    beamtalk_console:lines_do(fun beamtalk_console:read_chunk/0, Block).

drain_lines() ->
    receive
        {line, Line} -> [Line | drain_lines()]
    after 0 -> []
    end.

%% Leave `linesDo:` from inside its block, as `^` does, at the line `Last`.
stop_at(Last) ->
    ?assertThrow(
        stop, chunks_do(fun(Line) -> Line =:= str(Last) andalso throw(stop) end)
    ).

lines_do_splits_lines_across_chunks_test() ->
    %% Binary and codepoint-list chunks, CRLF cut in two, no final newline.
    with_mock_gl_seq([<<"one\ntw">>, "o\n\nthree\r", <<"\ncafé"/utf8>>], fun() ->
        ?assertEqual(
            [str(<<"one">>), str(<<"two">>), str(<<>>), str(<<"three">>), str(<<"café"/utf8>>)],
            lines_do()
        )
    end).

lines_do_empty_input_runs_no_block_test() ->
    with_mock_gl_seq([], fun() -> ?assertEqual([], lines_do()) end).

lines_do_closed_stdin_ends_test() ->
    lists:foreach(
        fun(Reason) ->
            with_mock_gl_seq([<<"a\nb">>, {error, Reason}], fun() ->
                ?assertEqual([str(<<"a">>), str(<<"b">>)], lines_do())
            end)
        end,
        [terminated, ebadf, epipe]
    ),
    with_dying_gl(fun() -> ?assertEqual([], lines_do()) end).

lines_do_reads_a_chunk_in_binary_mode_and_restores_before_the_block_test() ->
    with_mock_gl_seq([<<"a\nb\n">>], fun() ->
        ok = block_sees(fun drain_setopts/0, [
            [[{binary, true}], [{binary, false}]], []
        ]),
        ?assertMatch(
            [{get_chars, unicode, _, 1048576}, {get_chars, unicode, _, 1048576}], drain_reads()
        )
    end).

%% Run `linesDo:` and check what `Look()` answers during each block.
block_sees(Look, Expected) ->
    Self = self(),
    nil = chunks_do(fun(_) -> Self ! {line, Look()} end),
    ?assertEqual(Expected, drain_lines()),
    ok.

lines_do_reads_a_terminal_line_by_line_test() ->
    %% A chunk would keep the first line back until a megabyte was typed.
    with_mock_gl_seq([{stdin, true}], [<<"a\n">>, <<"b\n">>], fun() ->
        ?assertEqual([str(<<"a">>), str(<<"b">>)], lines_do()),
        ?assertMatch([{get_line, _, _}, {get_line, _, _}, {get_line, _, _}], drain_reads())
    end).

lines_do_genuine_error_raises_and_keeps_what_was_read_test() ->
    with_mock_gl_seq([<<"a\nb">>, {error, enotsup}, <<"c\n">>], fun() ->
        ?assertBtError(io_error, 'Console', 'linesDo:', lines_do()),
        ?assertEqual([str(<<"a">>)], drain_lines()),
        ?assertEqual(str(<<"bc">>), beamtalk_console:readLine())
    end).

lines_do_invalid_utf8_raises_and_the_next_line_follows_test() ->
    with_mock_gl_seq([<<255, "\nb\n">>], fun() ->
        ?assertBtError(io_error, 'Console', 'linesDo:', lines_do()),
        ?assertEqual([str(<<"b">>)], lines_do())
    end).

lines_do_non_block_raises_type_error_test() ->
    ?assertBtError(type_error, 'Console', 'linesDo:', beamtalk_console:linesDo(42)).

stopping_lines_do_early_leaves_the_rest_to_every_reader_test() ->
    with_mock_gl_seq([<<"a\nb\nc\nd\ne\nf">>, <<"g\nh">>], fun() ->
        stop_at(<<"a">>),
        ?assertEqual(str(<<"b">>), beamtalk_console:readLine()),
        ?assertEqual(str(<<"c">>), beamtalk_console:readLine(<<>>)),
        stop_at(<<"d">>),
        ?assertEqual(str(<<"e">>), beamtalk_console:readLine()),
        %% Joined with the device's next answer.
        ?assertEqual(str(<<"fg">>), beamtalk_console:readLine()),
        ?assertEqual(str(<<"h">>), beamtalk_console:readLine()),
        ?assertEqual(nil, beamtalk_console:readLine())
    end).

read_all_after_lines_do_stopped_early_answers_the_rest_test() ->
    with_mock_gl_seq([<<"a\nb\nc">>, <<"d\n">>], fun() ->
        stop_at(<<"a">>),
        ?assertEqual(str(<<"b\ncd\n">>), beamtalk_console:readAll()),
        ?assertEqual(str(<<>>), beamtalk_console:readAll())
    end).

failed_read_all_keeps_what_was_read_test() ->
    with_mock_gl_seq([<<"a\nb\nc">>, <<"d\n">>, {error, enotsup}], fun() ->
        stop_at(<<"a">>),
        ?assertBtError(io_error, 'Console', readAll, beamtalk_console:readAll()),
        ?assertEqual(str(<<"b">>), beamtalk_console:readLine()),
        ?assertEqual(str(<<"cd">>), beamtalk_console:readLine())
    end).

lines_do_block_may_read_the_next_line_itself_test() ->
    with_mock_gl_seq([<<"key\nvalue\nkey\nvalue\n">>], fun() ->
        Self = self(),
        nil = chunks_do(fun(Key) ->
            Self ! {line, {Key, beamtalk_console:readLine()}}
        end),
        Pair = {str(<<"key">>), str(<<"value">>)},
        ?assertEqual([Pair, Pair], drain_lines())
    end).

prompt_is_written_when_the_line_is_already_read_test() ->
    with_mock_gl_seq([<<"a\nb\n">>], fun() ->
        stop_at(<<"a">>),
        _ = drain_reads(),
        ?assertEqual(str(<<"b">>), beamtalk_console:readLine(<<"? ">>)),
        ?assertMatch([{put_chars, unicode, _}], drain_reads())
    end).

drain_mock_requests() ->
    receive
        {mock_gl, Req} -> [Req | drain_mock_requests()]
    after 0 -> []
    end.

%%% ============================================================================
%%% writeBytes/1 — the byte path
%%% ============================================================================

write_bytes_sends_latin1_put_chars_unchanged_test() ->
    %% All 256 byte values go to the device as one latin1 put_chars request
    %% with the device switched to latin1 around it.
    Bytes = list_to_binary(lists:seq(0, 255)),
    with_mock_gl(eof, fun() ->
        ?assertEqual(nil, beamtalk_console:writeBytes(Bytes)),
        Seen = drain_mock_requests(),
        ?assertEqual(
            [
                {setopts, [{encoding, latin1}]},
                {put_chars, latin1, Bytes},
                {setopts, [{encoding, unicode}]}
            ],
            [R || R <- Seen, element(1, R) =/= get_line, R =/= getopts]
        )
    end).

write_bytes_accepts_string_test() ->
    with_mock_gl(eof, fun() ->
        ?assertEqual(nil, beamtalk_console:writeBytes(str(<<"café"/utf8>>))),
        ?assert(lists:member({put_chars, latin1, <<"café"/utf8>>}, drain_mock_requests()))
    end).

write_bytes_caller_killed_mid_write_still_restores_encoding_test() ->
    %% A mock device that holds back its put_chars reply until released. The
    %% caller is killed while the write is pending; the helper must still
    %% restore the previous encoding once the device answers.
    ok = beamtalk_test_boot:lock_table(),
    Test = self(),
    Dev = spawn(fun() -> held_device(Test) end),
    Caller = spawn(fun() ->
        group_leader(Dev, self()),
        beamtalk_console:writeBytes(<<128, 255>>)
    end),
    try
        receive
            {held, {setopts, [{encoding, latin1}]}} -> ok
        after 5000 -> error(encoding_never_switched)
        end,
        receive
            {held, put_chars} -> ok
        after 5000 -> error(put_chars_never_arrived)
        end,
        exit(Caller, kill),
        Dev ! release,
        receive
            {held, {setopts, [{encoding, unicode}]}} -> ok
        after 5000 -> error(encoding_never_restored)
        end
    after
        exit(Dev, kill)
    end.

%% Answers getopts/setopts at once; reports put_chars and holds its reply.
held_device(Test) ->
    receive
        {io_request, From, ReplyAs, Req} ->
            Reply =
                case Req of
                    getopts ->
                        [{encoding, unicode}];
                    {setopts, _} ->
                        Test ! {held, Req},
                        ok;
                    {put_chars, latin1, _} ->
                        Test ! {held, put_chars},
                        receive
                            release -> ok
                        end
                end,
            From ! {io_reply, ReplyAs, Reply},
            held_device(Test)
    end.

write_bytes_concurrent_writes_take_turns_test() ->
    %% Two writers at once: each request pair is switch / write / restore, never
    %% interleaved.
    with_mock_gl(eof, fun() ->
        Self = self(),
        GL = group_leader(),
        [
            spawn(fun() ->
                group_leader(GL, self()),
                beamtalk_console:writeBytes(<<128>>),
                Self ! done
            end)
         || _ <- [1, 2]
        ],
        [
            receive
                done -> ok
            after 5000 -> error(writer_timeout)
            end
         || _ <- [1, 2]
        ],
        Seen = [R || R <- drain_mock_requests(), R =/= getopts, element(1, R) =/= get_line],
        Turn = [
            {setopts, [{encoding, latin1}]},
            {put_chars, latin1, <<128>>},
            {setopts, [{encoding, unicode}]}
        ],
        ?assertEqual(Turn ++ Turn, Seen)
    end).

write_bytes_writers_with_different_group_leaders_take_turns_test() ->
    %% Two forwarding group leaders (as application masters are) in front of one
    %% device: the encoding is shared, so the writes must still take turns.
    with_mock_gl(eof, fun() ->
        Self = self(),
        Device = group_leader(),
        Forward = fun Loop() ->
            receive
                Msg -> Device ! Msg
            end,
            Loop()
        end,
        Forwarders = [spawn(Forward), spawn(Forward)],
        [
            spawn(fun() ->
                group_leader(F, self()),
                beamtalk_console:writeBytes(<<128>>),
                Self ! done
            end)
         || F <- Forwarders
        ],
        [
            receive
                done -> ok
            after 5000 -> error(writer_timeout)
            end
         || _ <- Forwarders
        ],
        [exit(F, kill) || F <- Forwarders],
        Seen = [R || R <- drain_mock_requests(), R =/= getopts, element(1, R) =/= get_line],
        Turn = [
            {setopts, [{encoding, latin1}]},
            {put_chars, latin1, <<128>>},
            {setopts, [{encoding, unicode}]}
        ],
        ?assertEqual(Turn ++ Turn, Seen)
    end).

write_bytes_non_binary_raises_type_error_test() ->
    ?assertBtError(type_error, beamtalk_console:writeBytes(42)),
    ?assertBtError(type_error, beamtalk_console:writeBytes([1, 2])).

write_bytes_to_dying_device_returns_nil_test() ->
    ok = beamtalk_test_boot:lock_table(),
    with_dying_gl(fun() ->
        ?assertEqual(nil, beamtalk_console:writeBytes(<<128, 255>>))
    end).

%%% ============================================================================
%%% readLine:/1 — prompt is written before reading
%%% ============================================================================

read_line_with_prompt_eof_returns_nil_test() ->
    with_mock_gl(eof, fun() ->
        ?assertEqual(nil, beamtalk_console:readLine(<<"Enter: ">>))
    end).

read_line_with_prompt_returns_stripped_line_test() ->
    with_mock_gl(<<"answer\n">>, fun() ->
        ?assertEqual(str(<<"answer">>), beamtalk_console:readLine(<<"Prompt: ">>))
    end).

read_line_with_integer_prompt_renders_and_reads_test() ->
    with_mock_gl(<<"42\n">>, fun() ->
        ?assertEqual(str(<<"42">>), beamtalk_console:readLine(42))
    end).

%%% ============================================================================
%%% readLine/1 FFI shim
%%% ============================================================================

read_line_ffi_shim_returns_line_test() ->
    with_mock_gl(<<"input\n">>, fun() ->
        ?assertEqual(str(<<"input">>), beamtalk_console:readLine(<<"? ">>))
    end).

%%% ============================================================================
%%% write/3 exit path — via print: with a dying group_leader
%%% ============================================================================

print_to_dying_device_returns_nil_test() ->
    %% When the io server exits without replying, io:put_chars raises exit:_,
    %% caught by write/3's `exit:_Reason -> nil` clause.
    with_dying_gl(fun() ->
        ?assertEqual(nil, beamtalk_console:print(<<"hello">>))
    end).

%%% ============================================================================
%%% closed_device/1 — all four clauses (via test export)
%%% ============================================================================

closed_device_terminated_returns_true_test() ->
    ?assertEqual(true, beamtalk_console:closed_device(terminated)).

closed_device_ebadf_returns_true_test() ->
    ?assertEqual(true, beamtalk_console:closed_device(ebadf)).

closed_device_epipe_returns_true_test() ->
    ?assertEqual(true, beamtalk_console:closed_device(epipe)).

%% BT-7003: Windows names a refused write by its message text, in the system's language.
stderr_write_failure_on_windows_is_a_closed_device_test_() ->
    [
        ?_assert(
            beamtalk_console:closed_device(
                beamtalk_console:stderr_write_failure({win32, nt}, Message)
            )
        )
     || Message <- ['The pipe is being closed.\r\n', 'Die Pipe wird gerade geschlossen.\r\n']
    ].

stderr_write_failure_keeps_text_that_cannot_be_encoded_test_() ->
    [
        ?_assertEqual(put_chars, beamtalk_console:stderr_write_failure(OsType, put_chars))
     || OsType <- [{win32, nt}, {unix, linux}]
    ].

stderr_write_failure_on_unix_keeps_the_posix_reason_test_() ->
    [
        ?_assertEqual(Reason, beamtalk_console:stderr_write_failure({unix, linux}, Reason))
     || Reason <- [epipe, enospc]
    ].

%% BT-6935: Windows takes the null device for a terminal, but one without a width.
shows_output_test_() ->
    [
        ?_assertEqual(Expected, beamtalk_console:shows_output(OsType, IsTty, Columns))
     || {OsType, IsTty, Columns, Expected} <- [
            {{unix, linux}, true, 80, true},
            {{unix, linux}, true, nil, true},
            {{unix, linux}, false, 80, false},
            {{unix, linux}, ebadf, nil, false},
            {{win32, nt}, true, 80, true},
            {{win32, nt}, true, nil, false},
            {{win32, nt}, false, 80, false}
        ]
    ].

%% BT-6935: under a release's `rpc` stdin is the client's, so the client's node
%% knows whether it is the null device. This one says yes, a node without our
%% modules says nothing.
the_node_with_the_stdin_knows_the_null_device_test_() ->
    {setup,
        fun() ->
            _ = beamtalk_dist_test_helper:ensure_distribution(),
            {ok, Peer, Node} = beamtalk_dist_test_helper:start_peer("bt6935"),
            {Peer, Node}
        end,
        fun({Peer, _Node}) -> beamtalk_dist_test_helper:stop_peer(Peer) end, fun({_Peer, Node}) ->
            [
                ?_assertEqual(false, beamtalk_console:is_null_stdin(node())),
                ?_assertEqual(false, beamtalk_console:is_null_stdin(Node)),
                fun() ->
                    ok = replace_null_stdin(Node, [
                        {attribute, 1, export, [{is_null, 0}]},
                        {function, 1, is_null, 0, [{clause, 1, [], [], [{atom, 1, true}]}]}
                    ]),
                    ?assertEqual(true, beamtalk_console:is_null_stdin(Node))
                end,
                fun() ->
                    ok = replace_null_stdin(Node, []),
                    ?assertEqual(false, beamtalk_console:is_null_stdin(Node))
                end
            ]
        end}.

replace_null_stdin(Node, Forms) ->
    Module = beamtalk_null_stdin,
    {ok, Module, Beam} = compile:forms([{attribute, 1, module, Module} | Forms]),
    {module, Module} = erpc:call(Node, code, load_binary, [Module, "test", Beam]),
    ok.

%% BT-6935: a REPL captures output with a device that knows no terminal.
a_capturing_device_is_no_terminal_test() ->
    with_mock_gl({error, enotsup}, fun() ->
        ?assertEqual(false, beamtalk_console:isTerminal()),
        ?assertEqual(false, beamtalk_console:isInputTerminal())
    end).

closed_device_unknown_reason_returns_false_test() ->
    ?assertEqual(false, beamtalk_console:closed_device(badarg)).

closed_device_enotsup_returns_false_test() ->
    %% enotsup is explicitly documented as NOT on the closed-device allowlist.
    ?assertEqual(false, beamtalk_console:closed_device(enotsup)).

closed_device_arbitrary_atom_returns_false_test() ->
    ?assertEqual(false, beamtalk_console:closed_device(other_reason)).

%%% ============================================================================
%%% to_binary/1 — binary passthrough and list conversion (via test export)
%%% ============================================================================

to_binary_binary_returns_same_test() ->
    ?assertEqual(<<"hello">>, beamtalk_console:to_binary(<<"hello">>)).

to_binary_empty_binary_test() ->
    ?assertEqual(<<>>, beamtalk_console:to_binary(<<>>)).

to_binary_list_ascii_test() ->
    ?assertEqual(<<"hello">>, beamtalk_console:to_binary("hello")).

to_binary_list_empty_test() ->
    ?assertEqual(<<>>, beamtalk_console:to_binary([])).

%%% ============================================================================
%%% strip_eol/1 — three pattern clauses (via test export)
%%% ============================================================================

strip_eol_removes_lf_test() ->
    ?assertEqual(<<"hello">>, beamtalk_console:strip_eol(<<"hello\n">>)).

strip_eol_removes_crlf_test() ->
    ?assertEqual(<<"hello">>, beamtalk_console:strip_eol(<<"hello\r\n">>)).

strip_eol_no_newline_unchanged_test() ->
    ?assertEqual(<<"hello">>, beamtalk_console:strip_eol(<<"hello">>)).

strip_eol_empty_unchanged_test() ->
    ?assertEqual(<<>>, beamtalk_console:strip_eol(<<>>)).

strip_eol_only_lf_returns_empty_test() ->
    ?assertEqual(<<>>, beamtalk_console:strip_eol(<<"\n">>)).

strip_eol_only_crlf_returns_empty_test() ->
    ?assertEqual(<<>>, beamtalk_console:strip_eol(<<"\r\n">>)).
