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
    _ = drain_mock_requests(),
    persistent_term:put({?MODULE, owner}, self()),
    MockGL = mock_gl(Response),
    group_leader(MockGL, self()),
    try
        Fun()
    after
        group_leader(OldGL, self()),
        persistent_term:erase({?MODULE, owner}),
        exit(MockGL, kill)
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

read_line_invalid_utf8_error_names_the_bad_byte_test() ->
    %% BT-6597: "ab" then 0xFF: offset 2, byte 255, reason invalid_utf8.
    with_mock_gl(<<"ab", 255, "cd\n">>, fun() ->
        ?assertError(
            #{
                error := #beamtalk_error{
                    kind = io_error,
                    details = #{reason := invalid_utf8, offset := 2, byte := 255},
                    hint = {beamtalk_string, <<"Use readLineLossy", _/binary>>}
                }
            },
            beamtalk_console:readLine()
        )
    end).

read_line_invalid_utf8_truncated_sequence_raises_test() ->
    %% A lead byte with no continuation is not valid either.
    with_mock_gl(<<"x", 16#E2, 16#82, $\n>>, fun() ->
        ?assertBtError(io_error, beamtalk_console:readLine())
    end).

read_line_lossy_replaces_invalid_bytes_test() ->
    with_mock_gl(<<"ab", 255, "cd\n">>, fun() ->
        ?assertEqual(str(<<"ab", 16#EF, 16#BF, 16#BD, "cd">>), beamtalk_console:readLineLossy())
    end).

read_line_lossy_keeps_valid_utf8_test() ->
    with_mock_gl(<<"caf", 16#C3, 16#A9, $\n>>, fun() ->
        ?assertEqual(str(<<"café"/utf8>>), beamtalk_console:readLineLossy())
    end).

read_line_lossy_prompt_variant_test() ->
    with_mock_gl(<<255, $\n>>, fun() ->
        ?assertEqual(
            str(<<16#EF, 16#BF, 16#BD>>), beamtalk_console:readLineLossy(<<"? ">>)
        )
    end).

read_line_lossy_eof_returns_nil_test() ->
    with_mock_gl(eof, fun() ->
        ?assertEqual(nil, beamtalk_console:readLineLossy())
    end).

read_line_switches_device_to_latin1_and_restores_test() ->
    %% The raw read happens with the device in latin1; the previous encoding
    %% comes back afterwards, also when the line is invalid.
    with_mock_gl(<<255, $\n>>, fun() ->
        ?assertBtError(io_error, beamtalk_console:readLine()),
        Seen = drain_mock_requests(),
        ?assertEqual(
            [{setopts, [{encoding, latin1}]}, {setopts, [{encoding, unicode}]}],
            [R || {setopts, _} = R <- Seen]
        )
    end).

drain_mock_requests() ->
    receive
        {mock_gl, Req} -> [Req | drain_mock_requests()]
    after 0 -> []
    end.

%%% ============================================================================
%%% lossy_utf8/1
%%% ============================================================================

lossy_utf8_valid_is_unchanged_test() ->
    ?assertEqual(<<"héllo"/utf8>>, beamtalk_console:lossy_utf8(<<"héllo"/utf8>>)).

lossy_utf8_replaces_each_bad_byte_test() ->
    ?assertEqual(
        <<"a", 16#FFFD/utf8, 16#FFFD/utf8, "b">>,
        beamtalk_console:lossy_utf8(<<"a", 255, 254, "b">>)
    ).

lossy_utf8_incomplete_tail_test() ->
    ?assertEqual(
        <<"a", 16#FFFD/utf8, 16#FFFD/utf8>>,
        beamtalk_console:lossy_utf8(<<"a", 16#E2, 16#82>>)
    ).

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

write_bytes_non_binary_raises_type_error_test() ->
    ?assertBtError(type_error, beamtalk_console:writeBytes(42)),
    ?assertBtError(type_error, beamtalk_console:writeBytes([1, 2])).

write_bytes_to_dying_device_returns_nil_test() ->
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
