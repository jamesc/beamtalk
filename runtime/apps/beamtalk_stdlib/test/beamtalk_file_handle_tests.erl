%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_file_handle_tests).

%%% **DDD Context:** Object System Context

-moduledoc """
EUnit tests for beamtalk_file_handle module.

Tests the FileHandle I/O surface (read:/write:/seek:/sync/close/isOpen/lines).
Selector dispatch goes through the compiled bt@stdlib@file_handle; the
end-to-end path is covered by stdlib/test/file_handle_io_test.bt.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

%%% ============================================================================
%%% Helpers
%%% ============================================================================

-doc "A unique relative temp path — never /tmp, per testing-strategy.md.".
temp_path(Tag) ->
    Tag ++ "_" ++ beamtalk_test_unique:id() ++ ".tmp".

-doc "Build a FileHandle map backed by a real open file descriptor.".
with_temp_handle(Contents, Fun) ->
    with_temp_handle(Contents, read, Fun).

with_temp_handle(Contents, Mode, Fun) ->
    TmpPath = temp_path("beamtalk_file_handle_test"),
    ok = file:write_file(TmpPath, Contents),
    Options =
        case Mode of
            read -> [read, binary];
            write -> [write, binary];
            append -> [append, binary];
            readWrite -> [read, write, binary]
        end,
    {ok, Fd} = file:open(TmpPath, Options),
    Handle = beamtalk_file_handle:new(Fd, Mode, list_to_binary(TmpPath)),
    try
        Fun(Handle)
    after
        beamtalk_file_handle:close_handle(Handle),
        file:delete(TmpPath)
    end.

-doc "Unwrap a Result ok map, failing the test if it is an error.".
ok_value(#{'$beamtalk_class' := 'Result', 'isOk' := true, 'okValue' := Value}) ->
    Value.

is_error_result(#{'$beamtalk_class' := 'Result', 'isOk' := IsOk}) ->
    not IsOk.

%%% ============================================================================
%%% lines
%%% ============================================================================

lines_returns_stream_test() ->
    with_temp_handle(<<"line1\nline2\n">>, fun(Handle) ->
        Stream = beamtalk_file:handleLines(Handle),
        ?assertMatch(#{'$beamtalk_class' := 'Stream'}, Stream)
    end).

%%% ============================================================================
%%% Incremental I/O
%%% ============================================================================

read_returns_requested_bytes_test() ->
    with_temp_handle(<<"0123456789">>, fun(Handle) ->
        ?assertEqual(<<"012">>, ok_value(beamtalk_file_handle:read(Handle, 3)))
    end).

read_at_eof_returns_empty_binary_test() ->
    with_temp_handle(<<"ab">>, fun(Handle) ->
        beamtalk_file_handle:read(Handle, 10),
        ?assertEqual(<<>>, ok_value(beamtalk_file_handle:read(Handle, 10)))
    end).

read_all_reads_from_current_position_test() ->
    with_temp_handle(<<"header|body">>, fun(Handle) ->
        beamtalk_file_handle:seek(Handle, 7),
        ?assertEqual(<<"body">>, ok_value(beamtalk_file_handle:readAll(Handle)))
    end).

seek_returns_new_position_test() ->
    with_temp_handle(<<"0123456789">>, fun(Handle) ->
        ?assertEqual(4, ok_value(beamtalk_file_handle:seek(Handle, 4))),
        ?assertEqual(<<"456">>, ok_value(beamtalk_file_handle:read(Handle, 3)))
    end).

position_advances_with_reads_test() ->
    with_temp_handle(<<"0123456789">>, fun(Handle) ->
        beamtalk_file_handle:read(Handle, 6),
        ?assertEqual(6, ok_value(beamtalk_file_handle:position(Handle)))
    end).

write_and_sync_append_test() ->
    with_temp_handle(<<"start">>, append, fun(Handle) ->
        ?assertEqual(nil, ok_value(beamtalk_file_handle:write(Handle, <<"-more">>))),
        ?assertEqual(nil, ok_value(beamtalk_file_handle:sync(Handle))),
        Path = maps:get(path, Handle),
        ?assertEqual({ok, <<"start-more">>}, file:read_file(Path))
    end).

write_line_appends_newline_test() ->
    with_temp_handle(<<>>, append, fun(Handle) ->
        beamtalk_file_handle:writeLine(Handle, <<"a line">>),
        Path = maps:get(path, Handle),
        ?assertEqual({ok, <<"a line\n">>}, file:read_file(Path))
    end).

flush_on_open_handle_succeeds_test() ->
    with_temp_handle(<<>>, append, fun(Handle) ->
        ?assertEqual(nil, ok_value(beamtalk_file_handle:flush(Handle)))
    end).

read_write_mode_overwrites_in_place_test() ->
    with_temp_handle(<<"0123456789">>, readWrite, fun(Handle) ->
        beamtalk_file_handle:seek(Handle, 5),
        beamtalk_file_handle:write(Handle, <<"XXXXX">>),
        Path = maps:get(path, Handle),
        ?assertEqual({ok, <<"01234XXXXX">>}, file:read_file(Path))
    end).

%%% ============================================================================
%%% close / isOpen
%%% ============================================================================

is_open_is_true_before_close_test() ->
    with_temp_handle(<<"data">>, fun(Handle) ->
        ?assert(beamtalk_file_handle:isOpen(Handle))
    end).

close_marks_handle_closed_test() ->
    with_temp_handle(<<"data">>, fun(Handle) ->
        ?assertEqual(nil, ok_value(beamtalk_file_handle:close(Handle))),
        ?assertNot(beamtalk_file_handle:isOpen(Handle))
    end).

close_is_idempotent_test() ->
    with_temp_handle(<<"data">>, fun(Handle) ->
        beamtalk_file_handle:close(Handle),
        ?assertEqual(nil, ok_value(beamtalk_file_handle:close(Handle)))
    end).

closed_handle_shares_state_across_copies_test() ->
    %% The atomics cell is what makes close visible through every copy of the
    %% (otherwise immutable) handle map.
    with_temp_handle(<<"data">>, fun(Handle) ->
        Copy = Handle,
        beamtalk_file_handle:close(Handle),
        ?assertNot(beamtalk_file_handle:isOpen(Copy))
    end).

%%% ============================================================================
%%% Closed-handle and wrong-mode errors return Results, never crashes
%%% ============================================================================

read_on_closed_handle_returns_error_test() ->
    with_temp_handle(<<"data">>, fun(Handle) ->
        beamtalk_file_handle:close(Handle),
        ?assert(is_error_result(beamtalk_file_handle:read(Handle, 1)))
    end).

write_on_closed_handle_returns_error_test() ->
    with_temp_handle(<<>>, append, fun(Handle) ->
        beamtalk_file_handle:close(Handle),
        ?assert(is_error_result(beamtalk_file_handle:write(Handle, <<"x">>)))
    end).

position_on_closed_handle_returns_error_test() ->
    with_temp_handle(<<"data">>, fun(Handle) ->
        beamtalk_file_handle:close(Handle),
        ?assert(is_error_result(beamtalk_file_handle:position(Handle)))
    end).

sync_on_closed_handle_returns_error_test() ->
    with_temp_handle(<<>>, append, fun(Handle) ->
        beamtalk_file_handle:close(Handle),
        ?assert(is_error_result(beamtalk_file_handle:sync(Handle)))
    end).

write_on_read_only_handle_returns_error_test() ->
    with_temp_handle(<<"data">>, fun(Handle) ->
        ?assert(is_error_result(beamtalk_file_handle:write(Handle, <<"x">>)))
    end).

read_on_append_only_handle_returns_error_test() ->
    with_temp_handle(<<>>, append, fun(Handle) ->
        ?assert(is_error_result(beamtalk_file_handle:read(Handle, 1)))
    end).

write_line_on_read_only_handle_returns_error_test() ->
    %% 'writeLine:' is a real selector — on a read-only handle it
    %% comes back as a structured error Result, not a does_not_understand raise.
    with_temp_handle(<<"data">>, fun(Handle) ->
        ?assert(is_error_result(beamtalk_file_handle:writeLine(Handle, <<"text">>)))
    end).

read_two_bytes_test() ->
    with_temp_handle(<<"0123456789">>, fun(Handle) ->
        ?assertEqual(<<"01">>, ok_value(beamtalk_file_handle:read(Handle, 2)))
    end).

%%% ============================================================================
%%% Type errors on non-handle receivers
%%% ============================================================================

read_on_non_handle_raises_type_error_test() ->
    ?assertBtError(type_error, beamtalk_file_handle:read(#{}, 1)).

read_with_negative_count_raises_type_error_test() ->
    with_temp_handle(<<"data">>, fun(Handle) ->
        ?assertBtError(type_error, beamtalk_file_handle:read(Handle, -1))
    end).

write_with_non_binary_raises_type_error_test() ->
    with_temp_handle(<<>>, append, fun(Handle) ->
        ?assertBtError(type_error, beamtalk_file_handle:write(Handle, 42))
    end).

lines_on_closed_handle_raises_test() ->
    %% `lines` returns a Stream, not a Result, so a closed handle
    %% raises rather than handing back a silently empty stream.
    with_temp_handle(<<"a\nb\n">>, fun(Handle) ->
        beamtalk_file_handle:close(Handle),
        ?assertBtError(io_error, beamtalk_file:handleLines(Handle))
    end).

lines_on_write_only_handle_raises_test() ->
    %% Reading a write-only descriptor crashes the file_io_server, so
    %% every later write on the handle fails silently. `lines` must refuse
    %% before touching it — and the handle must survive intact.
    with_temp_handle(<<>>, append, fun(Handle) ->
        ?assertBtError(io_error, beamtalk_file:handleLines(Handle)),
        ?assert(beamtalk_file_handle:isOpen(Handle)),
        ?assertEqual(nil, ok_value(beamtalk_file_handle:writeLine(Handle, <<"still works">>))),
        Path = maps:get(path, Handle),
        ?assertEqual({ok, <<"still works\n">>}, file:read_file(Path))
    end).

is_open_false_once_descriptor_dies_test() ->
    %% A non-raw descriptor is a process: it can die without anyone calling
    %% close (owner exit, file_io_server crash). isOpen must not keep saying
    %% true, or callers get a bare `terminated` instead of a clear error.
    with_temp_handle(<<"data">>, fun(Handle) ->
        Fd = maps:get(fd, Handle),
        ok = file:close(Fd),
        ?assertNot(beamtalk_file_handle:isOpen(Handle)),
        ?assert(is_error_result(beamtalk_file_handle:read(Handle, 1)))
    end).

read_zero_bytes_is_a_no_op_test() ->
    %% `read: 0` answers <<>> without moving the position — an empty result
    %% only means end-of-file when the requested count was positive.
    with_temp_handle(<<"0123456789">>, fun(Handle) ->
        ?assertEqual(<<>>, ok_value(beamtalk_file_handle:read(Handle, 0))),
        ?assertEqual(0, ok_value(beamtalk_file_handle:position(Handle))),
        ?assertEqual(<<"01">>, ok_value(beamtalk_file_handle:read(Handle, 2)))
    end).

seek_past_eof_then_write_leaves_a_hole_test() ->
    with_temp_handle(<<"abc">>, readWrite, fun(Handle) ->
        ?assertEqual(6, ok_value(beamtalk_file_handle:seek(Handle, 6))),
        ?assertEqual(nil, ok_value(beamtalk_file_handle:write(Handle, <<"z">>))),
        Path = maps:get(path, Handle),
        ?assertEqual({ok, <<"abc", 0, 0, 0, "z">>}, file:read_file(Path))
    end).

handle_shared_across_processes_test() ->
    %% The atomics cell exists so a close through one holder is visible to
    %% every other. Exercise that across a real process boundary.
    with_temp_handle(<<"data">>, fun(Handle) ->
        Parent = self(),
        spawn(fun() ->
            beamtalk_file_handle:close(Handle),
            Parent ! closed
        end),
        ?awaitMessage(closed),
        ?assertNot(beamtalk_file_handle:isOpen(Handle))
    end).

mode_error_hint_names_the_denied_direction_test() ->
    %% The hint should name the mode that grants what the caller was denied,
    %% not blanket-recommend #readWrite in both directions.
    Hint = fun(Result) ->
        #{'errReason' := #{error := #beamtalk_error{hint = {beamtalk_string, H}}}} = Result,
        H
    end,
    %% Match the mode being prescribed (`mode: #read`), not a bare `#read`:
    %% both hints mention #readWrite as the both-ways option, and `#read` is a
    %% prefix of it, so the bare form would match either hint and prove nothing.
    with_temp_handle(<<"data">>, read, fun(ReadOnly) ->
        WriteHint = Hint(beamtalk_file_handle:write(ReadOnly, <<"x">>)),
        ?assertNotEqual(nomatch, binary:match(WriteHint, <<"mode: #write">>)),
        ?assertEqual(nomatch, binary:match(WriteHint, <<"mode: #read">>))
    end),
    with_temp_handle(<<>>, append, fun(AppendOnly) ->
        ReadHint = Hint(beamtalk_file_handle:read(AppendOnly, 1)),
        ?assertNotEqual(nomatch, binary:match(ReadHint, <<"mode: #read">>)),
        ?assertEqual(nomatch, binary:match(ReadHint, <<"mode: #write">>))
    end).

write_mode_handle_writes_but_refuses_reads_test() ->
    %% Exercises the helper's `write` branch: #write is write-only, so reads
    %% come back as a structured error rather than crashing the descriptor.
    with_temp_handle(<<"replaced">>, write, fun(Handle) ->
        ?assertEqual(nil, ok_value(beamtalk_file_handle:write(Handle, <<"new">>))),
        ?assert(is_error_result(beamtalk_file_handle:read(Handle, 1))),
        beamtalk_file_handle:close(Handle),
        Path = maps:get(path, Handle),
        ?assertEqual({ok, <<"new">>}, file:read_file(Path))
    end).

%%% ============================================================================
%%% Type errors on non-handle receivers — missing methods (GH-3173)
%%%
%%% Each public function has a catch-all clause that raises a type_error when
%%% called on a non-FileHandle value.  These tests exercise those clauses,
%%% which the existing suite omits (only read/1 was covered).
%%% ============================================================================

read_all_on_non_handle_raises_type_error_test() ->
    ?assertBtError(type_error, beamtalk_file_handle:readAll(#{})).

write_on_non_handle_raises_type_error_test() ->
    ?assertBtError(type_error, beamtalk_file_handle:write(#{}, <<"x">>)).

write_line_with_non_binary_raises_type_error_test() ->
    with_temp_handle(<<>>, append, fun(Handle) ->
        ?assertBtError(type_error, beamtalk_file_handle:writeLine(Handle, 42))
    end).

write_line_on_non_handle_raises_type_error_test() ->
    ?assertBtError(type_error, beamtalk_file_handle:writeLine(#{}, <<"x">>)).

position_on_non_handle_raises_type_error_test() ->
    ?assertBtError(type_error, beamtalk_file_handle:position(#{})).

seek_with_bad_offset_raises_type_error_test() ->
    with_temp_handle(<<"data">>, fun(Handle) ->
        ?assertBtError(type_error, beamtalk_file_handle:seek(Handle, not_an_integer))
    end).

seek_on_non_handle_raises_type_error_test() ->
    ?assertBtError(type_error, beamtalk_file_handle:seek(#{}, 0)).

flush_on_non_handle_raises_type_error_test() ->
    ?assertBtError(type_error, beamtalk_file_handle:flush(#{})).

sync_on_non_handle_raises_type_error_test() ->
    ?assertBtError(type_error, beamtalk_file_handle:sync(#{})).

close_on_non_handle_raises_type_error_test() ->
    ?assertBtError(type_error, beamtalk_file_handle:close(#{})).

is_open_on_non_handle_raises_type_error_test() ->
    ?assertBtError(type_error, beamtalk_file_handle:isOpen(#{})).

%%% ============================================================================
%%% close/1 (GH-3173)
%%% ============================================================================

close_returns_nil_and_marks_closed_test() ->
    with_temp_handle(<<"data">>, fun(Handle) ->
        ?assertEqual(nil, ok_value(beamtalk_file_handle:close(Handle))),
        ?assertNot(beamtalk_file_handle:isOpen(Handle))
    end).

%%% ============================================================================
%%% Internal helper edge cases (GH-3173)
%%% ============================================================================

is_open_false_on_non_map_test() ->
    %% is_open/1 catch-all returns false for any non-FileHandle value, including
    %% plain atoms, integers, and tuples.
    ?assertNot(beamtalk_file_handle:is_open(not_a_handle)),
    ?assertNot(beamtalk_file_handle:is_open(42)),
    ?assertNot(beamtalk_file_handle:is_open({some, tuple})).

close_handle_on_stateless_map_test() ->
    %% close_handle/1 falls back to a best-effort file:close when the map
    %% has an `fd` key but no `state` cell (malformed handle).  We build one
    %% directly, close it, and assert the returned ok means it succeeded.
    TmpPath = temp_path("bt_fh_stateless"),
    ok = file:write_file(TmpPath, <<>>),
    {ok, Fd} = file:open(TmpPath, [read, binary]),
    BadHandle = #{fd => Fd},
    try
        ?assertEqual(ok, beamtalk_file_handle:close_handle(BadHandle))
    after
        file:delete(TmpPath)
    end.

descriptor_alive_for_raw_fd_returns_true_test() ->
    %% A raw descriptor (#file_descriptor{}) is not a pid, so descriptor_alive/1
    %% takes the `_Fd -> true` branch (line 142) that trusts the state cell alone.
    TmpPath = temp_path("bt_fh_raw_fd"),
    ok = file:write_file(TmpPath, <<"raw">>),
    {ok, RawFd} = file:open(TmpPath, [read, binary, raw]),
    Handle = beamtalk_file_handle:new(RawFd, read, list_to_binary(TmpPath)),
    try
        ?assert(beamtalk_file_handle:isOpen(Handle)),
        ?assert(not is_pid(RawFd))
    after
        beamtalk_file_handle:close_handle(Handle),
        file:delete(TmpPath)
    end.
