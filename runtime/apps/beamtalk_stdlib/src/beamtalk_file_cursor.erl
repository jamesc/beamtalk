%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_file_cursor).

%%% **DDD Context:** Object System Context

-moduledoc """
Reads a regular file line by line in large chunks, without moving its position
further than the lines answered (BT-6631).

A chunked read leaves the descriptor up to a megabyte past the line just
answered. Anything else that uses the descriptor would then skip input:
`handle lines take: 1` followed by `handle readAll`, `position`, `write:` or a
second `lines`. A cursor records where the answered lines really end, and
`settle/2` puts the descriptor back there first. Every `FileHandle` read and
write calls it; `position/2` answers the recorded offset.

The cursor is an `atomics` array, so all copies of a handle and all
continuations of a Stream share it, in any process:

* slot 1: `0` when the descriptor's own position is right, else the offset
  after the last line answered, plus one;
* slot 2: a count of buffers started, which tells the buffer read last from
  older ones.

A buffer (what a Stream's continuation carries) is used only while the cursor
still points at its start. Otherwise the descriptor was used in between, or an
earlier continuation is being run again, and reading starts afresh from the
current position: exactly what one `file:read_line/1` per line does.

One consumer at a time: the check and the read are not one atomic step.
""".

-export([new/0, position/2, settle/2, detach/1, next_line/3]).

-type t() :: atomics:atomics_ref().
-opaque buffer() :: none | {Count :: integer(), Offset :: non_neg_integer(), binary()}.
-export_type([t/0, buffer/0]).

-define(POSITION, 1).
-define(BUFFERS, 2).

%% The first read at a position. A program that takes one line, or that mixes
%% `lines` with other reads of the handle, fetches this much each time, not a
%% whole chunk.
-define(FIRST_READ, 65536).

-spec new() -> t().
new() ->
    atomics:new(2, [{signed, true}]).

-doc "The offset after the last line answered. Buffered lines stay usable.".
-spec position(file:io_device(), t()) -> {ok, non_neg_integer()} | {error, term()}.
position(Fd, Cursor) ->
    case atomics:get(Cursor, ?POSITION) of
        0 -> file:position(Fd, cur);
        Position -> {ok, Position - 1}
    end.

-doc "Move the descriptor back to the end of the last line answered, if it is ahead.".
-spec settle(file:io_device(), t()) -> ok.
settle(Fd, Cursor) ->
    case atomics:exchange(Cursor, ?POSITION, 0) of
        0 ->
            ok;
        Position ->
            %% A dead descriptor fails here; the caller's own request reports it.
            _ = file:position(Fd, {bof, Position - 1}),
            ok
    end.

-doc "Drop what is buffered, for a descriptor that is being closed or moved elsewhere.".
-spec detach(t()) -> ok.
detach(Cursor) ->
    atomics:put(Cursor, ?POSITION, 0).

-doc """
The next line of `Fd` with its line ending, and the buffer to pass to the next
call. Pass `none` to start at the current position.
""".
-spec next_line(file:io_device(), t(), buffer()) ->
    {ok, binary(), buffer()} | eof | {error, term()}.
next_line(Fd, Cursor, {Count, Offset, Buffered}) ->
    case
        atomics:get(Cursor, ?POSITION) =:= Offset + 1 andalso
            atomics:get(Cursor, ?BUFFERS) =:= Count
    of
        true ->
            read_line(Fd, Cursor, beamtalk_line_splitter:chunk_size(), {Count, Offset, Buffered});
        false ->
            next_line(Fd, Cursor, none)
    end;
next_line(Fd, Cursor, none) ->
    ok = settle(Fd, Cursor),
    case file:position(Fd, cur) of
        {ok, Offset} ->
            Count = atomics:add_get(Cursor, ?BUFFERS, 1),
            read_line(Fd, Cursor, ?FIRST_READ, {Count, Offset, <<>>});
        {error, _} = Error ->
            Error
    end.

-spec read_line(
    file:io_device(), t(), pos_integer(), {integer(), non_neg_integer(), binary()}
) ->
    {ok, binary(), buffer()} | eof | {error, term()}.
read_line(Fd, Cursor, ReadSize, {Count, Offset, Buffered}) ->
    Source = fun() -> file:read(Fd, ReadSize) end,
    case beamtalk_line_splitter:next(Buffered, Source) of
        {line, Line, Rest} ->
            End = Offset + byte_size(Line),
            atomics:put(Cursor, ?POSITION, End + 1),
            {ok, Line, {Count, End, Rest}};
        eof ->
            eof;
        {error, Reason, _Unread} ->
            {error, Reason}
    end.
