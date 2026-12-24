%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_line_splitter).

%%% **DDD Context:** Object System Context

-moduledoc """
Splits input that arrives in chunks into lines (BT-6631).

One io request per line is what makes line-by-line reading slow: each is a
round trip to the process that owns the device. This module reads through a
"next chunk" fun instead, so a caller can fetch a megabyte per request and
split it in its own process. `Console linesDo:` (stdin) and `File lines:` /
`FileHandle lines` share it.

It keeps no state. `next/2` takes the bytes read but not yet answered and
answers the next line with the bytes that follow it; the caller stores those
where its own semantics need them (stdin: the process, so that an early exit
loses nothing; a file: the Stream's continuation).

A line is answered as raw bytes with its line ending. Splitting happens at
`\n`, a byte that occurs in no multi-byte UTF-8 sequence, so a character cut in
two by a chunk boundary is whole again in its line. Decode lines, never chunks.
""".

-export([next/2, chunk_size/0]).

-type source() :: fun(() -> {ok, binary()} | eof | {error, term()}).
-export_type([source/0]).

-doc """
How much to ask a device for at once.

Large enough that the request no longer shows in the time per line, small
enough to hold in memory.
""".
-spec chunk_size() -> pos_integer().
chunk_size() -> 1048576.

-doc """
The next line of `Buffered` followed by what `Source` answers.

* `{line, Line, Rest}`: `Line` includes its `\n`, unless it is the last line of
  input that ends without one. `Line` is a copy, so keeping it does not keep the
  chunk it came from.
* `eof`: no bytes are left.
* `{error, Reason, Unread}`: `Source` failed before the line was complete;
  `Unread` is what had been read of it.
""".
-spec next(binary(), source()) ->
    {line, binary(), binary()} | eof | {error, term(), binary()}.
next(Buffered, Source) ->
    next(Buffered, 0, Source).

%% `From` skips the bytes already searched, so a line that spans many chunks
%% stays linear.
-spec next(binary(), non_neg_integer(), source()) ->
    {line, binary(), binary()} | eof | {error, term(), binary()}.
next(Buffered, From, Source) ->
    Size = byte_size(Buffered),
    case binary:match(Buffered, <<"\n">>, [{scope, {From, Size - From}}]) of
        {Pos, 1} ->
            <<Line:(Pos + 1)/binary, Rest/binary>> = Buffered,
            {line, binary:copy(Line), Rest};
        nomatch ->
            case Source() of
                {ok, Chunk} -> next(<<Buffered/binary, Chunk/binary>>, Size, Source);
                eof when Size =:= 0 -> eof;
                eof -> {line, binary:copy(Buffered), <<>>};
                {error, Reason} -> {error, Reason, Buffered}
            end
    end.
