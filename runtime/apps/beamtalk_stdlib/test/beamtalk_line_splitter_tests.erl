%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_line_splitter_tests).

%%% **DDD Context:** Object System Context

-moduledoc """
Tests for `beamtalk_line_splitter`: the lines are the same wherever the chunk
boundaries fall.
""".

-include_lib("eunit/include/eunit.hrl").

%% The lines of Chunks, and what ended them.
split(Chunks) ->
    Key = make_ref(),
    put(Key, Chunks),
    Source = fun() ->
        case get(Key) of
            [] ->
                eof;
            [{error, _} = Error | Rest] ->
                put(Key, Rest),
                Error;
            [Chunk | Rest] ->
                put(Key, Rest),
                {ok, Chunk}
        end
    end,
    Result = collect(<<>>, Source, []),
    erase(Key),
    Result.

collect(Buffered, Source, Lines) ->
    case beamtalk_line_splitter:next(Buffered, Source) of
        {line, Line, Rest} -> collect(Rest, Source, [Line | Lines]);
        End -> {lists:reverse(Lines), End}
    end.

every_chunk_boundary_answers_the_same_lines_test() ->
    Text = <<"one\r\n\ncafé 日本\nlast"/utf8>>,
    Lines = [<<"one\r\n">>, <<"\n">>, <<"café 日本\n"/utf8>>, <<"last">>],
    [
        begin
            <<A:N/binary, B/binary>> = Text,
            ?assertEqual({Lines, eof}, split([A, B]))
        end
     || N <- lists:seq(0, byte_size(Text))
    ],
    ?assertEqual({Lines, eof}, split([<<Byte>> || <<Byte>> <= Text])).

empty_input_has_no_lines_test() ->
    ?assertEqual({[], eof}, split([])),
    ?assertEqual({[], eof}, split([<<>>])).

trailing_newline_adds_no_empty_line_test() ->
    ?assertEqual({[<<"a\n">>], eof}, split([<<"a\n">>])).

error_answers_what_was_read_of_the_line_test() ->
    ?assertEqual(
        {[<<"a\n">>], {error, eio, <<"bcd">>}}, split([<<"a\nb">>, <<"cd">>, {error, eio}])
    ).

a_line_does_not_keep_its_chunk_test() ->
    Chunk = binary:copy(
        <<"0123456789012345678901234567890123456789012345678901234567890123456789\n">>, 1000
    ),
    {[Line | _], eof} = split([Chunk]),
    ?assertEqual(byte_size(Line), binary:referenced_byte_size(Line)).
