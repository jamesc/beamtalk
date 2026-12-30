%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_text_file).

%%% **DDD Context:** Object System Context

-moduledoc """
The start of a text file that somebody else wrote and people read, such as a
`README.md`: the project's own, and those of the loaded packages.
""".

-export([read_start/1]).

%% `package_readme.rs` reads this number.
-define(MAX_BYTES, 262_144).

-doc """
The first 256 KB of the file, and whether it goes on after them. The bytes are
as they are in the file, but a cut never falls into the middle of a UTF-8
character.
""".
-spec read_start(file:filename_all()) -> {ok, binary(), boolean()} | {error, term()}.
read_start(Path) ->
    maybe
        {ok, File} ?= file:open(Path, [read, raw, binary]),
        %% One byte more than is given out, which tells whether there is more.
        try file:read(File, ?MAX_BYTES + 1) of
            {ok, <<Start:?MAX_BYTES/binary, _>>} -> {ok, whole_characters(Start), true};
            {ok, All} -> {ok, All, false};
            eof -> {ok, <<>>, false};
            {error, _} = Error -> Error
        after
            file:close(File)
        end
    end.

%% `Bin` without a character at its end that needs more bytes than are there.
-spec whole_characters(binary()) -> binary().
whole_characters(Bin) ->
    Size = byte_size(Bin),
    case Bin of
        <<Whole:(Size - 1)/binary, 2#11:2, _:6>> -> Whole;
        <<Whole:(Size - 2)/binary, 2#111:3, _:5, 2#10:2, _:6>> -> Whole;
        <<Whole:(Size - 3)/binary, 2#1111:4, _:4, 2#10:2, _:6, 2#10:2, _:6>> -> Whole;
        _ -> Bin
    end.
