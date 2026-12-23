%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_native_text_tests).

-include_lib("eunit/include/eunit.hrl").

%% Under `LANG=C` the VM runs in `latin1` mode and answers a name as one
%% character per byte on disk; encoding those as UTF-8 would double-encode a
%% UTF-8 name and turn invalid bytes into valid ones.
from_native_latin1_keeps_the_bytes_on_disk_test() ->
    ?assertEqual(<<"caf", 16#C3, 16#A9>>, beamtalk_native_text:from_native("caf\xC3\xA9", latin1)),
    ?assertEqual(<<"bad", 255>>, beamtalk_native_text:from_native("bad\xFF", latin1)).

from_native_utf8_encodes_the_characters_test() ->
    ?assertEqual(<<"caf", 16#C3, 16#A9>>, beamtalk_native_text:from_native("caf\x{E9}", utf8)).

from_native_latin1_encodes_a_character_no_byte_can_hold_test() ->
    ?assertEqual(<<16#E6, 16#97, 16#A5>>, beamtalk_native_text:from_native([16#65E5], latin1)).

from_native_utf8_replaces_a_surrogate_test() ->
    ?assertEqual(<<"a", 16#FFFD/utf8>>, beamtalk_native_text:from_native([$a, 16#D800], utf8)).

from_native_latin1_replaces_a_surrogate_test() ->
    ?assertEqual(
        <<16#65E5/utf8, 16#FFFD/utf8>>,
        beamtalk_native_text:from_native([16#65E5, 16#D800], latin1)
    ).

from_native_keeps_a_raw_name_test() ->
    ?assertEqual(<<"bad", 255>>, beamtalk_native_text:from_native(<<"bad", 255>>, utf8)).

%% `init` answers an argument that is not UTF-8 as `{error, Decoded, Rest}`.
argument_keeps_bytes_that_are_not_utf8_test() ->
    ?assertEqual(
        <<16#E9/utf8, 255, 16#C3, 16#A9>>,
        beamtalk_native_text:argument({error, [16#E9], <<255, 16#C3, 16#A9>>})
    ),
    ?assertEqual(<<"a", 16#C3>>, beamtalk_native_text:argument({incomplete, "a", <<16#C3>>})),
    ?assertEqual(<<"plain">>, beamtalk_native_text:argument("plain")).

from_native_inverts_to_native_test() ->
    Path = <<"caf", 16#C3, 16#A9, "/x">>,
    ?assertEqual(
        Path, beamtalk_native_text:from_native(beamtalk_native_text:to_native(Path))
    ).
