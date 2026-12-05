%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0
%%% **DDD Context:** Object System Context / Shared Kernel

-module(beamtalk_text_tests).

-moduledoc """
EUnit tests for `beamtalk_text:unwrap/1`, `unwrap_or_raise/4` (BT-4686) and
`to_existing_atom/1`.
""".
-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").
-include("beamtalk.hrl").

unwrap_tagged_string_test() ->
    ?assertEqual({ok, <<"a">>}, beamtalk_text:unwrap({beamtalk_string, <<"a">>})).

unwrap_bare_binary_test() ->
    ?assertEqual({ok, <<"a">>}, beamtalk_text:unwrap(<<"a">>)).

unwrap_rejects_other_terms_test() ->
    ?assertEqual(error, beamtalk_text:unwrap(atom)),
    ?assertEqual(error, beamtalk_text:unwrap("list")),
    ?assertEqual(error, beamtalk_text:unwrap({beamtalk_string, not_binary})).

unwrap_or_raise_returns_bytes_test() ->
    ?assertEqual(
        <<"p">>, beamtalk_text:unwrap_or_raise({beamtalk_string, <<"p">>}, 'File', 'x:', <<"h">>)
    ),
    ?assertEqual(<<"p">>, beamtalk_text:unwrap_or_raise(<<"p">>, 'File', 'x:', <<"h">>)).

unwrap_or_raise_raises_type_error_with_hint_test() ->
    try
        beamtalk_text:unwrap_or_raise(42, 'File', 'x:', <<"Path must be a String">>),
        ?assert(false)
    catch
        error:#{'$beamtalk_class' := 'TypeError', error := Inner} ->
            ?assertEqual(type_error, Inner#beamtalk_error.kind),
            ?assertEqual('File', Inner#beamtalk_error.class),
            ?assertEqual('x:', Inner#beamtalk_error.selector),
            ?assertEqual(
                {beamtalk_string, <<"Path must be a String">>}, Inner#beamtalk_error.hint
            )
    end.

unwrap_or_raise_undefined_hint_leaves_hint_unset_test() ->
    try
        beamtalk_text:unwrap_or_raise(42, 'Subprocess', 'spawn:', undefined),
        ?assert(false)
    catch
        error:#{'$beamtalk_class' := 'TypeError', error := Inner} ->
            ?assertEqual(undefined, Inner#beamtalk_error.hint)
    end.

unwrap_or_raise_message_returns_bytes_test() ->
    ?assertEqual(
        <<"p">>,
        beamtalk_text:unwrap_or_raise_message({beamtalk_string, <<"p">>}, 'Beamtalk', 'x:', <<"m">>)
    ),
    ?assertEqual(
        <<"p">>, beamtalk_text:unwrap_or_raise_message(<<"p">>, 'Beamtalk', 'x:', <<"m">>)
    ).

unwrap_or_raise_message_sets_message_and_no_hint_test() ->
    ?assertBtErrorWith(
        _,
        _,
        _,
        fun(Err) ->
            ?assertEqual(type_error, element(2, Err)),
            ?assertEqual('Beamtalk', element(3, Err)),
            ?assertEqual('x:', element(4, Err)),
            ?assertEqual({beamtalk_string, <<"x: expects text">>}, element(5, Err)),
            ?assertEqual(undefined, element(6, Err))
        end,
        beamtalk_text:unwrap_or_raise_message(42, 'Beamtalk', 'x:', <<"x: expects text">>)
    ).

%%====================================================================
%% to_existing_atom/1
%%====================================================================

to_existing_atom_binary_test() ->
    ?assertEqual({ok, lists}, beamtalk_text:to_existing_atom(<<"lists">>)).

to_existing_atom_charlist_test() ->
    ?assertEqual({ok, lists}, beamtalk_text:to_existing_atom("lists")).

to_existing_atom_tagged_string_test() ->
    ?assertEqual({ok, lists}, beamtalk_text:to_existing_atom({beamtalk_string, <<"lists">>})).

to_existing_atom_unknown_name_is_error_test() ->
    ?assertEqual(error, beamtalk_text:to_existing_atom(<<"xyzzy_text_never_interned_1">>)),
    ?assertEqual(error, beamtalk_text:to_existing_atom("xyzzy_text_never_interned_2")),
    ?assertEqual(
        error, beamtalk_text:to_existing_atom({beamtalk_string, <<"xyzzy_text_never_interned_3">>})
    ).

to_existing_atom_empty_is_error_test() ->
    ?assertEqual(error, beamtalk_text:to_existing_atom(<<>>)),
    ?assertEqual(error, beamtalk_text:to_existing_atom([])),
    ?assertEqual(error, beamtalk_text:to_existing_atom({beamtalk_string, <<>>})).

to_existing_atom_non_text_is_error_test() ->
    ?assertEqual(error, beamtalk_text:to_existing_atom(lists)),
    ?assertEqual(error, beamtalk_text:to_existing_atom(42)),
    ?assertEqual(error, beamtalk_text:to_existing_atom({beamtalk_string, not_binary})),
    %% malformed UTF-8 is a badarg, not a crash
    ?assertEqual(error, beamtalk_text:to_existing_atom(<<255, 254>>)).

to_existing_atom_never_creates_an_atom_test() ->
    Name = <<"xyzzy_text_atom_flood_">>,
    Before = erlang:system_info(atom_count),
    lists:foreach(
        fun(N) ->
            Bin = <<Name/binary, (integer_to_binary(N))/binary>>,
            error = beamtalk_text:to_existing_atom(Bin)
        end,
        lists:seq(1, 200)
    ),
    ?assert(erlang:system_info(atom_count) - Before < 50).

utf8_prefix_keeps_short_valid_text_test() ->
    ?assertEqual(<<"abc">>, beamtalk_text:utf8_prefix(<<"abc">>, 3)),
    ?assertEqual(<<>>, beamtalk_text:utf8_prefix(<<>>, 4)).

utf8_prefix_cuts_on_a_character_boundary_test() ->
    %% "é" is two bytes: a 4-byte cut of "aéé" keeps "aé" and drops the half "é".
    ?assertEqual(<<"aé"/utf8>>, beamtalk_text:utf8_prefix(<<"aéé"/utf8>>, 4)),
    ?assertEqual(<<"a">>, beamtalk_text:utf8_prefix(<<"aéé"/utf8>>, 2)).

utf8_prefix_stops_before_an_invalid_byte_test() ->
    ?assertEqual(<<"ab">>, beamtalk_text:utf8_prefix(<<"ab", 255, "cd">>, 10)).
