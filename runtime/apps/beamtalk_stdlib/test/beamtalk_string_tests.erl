%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0
%%% **DDD Context:** Object System Context

-module(beamtalk_string_tests).

-moduledoc """
EUnit tests for beamtalk_string module.

Tests string operations: indexing, slicing, searching, casing, and trimming.
""".
-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").

%%% ============================================================================
%%% at/2
%%% ============================================================================

at_first_char_test() ->
    ?assertEqual({beamtalk_string, <<"h">>}, beamtalk_string:at({beamtalk_string, <<"hello">>}, 1)).

at_last_char_test() ->
    ?assertEqual({beamtalk_string, <<"o">>}, beamtalk_string:at({beamtalk_string, <<"hello">>}, 5)).

at_middle_char_test() ->
    ?assertEqual({beamtalk_string, <<"l">>}, beamtalk_string:at({beamtalk_string, <<"hello">>}, 3)).

at_utf8_grapheme_test() ->
    ?assertEqual(
        {beamtalk_string, <<"\x{E9}"/utf8>>},
        beamtalk_string:at({beamtalk_string, <<"caf\x{E9}"/utf8>>}, 4)
    ).

at_emoji_test() ->
    ?assertEqual(
        {beamtalk_string, <<"\x{1F44B}"/utf8>>},
        beamtalk_string:at({beamtalk_string, <<"hi\x{1F44B}"/utf8>>}, 3)
    ).

at_out_of_bounds_test() ->
    ?assertBtError(
        index_out_of_bounds, 'String', 'at:', beamtalk_string:at({beamtalk_string, <<"hi">>}, 10)
    ).

at_zero_index_test() ->
    ?assertBtError(
        index_out_of_bounds, 'String', 'at:', beamtalk_string:at({beamtalk_string, <<"hi">>}, 0)
    ).

at_negative_index_test() ->
    ?assertBtError(
        index_out_of_bounds, 'String', 'at:', beamtalk_string:at({beamtalk_string, <<"hi">>}, -1)
    ).

%% Indexing an *empty* String is `empty_collection`, matching
%% `List at:`; an index below 1 stays `index_out_of_bounds` even when empty,
%% since it is malformed either way.
at_empty_string_test() ->
    ?assertBtErrorTagged(
        'RuntimeError',
        empty_collection,
        'String',
        'at:',
        beamtalk_string:at({beamtalk_string, <<>>}, 1)
    ).

at_empty_string_zero_index_test() ->
    ?assertBtErrorTagged(
        'RuntimeError',
        index_out_of_bounds,
        'String',
        'at:',
        beamtalk_string:at({beamtalk_string, <<>>}, 0)
    ).

%%% ============================================================================
%%% first/1, last/1
%%%
%%% Grapheme-aware element accessors. On `<<>>` they raise `empty_collection` —
%%% the same kind `List first` raises — so a single `on:do:` clause handles both.
%%% ============================================================================

first_returns_first_grapheme_test() ->
    ?assertEqual({beamtalk_string, <<"h">>}, beamtalk_string:first({beamtalk_string, <<"hello">>})).

last_returns_last_grapheme_test() ->
    ?assertEqual({beamtalk_string, <<"o">>}, beamtalk_string:last({beamtalk_string, <<"hello">>})).

first_single_character_test() ->
    ?assertEqual({beamtalk_string, <<"x">>}, beamtalk_string:first({beamtalk_string, <<"x">>})),
    ?assertEqual({beamtalk_string, <<"x">>}, beamtalk_string:last({beamtalk_string, <<"x">>})).

%% Grapheme-aware, not byte-aware: these are multi-byte in UTF-8.
first_utf8_grapheme_test() ->
    ?assertEqual(
        {beamtalk_string, <<"\x{FC}"/utf8>>},
        beamtalk_string:first({beamtalk_string, <<"\x{FC}ber"/utf8>>})
    ).

last_utf8_grapheme_test() ->
    ?assertEqual(
        {beamtalk_string, <<"\x{E9}"/utf8>>},
        beamtalk_string:last({beamtalk_string, <<"caf\x{E9}"/utf8>>})
    ).

last_emoji_test() ->
    ?assertEqual(
        {beamtalk_string, <<"\x{1F44B}"/utf8>>},
        beamtalk_string:last({beamtalk_string, <<"hi\x{1F44B}"/utf8>>})
    ).

first_empty_string_test() ->
    ?assertBtErrorTagged(
        'RuntimeError',
        empty_collection,
        'String',
        'first',
        beamtalk_string:first({beamtalk_string, <<>>})
    ).

last_empty_string_test() ->
    ?assertBtErrorTagged(
        'RuntimeError',
        empty_collection,
        'String',
        'last',
        beamtalk_string:last({beamtalk_string, <<>>})
    ).

%%% ============================================================================
%%% capitalize/1
%%% ============================================================================

ascii_lowercase_test() ->
    ?assertEqual(
        {beamtalk_string, <<"content-type">>},
        beamtalk_string:ascii_lowercase({beamtalk_string, <<"Content-TYPE">>})
    ),
    ?assertEqual(
        {beamtalk_string, <<"abc xyz 123">>},
        beamtalk_string:ascii_lowercase({beamtalk_string, <<"ABC XYZ 123">>})
    ),
    ?assertEqual({beamtalk_string, <<>>}, beamtalk_string:ascii_lowercase({beamtalk_string, <<>>})),
    ?assertEqual(
        {beamtalk_string, <<"already">>},
        beamtalk_string:ascii_lowercase({beamtalk_string, <<"already">>})
    ).

ascii_lowercase_non_ascii_untouched_test() ->
    ?assertEqual(
        {beamtalk_string, unicode:characters_to_binary([$a, 16#C9, $b, 16#130])},
        beamtalk_string:ascii_lowercase(
            {beamtalk_string, unicode:characters_to_binary([$A, 16#C9, $B, 16#130])}
        )
    ).

capitalize_lowercase_test() ->
    ?assertEqual(
        {beamtalk_string, <<"Hello">>}, beamtalk_string:capitalize({beamtalk_string, <<"hello">>})
    ).

capitalize_already_upper_test() ->
    ?assertEqual(
        {beamtalk_string, <<"Hello">>}, beamtalk_string:capitalize({beamtalk_string, <<"Hello">>})
    ).

capitalize_empty_test() ->
    ?assertEqual({beamtalk_string, <<>>}, beamtalk_string:capitalize({beamtalk_string, <<>>})).

capitalize_single_char_test() ->
    ?assertEqual(
        {beamtalk_string, <<"A">>}, beamtalk_string:capitalize({beamtalk_string, <<"a">>})
    ).

capitalize_utf8_test() ->
    ?assertEqual(
        {beamtalk_string, <<"\x{DC}ber"/utf8>>},
        beamtalk_string:capitalize({beamtalk_string, <<"\x{FC}ber"/utf8>>})
    ).

%%% ============================================================================
%%% reverse/1
%%% ============================================================================

reverse_simple_test() ->
    ?assertEqual(
        {beamtalk_string, <<"olleh">>}, beamtalk_string:reverse({beamtalk_string, <<"hello">>})
    ).

reverse_empty_test() ->
    ?assertEqual({beamtalk_string, <<>>}, beamtalk_string:reverse({beamtalk_string, <<>>})).

reverse_single_char_test() ->
    ?assertEqual({beamtalk_string, <<"a">>}, beamtalk_string:reverse({beamtalk_string, <<"a">>})).

reverse_utf8_test() ->
    ?assertEqual(
        {beamtalk_string, <<"\x{E9}fac"/utf8>>},
        beamtalk_string:reverse({beamtalk_string, <<"caf\x{E9}"/utf8>>})
    ).

%%% ============================================================================
%%% includes/2
%%% ============================================================================

includes_found_test() ->
    ?assertEqual(true, beamtalk_string:includes({beamtalk_string, <<"hello">>}, <<"ell">>)).

includes_not_found_test() ->
    ?assertEqual(false, beamtalk_string:includes({beamtalk_string, <<"hello">>}, <<"xyz">>)).

includes_empty_substr_test() ->
    ?assertEqual(true, beamtalk_string:includes({beamtalk_string, <<"hello">>}, <<>>)).

includes_full_match_test() ->
    ?assertEqual(true, beamtalk_string:includes({beamtalk_string, <<"hello">>}, <<"hello">>)).

%%% ============================================================================
%%% starts_with/2
%%% ============================================================================

%% One row per case: {Name, Expected, Args}. The row name is the EUnit test
%% title, so a failure names the case.
table(Group, Fun, Cases) ->
    [
        {Group ++ ": " ++ Name, ?_assertEqual(Expected, apply(beamtalk_string, Fun, Args))}
     || {Name, Expected, Args} <- Cases
    ].

starts_with_test_() ->
    table("starts_with", starts_with, [
        {"true", true, [{beamtalk_string, <<"hello">>}, <<"hel">>]},
        {"false", false, [{beamtalk_string, <<"hello">>}, <<"world">>]},
        {"empty prefix", true, [{beamtalk_string, <<"hello">>}, <<>>]},
        {"full string", true, [{beamtalk_string, <<"hello">>}, <<"hello">>]},
        {"longer prefix", false, [{beamtalk_string, <<"hi">>}, <<"hello">>]}
    ]).

%%% ============================================================================
%%% ends_with/2
%%% ============================================================================

ends_with_test_() ->
    table("ends_with", ends_with, [
        {"true", true, [{beamtalk_string, <<"hello">>}, <<"llo">>]},
        {"false", false, [{beamtalk_string, <<"hello">>}, <<"world">>]},
        {"empty suffix", true, [{beamtalk_string, <<"hello">>}, <<>>]},
        {"full string", true, [{beamtalk_string, <<"hello">>}, <<"hello">>]},
        {"longer suffix", false, [{beamtalk_string, <<"hi">>}, <<"hello">>]}
    ]).

%%% ============================================================================
%%% index_of/2
%%% ============================================================================

index_of_found_test() ->
    ?assertEqual(1, beamtalk_string:index_of({beamtalk_string, <<"hello">>}, <<"h">>)).

index_of_middle_test() ->
    ?assertEqual(3, beamtalk_string:index_of({beamtalk_string, <<"hello">>}, <<"ll">>)).

index_of_not_found_test() ->
    ?assertEqual(nil, beamtalk_string:index_of({beamtalk_string, <<"hello">>}, <<"xyz">>)).

index_of_empty_substr_test() ->
    ?assertEqual(nil, beamtalk_string:index_of({beamtalk_string, <<"hello">>}, <<>>)).

index_of_utf8_test() ->
    %% "caf\x{E9}" (U+00E9) - 'f' is at grapheme position 3
    ?assertEqual(3, beamtalk_string:index_of({beamtalk_string, <<"caf\x{E9}"/utf8>>}, <<"f">>)).

%%% ============================================================================
%%% split_on/2
%%% ============================================================================

split_on_comma_test() ->
    ?assertEqual(
        [{beamtalk_string, <<"a">>}, {beamtalk_string, <<"b">>}, {beamtalk_string, <<"c">>}],
        beamtalk_string:split_on({beamtalk_string, <<"a,b,c">>}, <<",">>)
    ).

split_on_no_match_test() ->
    ?assertEqual(
        [{beamtalk_string, <<"hello">>}],
        beamtalk_string:split_on({beamtalk_string, <<"hello">>}, <<",">>)
    ).

split_on_multi_char_test() ->
    ?assertEqual(
        [{beamtalk_string, <<"a">>}, {beamtalk_string, <<"b">>}],
        beamtalk_string:split_on({beamtalk_string, <<"a::b">>}, <<"::">>)
    ).

split_on_empty_pattern_test() ->
    ?assertEqual(
        [{beamtalk_string, <<"hello">>}],
        beamtalk_string:split_on({beamtalk_string, <<"hello">>}, <<>>)
    ).

%%% ============================================================================
%%% repeat/2
%%% ============================================================================

repeat_test() ->
    ?assertEqual(
        {beamtalk_string, <<"abcabcabc">>}, beamtalk_string:repeat({beamtalk_string, <<"abc">>}, 3)
    ).

repeat_zero_test() ->
    ?assertEqual({beamtalk_string, <<>>}, beamtalk_string:repeat({beamtalk_string, <<"abc">>}, 0)).

repeat_negative_count_is_argument_error_test() ->
    %% BT-6390: a negative count is a bad argument, not "Expected a String".
    ?assertBtErrorHintContains(
        invalid_argument,
        'String',
        'repeat:',
        <<"negative">>,
        beamtalk_string:repeat({beamtalk_string, <<"a">>}, -1)
    ),
    ?assertBtErrorHintContains(
        invalid_argument,
        'String',
        'repeat:',
        <<"negative">>,
        beamtalk_string:repeat({beamtalk_string, <<"a">>}, -1)
    ).

repeat_non_integer_count_still_type_error_test() ->
    ?assertBtError(
        type_error, 'String', 'repeat:', beamtalk_string:repeat({beamtalk_string, <<"a">>}, <<"x">>)
    ).

repeat_one_test() ->
    ?assertEqual(
        {beamtalk_string, <<"abc">>}, beamtalk_string:repeat({beamtalk_string, <<"abc">>}, 1)
    ).

%%% ============================================================================
%%% as_charlist/1 (BT-4380: code points, not UTF-8 bytes)
%%% ============================================================================

as_charlist_ascii_test() ->
    ?assertEqual("hello", beamtalk_string:as_charlist({beamtalk_string, <<"hello">>})).

as_charlist_empty_test() ->
    ?assertEqual([], beamtalk_string:as_charlist({beamtalk_string, <<>>})).

as_charlist_code_points_test() ->
    %% One code point per character, matching the FFI proxy's coercion.
    ?assertEqual(
        [99, 97, 102, 233, 8364],
        beamtalk_string:as_charlist({beamtalk_string, <<"caf\x{E9}\x{20AC}"/utf8>>})
    ).

as_charlist_invalid_utf8_test() ->
    %% Only reachable via asStringUnchecked: no code-point reading exists.
    ?assertBtError(
        type_error,
        'String',
        asCharlist,
        beamtalk_string:as_charlist({beamtalk_string, <<255, 254>>})
    ).

%%% ============================================================================
%%% as_list/1
%%% ============================================================================

as_list_simple_test() ->
    ?assertEqual(
        [
            {beamtalk_string, <<"h">>},
            {beamtalk_string, <<"e">>},
            {beamtalk_string, <<"l">>},
            {beamtalk_string, <<"l">>},
            {beamtalk_string, <<"o">>}
        ],
        beamtalk_string:as_list({beamtalk_string, <<"hello">>})
    ).

as_list_empty_test() ->
    ?assertEqual([], beamtalk_string:as_list({beamtalk_string, <<>>})).

as_list_utf8_test() ->
    ?assertEqual(
        [
            {beamtalk_string, <<"c">>},
            {beamtalk_string, <<"a">>},
            {beamtalk_string, <<"f">>},
            {beamtalk_string, <<"\x{E9}"/utf8>>}
        ],
        beamtalk_string:as_list({beamtalk_string, <<"caf\x{E9}"/utf8>>})
    ).

%%% ============================================================================
%%% each/2
%%% ============================================================================

each_returns_nil_test() ->
    ?assertEqual(nil, beamtalk_string:each({beamtalk_string, <<"hi">>}, fun(_) -> ok end)).

each_calls_block_test() ->
    Ref = make_ref(),
    Self = self(),
    beamtalk_string:each({beamtalk_string, <<"ab">>}, fun(G) -> Self ! {Ref, G} end),
    ?assertEqual(
        {beamtalk_string, <<"a">>},
        receive
            {Ref, M1} -> M1
        after 100 -> timeout
        end
    ),
    ?assertEqual(
        {beamtalk_string, <<"b">>},
        receive
            {Ref, M2} -> M2
        after 100 -> timeout
        end
    ).

%%% ============================================================================
%%% collect/2
%%% ============================================================================

collect_uppercase_test() ->
    ?assertEqual(
        {beamtalk_string, <<"HI">>},
        beamtalk_string:collect(
            {beamtalk_string, <<"hi">>},
            fun({beamtalk_string, G}) ->
                beamtalk_primitive:string_from_binary(
                    unicode:characters_to_binary(string:uppercase(G))
                )
            end
        )
    ).

collect_identity_test() ->
    ?assertEqual(
        {beamtalk_string, <<"abc">>},
        beamtalk_string:collect({beamtalk_string, <<"abc">>}, fun(X) -> X end)
    ).

collect_empty_test() ->
    ?assertEqual(
        {beamtalk_string, <<>>}, beamtalk_string:collect({beamtalk_string, <<>>}, fun(X) -> X end)
    ).

%%% ============================================================================
%%% select/2
%%% ============================================================================

select_vowels_test() ->
    %% BT-4173: iteration yields tagged grapheme Strings.
    Vowels = [
        {beamtalk_string, <<"a">>},
        {beamtalk_string, <<"e">>},
        {beamtalk_string, <<"i">>},
        {beamtalk_string, <<"o">>},
        {beamtalk_string, <<"u">>}
    ],
    ?assertEqual(
        {beamtalk_string, <<"eoo">>},
        beamtalk_string:select(
            {beamtalk_string, <<"hello world">>},
            fun(G) -> lists:member(G, Vowels) end
        )
    ).

select_all_test() ->
    ?assertEqual(
        {beamtalk_string, <<"hi">>},
        beamtalk_string:select({beamtalk_string, <<"hi">>}, fun(_) -> true end)
    ).

select_none_test() ->
    ?assertEqual(
        {beamtalk_string, <<>>},
        beamtalk_string:select({beamtalk_string, <<"hi">>}, fun(_) -> false end)
    ).

%%% ============================================================================
%%% reject/2
%%% ============================================================================

reject_vowels_test() ->
    %% BT-4173: iteration yields tagged grapheme Strings.
    Vowels = [
        {beamtalk_string, <<"a">>},
        {beamtalk_string, <<"e">>},
        {beamtalk_string, <<"i">>},
        {beamtalk_string, <<"o">>},
        {beamtalk_string, <<"u">>}
    ],
    ?assertEqual(
        {beamtalk_string, <<"hll wrld">>},
        beamtalk_string:reject(
            {beamtalk_string, <<"hello world">>},
            fun(G) -> lists:member(G, Vowels) end
        )
    ).

reject_none_test() ->
    ?assertEqual(
        {beamtalk_string, <<"hi">>},
        beamtalk_string:reject({beamtalk_string, <<"hi">>}, fun(_) -> false end)
    ).

reject_all_test() ->
    ?assertEqual(
        {beamtalk_string, <<>>},
        beamtalk_string:reject({beamtalk_string, <<"hi">>}, fun(_) -> true end)
    ).

reject_empty_test() ->
    ?assertEqual(
        {beamtalk_string, <<>>}, beamtalk_string:reject({beamtalk_string, <<>>}, fun(_) -> true end)
    ).

%%% ============================================================================
%%% lines/1
%%% ============================================================================

lines_newline_test() ->
    ?assertEqual(
        [{beamtalk_string, <<"a">>}, {beamtalk_string, <<"b">>}, {beamtalk_string, <<"c">>}],
        beamtalk_string:lines({beamtalk_string, <<"a\nb\nc">>})
    ).

lines_crlf_test() ->
    ?assertEqual(
        [{beamtalk_string, <<"a">>}, {beamtalk_string, <<"b">>}],
        beamtalk_string:lines({beamtalk_string, <<"a\r\nb">>})
    ).

lines_mixed_test() ->
    ?assertEqual(
        [{beamtalk_string, <<"a">>}, {beamtalk_string, <<"b">>}, {beamtalk_string, <<"c">>}],
        beamtalk_string:lines({beamtalk_string, <<"a\r\nb\nc">>})
    ).

lines_single_test() ->
    ?assertEqual(
        [{beamtalk_string, <<"hello">>}],
        beamtalk_string:lines({beamtalk_string, <<"hello">>})
    ).

lines_empty_test() ->
    ?assertEqual(
        [{beamtalk_string, <<>>}],
        beamtalk_string:lines({beamtalk_string, <<>>})
    ).

%%% ============================================================================
%%% words/1
%%% ============================================================================

words_test_() ->
    table("words", words, [
        {"basic", [{beamtalk_string, <<"hello">>}, {beamtalk_string, <<"world">>}], [
            {beamtalk_string, <<"hello world">>}
        ]},
        {"extra spaces", [{beamtalk_string, <<"hello">>}, {beamtalk_string, <<"world">>}], [
            {beamtalk_string, <<"  hello   world  ">>}
        ]},
        {"tabs", [{beamtalk_string, <<"a">>}, {beamtalk_string, <<"b">>}], [
            {beamtalk_string, <<"a\tb">>}
        ]},
        {"single", [{beamtalk_string, <<"hello">>}], [{beamtalk_string, <<"hello">>}]},
        {"empty", [], [{beamtalk_string, <<>>}]}
    ]).

%%% ============================================================================
%%% take/2
%%% ============================================================================

take_test_() ->
    table("take", take, [
        {"basic", {beamtalk_string, <<"hel">>}, [{beamtalk_string, <<"hello">>}, 3]},
        {"more than length", {beamtalk_string, <<"hello">>}, [{beamtalk_string, <<"hello">>}, 10]},
        {"zero", {beamtalk_string, <<>>}, [{beamtalk_string, <<"hello">>}, 0]},
        {"negative", {beamtalk_string, <<>>}, [{beamtalk_string, <<"hello">>}, -1]},
        {"utf8", {beamtalk_string, unicode:characters_to_binary("h\x{E9}")}, [
            {beamtalk_string, unicode:characters_to_binary("h\x{E9}llo")}, 2
        ]}
    ]).

%%% ============================================================================
%%% drop/2
%%% ============================================================================

drop_test_() ->
    table("drop", drop, [
        {"basic", {beamtalk_string, <<"llo">>}, [{beamtalk_string, <<"hello">>}, 2]},
        {"more than length", {beamtalk_string, <<>>}, [{beamtalk_string, <<"hello">>}, 10]},
        {"zero", {beamtalk_string, <<"hello">>}, [{beamtalk_string, <<"hello">>}, 0]},
        {"negative", {beamtalk_string, <<"hello">>}, [{beamtalk_string, <<"hello">>}, -1]},
        {"utf8", {beamtalk_string, <<"llo">>}, [
            {beamtalk_string, unicode:characters_to_binary("h\x{E9}llo")}, 2
        ]}
    ]).

%%% ============================================================================
%%% is_blank/1
%%% ============================================================================

is_empty_test() ->
    ?assertEqual(true, beamtalk_string:is_empty({beamtalk_string, <<>>})),
    ?assertEqual(false, beamtalk_string:is_empty({beamtalk_string, <<"a">>})).

is_not_empty_test() ->
    ?assertEqual(false, beamtalk_string:is_not_empty({beamtalk_string, <<>>})),
    ?assertEqual(true, beamtalk_string:is_not_empty({beamtalk_string, <<"é"/utf8>>})).

is_blank_test_() ->
    table("is_blank", is_blank, [
        {"empty", true, [{beamtalk_string, <<>>}]},
        {"spaces", true, [{beamtalk_string, <<"   ">>}]},
        {"tab and newline", true, [{beamtalk_string, <<"\t\n">>}]},
        {"content", false, [{beamtalk_string, <<"hello">>}]},
        {"mixed", false, [{beamtalk_string, <<"  hi  ">>}]}
    ]).

%%% ============================================================================
%%% is_digit/1
%%% ============================================================================

is_digit_all_digits_test() ->
    ?assertEqual(true, beamtalk_string:is_digit({beamtalk_string, <<"12345">>})).

is_digit_mixed_test() ->
    ?assertEqual(false, beamtalk_string:is_digit({beamtalk_string, <<"12a">>})).

is_digit_empty_test() ->
    ?assertEqual(false, beamtalk_string:is_digit({beamtalk_string, <<>>})).

is_digit_alpha_test() ->
    ?assertEqual(false, beamtalk_string:is_digit({beamtalk_string, <<"abc">>})).

%%% ============================================================================
%%% is_alpha/1
%%% ============================================================================

is_alpha_lowercase_test() ->
    ?assertEqual(true, beamtalk_string:is_alpha({beamtalk_string, <<"hello">>})).

is_alpha_uppercase_test() ->
    ?assertEqual(true, beamtalk_string:is_alpha({beamtalk_string, <<"HELLO">>})).

is_alpha_mixed_case_test() ->
    ?assertEqual(true, beamtalk_string:is_alpha({beamtalk_string, <<"Hello">>})).

is_alpha_with_digits_test() ->
    ?assertEqual(false, beamtalk_string:is_alpha({beamtalk_string, <<"hello1">>})).

is_alpha_empty_test() ->
    ?assertEqual(false, beamtalk_string:is_alpha({beamtalk_string, <<>>})).

%%% ============================================================================
%%% from_code_point/1
%%% ============================================================================

from_code_point_test_() ->
    table("from_code_point", from_code_point, [
        {"ascii", {beamtalk_string, <<"A">>}, [65]},
        {"lowercase", {beamtalk_string, <<"z">>}, [122]},
        {"multibyte", {beamtalk_string, <<"\x{20AC}"/utf8>>}, [8364]},
        {"emoji", {beamtalk_string, <<"\x{1F600}"/utf8>>}, [128512]},
        {"zero", {beamtalk_string, <<0>>}, [0]}
    ]).

from_code_point_negative_raises_test() ->
    ?assertBtError(type_error, 'String', 'fromCodePoint:', beamtalk_string:from_code_point(-1)).

%%% ============================================================================
%%% from_code_points/1
%%% ============================================================================

from_code_points_ascii_list_test() ->
    ?assertEqual({beamtalk_string, <<"Hi">>}, beamtalk_string:from_code_points([72, 105])).

from_code_points_braces_test() ->
    ?assertEqual({beamtalk_string, <<"{}">>}, beamtalk_string:from_code_points([123, 125])).

from_code_points_empty_test() ->
    ?assertEqual({beamtalk_string, <<>>}, beamtalk_string:from_code_points([])).

from_code_points_multibyte_test() ->
    ?assertEqual(
        {beamtalk_string, <<"\x{20AC}\x{A3}"/utf8>>}, beamtalk_string:from_code_points([8364, 163])
    ).

from_code_points_non_integer_elements_raises_test() ->
    ?assertBtError(
        type_error,
        'String',
        'fromCodePoints:',
        beamtalk_string:from_code_points([65, <<"not_an_int">>, 97])
    ).

from_code_point_surrogate_raises_test() ->
    %% 0xD800 is a surrogate half -- not a valid Unicode scalar value.
    %% unicode:characters_to_binary/1 returns {error, <<>>, [55296]},
    %% triggering the inner type_error branch (lines 250-253).
    ?assertBtError(
        type_error, 'String', 'fromCodePoint:', beamtalk_string:from_code_point(16#D800)
    ).

from_code_points_surrogate_in_list_raises_test() ->
    %% [16#D800] passes the lists:all/2 guard (integer, >= 0) but
    %% unicode:characters_to_binary/1 fails on the surrogate codepoint,
    %% triggering the inner type_error branch (lines 274-279).
    ?assertBtError(
        type_error, 'String', 'fromCodePoints:', beamtalk_string:from_code_points([16#D800])
    ).

%%% ============================================================================
%%% join/1
%%% ============================================================================

join_basic_test() ->
    ?assertEqual(
        {beamtalk_string, <<"hello">>},
        beamtalk_string:join([
            {beamtalk_string, <<"he">>}, {beamtalk_string, <<"ll">>}, {beamtalk_string, <<"o">>}
        ])
    ).

join_empty_test() ->
    ?assertEqual({beamtalk_string, <<>>}, beamtalk_string:join([])).

join_single_test() ->
    ?assertEqual(
        {beamtalk_string, <<"abc">>}, beamtalk_string:join([{beamtalk_string, <<"abc">>}])
    ).

%%% ============================================================================
%%% from_iolist/1
%%% ============================================================================

from_iolist_binary_passthrough_test() ->
    %% Binary argument is returned as-is (line 306).
    ?assertEqual({beamtalk_string, <<"hello">>}, beamtalk_string:from_iolist(<<"hello">>)).

from_iolist_valid_utf8_bytes_test() ->
    %% [195, 169] = UTF-8 byte sequence for U+00E9 (e-acute).
    %% iolist_to_binary succeeds, unicode:characters_to_binary validates the
    %% bytes -- result is the same binary (lines 308-325).
    ?assertEqual({beamtalk_string, <<"\x{E9}"/utf8>>}, beamtalk_string:from_iolist([195, 169])).

from_iolist_charlist_ascii_test() ->
    %% [104, 105] = code points for "hi". iolist_to_binary succeeds and the
    %% resulting bytes are valid UTF-8, so the iolist path returns directly.
    ?assertEqual({beamtalk_string, <<"hi">>}, beamtalk_string:from_iolist([104, 105])).

from_iolist_invalid_utf8_falls_back_to_charlist_test() ->
    %% [233] = 0xE9. iolist_to_binary succeeds (single byte), but <<0xE9>> is
    %% not valid UTF-8 alone (incomplete sequence), so the impl falls back to
    %% treating the original list as a Unicode charlist: codepoint 233 = U+00E9
    %% (lines 325-344).
    ?assertEqual({beamtalk_string, <<"\x{E9}"/utf8>>}, beamtalk_string:from_iolist([233])).

from_iolist_large_codepoint_charlist_test() ->
    %% [8364] = U+20AC (euro sign). iolist_to_binary/1 raises badarg (8364 > 255), so
    %% the impl falls straight to the charlist path:
    %% unicode:characters_to_binary([8364]) -> U+20AC (lines 349-357).
    ?assertEqual({beamtalk_string, <<"\x{20AC}"/utf8>>}, beamtalk_string:from_iolist([8364])).

from_iolist_invalid_codepoint_raises_test() ->
    %% [16#D800] is a surrogate. iolist_to_binary raises badarg (>255), and the
    %% charlist fallback also fails (surrogate is not a valid Unicode scalar
    %% value), so a type_error is raised (lines 359-364).
    ?assertBtError(type_error, 'String', 'fromIolist:', beamtalk_string:from_iolist([16#D800])).

from_iolist_non_binary_non_list_raises_test() ->
    %% An integer is neither binary nor list -- type_error (lines 368-371).
    ?assertBtError(type_error, 'String', 'fromIolist:', beamtalk_string:from_iolist(42)).

%%% ============================================================================
%%% raise_not_string/2 — non-string receiver on two-arg functions
%%% ============================================================================

%% These tests pass an integer receiver (42) to two-argument String functions.
%% The catch-all clause delegates to raise_not_string, which emits a plain
%% type_error (generic clause) since 42 is not a binary.

includes_non_string_receiver_raises_test() ->
    ?assertBtError(
        type_error, 'String', 'includes:', beamtalk_string:includes(42, {beamtalk_string, <<"hi">>})
    ).

starts_with_non_string_receiver_raises_test() ->
    ?assertBtError(
        type_error,
        'String',
        'startsWith:',
        beamtalk_string:starts_with(42, {beamtalk_string, <<"hi">>})
    ).

ends_with_non_string_receiver_raises_test() ->
    ?assertBtError(
        type_error,
        'String',
        'endsWith:',
        beamtalk_string:ends_with(42, {beamtalk_string, <<"hi">>})
    ).

index_of_non_string_receiver_raises_test() ->
    ?assertBtError(
        type_error, 'String', 'indexOf:', beamtalk_string:index_of(42, {beamtalk_string, <<"hi">>})
    ).

split_non_string_receiver_raises_test() ->
    ?assertBtError(
        type_error, 'String', 'split:', beamtalk_string:split(42, {beamtalk_string, <<",">>})
    ).

%% BT-6249: a separator that is not valid UTF-8 would cut a multi-byte
%% character and leave a String that is not valid UTF-8, so it raises.
split_non_utf8_separator_raises_test() ->
    ?assertBtError(
        type_error,
        'String',
        'split:',
        beamtalk_string:split({beamtalk_string, <<195, 169>>}, <<169>>)
    ).

split_on_non_utf8_separator_raises_test() ->
    ?assertBtError(
        type_error,
        'String',
        'splitOn:',
        beamtalk_string:split_on({beamtalk_string, <<195, 169>>}, <<169>>)
    ).

split_valid_utf8_bare_binary_separator_test() ->
    ?assertEqual(
        [{beamtalk_string, <<"a">>}, {beamtalk_string, <<"b">>}],
        beamtalk_string:split({beamtalk_string, <<"a,b">>}, <<",">>)
    ).

split_on_non_string_receiver_raises_test() ->
    ?assertBtError(
        type_error, 'String', 'splitOn:', beamtalk_string:split_on(42, {beamtalk_string, <<",">>})
    ).

%%% ============================================================================
%%% Tagged receiver, bare-binary argument (`Binary`-declared arguments)
%%% ============================================================================

includes_tagged_receiver_bare_binary_arg_test() ->
    ?assert(beamtalk_string:includes({beamtalk_string, <<"hello">>}, <<"ell">>)).

starts_with_tagged_receiver_bare_binary_arg_test() ->
    ?assert(beamtalk_string:starts_with({beamtalk_string, <<"hello">>}, <<"hel">>)).

ends_with_tagged_receiver_bare_binary_arg_test() ->
    ?assert(beamtalk_string:ends_with({beamtalk_string, <<"hello">>}, <<"llo">>)).

index_of_tagged_receiver_bare_binary_arg_test() ->
    ?assertEqual(2, beamtalk_string:index_of({beamtalk_string, <<"hello">>}, <<"el">>)).

%%% ============================================================================
%%% split/2 — EUnit coverage (all existing tests use BUnit tagged strings)
%%% ============================================================================

split_bare_binary_separator_test() ->
    ?assertEqual(
        [{beamtalk_string, <<"a">>}, {beamtalk_string, <<"b">>}, {beamtalk_string, <<"c">>}],
        beamtalk_string:split({beamtalk_string, <<"a,b,c">>}, <<",">>)
    ).

split_tagged_receiver_bare_binary_sep_test() ->
    ?assertEqual(
        [{beamtalk_string, <<"a">>}, {beamtalk_string, <<"b">>}],
        beamtalk_string:split({beamtalk_string, <<"a-b">>}, <<"-">>)
    ).

%%% ============================================================================
%%% split_on/2 — tagged receiver, bare-binary separator
%%% ============================================================================

split_on_tagged_receiver_bare_binary_sep_test() ->
    ?assertEqual(
        [{beamtalk_string, <<"a">>}, {beamtalk_string, <<"b">>}],
        beamtalk_string:split_on({beamtalk_string, <<"a,b">>}, <<",">>)
    ).

%%% ============================================================================
%%% join/2 — non-list raises type_error
%%% ============================================================================

join_non_list_raises_type_error_test() ->
    ?assertBtError(type_error, 'String class', 'withAll:', beamtalk_string:join(42)).

%% BT-6377: `String class>>withAll:` declares `List | Binary`; a Binary (or a String)
%% is bytes or one string, not a list of Strings, so it still raises.
join_binary_raises_type_error_test() ->
    ?assertBtError(type_error, 'String class', 'withAll:', beamtalk_string:join(<<"abc">>)),
    ?assertBtError(
        type_error, 'String class', 'withAll:', beamtalk_string:join({beamtalk_string, <<"abc">>})
    ).

join_element_non_string_raises_type_error_test() ->
    ?assertBtError(
        type_error,
        'String class',
        'withAll:',
        beamtalk_string:join([{beamtalk_string, <<"a">>}, <<"b">>])
    ).

%%% ============================================================================
%%% from_iolist/1 — invalid UTF-8 binary (line 585-588)
%%% ============================================================================

from_iolist_bare_binary_invalid_utf8_raises_test() ->
    %% <<255, 254>> is not valid UTF-8; the binary path validates and raises.
    ?assertBtError(type_error, 'String', 'fromIolist:', beamtalk_string:from_iolist(<<255, 254>>)).

%%% ============================================================================
%%% BT-4761: byte-level fast paths agree with the grapheme paths
%%% ============================================================================

%% Oracles: the pre-BT-4761 grapheme implementations.
oracle_index_of(_Str, <<>>) ->
    nil;
oracle_index_of(Str, Sub) ->
    oracle_index_of(string:to_graphemes(Str), string:to_graphemes(Sub), 1).
oracle_index_of([], _, _) ->
    nil;
oracle_index_of(Gs, Sub, I) ->
    case lists:prefix(Sub, Gs) of
        true -> I;
        false -> oracle_index_of(tl(Gs), Sub, I + 1)
    end.

oracle_drop(Str, N) ->
    Gs = string:to_graphemes(Str),
    unicode:characters_to_binary(lists:nthtail(min(N, length(Gs)), Gs)).

oracle_take(Str, N) ->
    unicode:characters_to_binary(lists:sublist(string:to_graphemes(Str), N)).

%% Alphabet mixing ASCII, CR/LF, multi-byte, combining marks, ZWJ, emoji.
rand_str(Alphabet, Max) ->
    Len = rand:uniform(Max + 1) - 1,
    unicode:characters_to_binary(
        [lists:nth(rand:uniform(length(Alphabet)), Alphabet) || _ <- lists:seq(1, Len)]
    ).

ascii_alphabet() -> "abcab \t\n:/-0Z".
mixed_alphabet() ->
    "ab \r\n" ++ [16#E9, 16#301, 16#200D, 16#1F468, 16#1F469, 16#1F3FD, 16#4E2D, 16#1F44B].

fast_paths_property_test_() ->
    {timeout, 60, fun() ->
        _ = rand:seed(exsss, {4761, 4761, 4761}),
        [
            begin
                A =
                    case rand:uniform(2) of
                        1 -> ascii_alphabet();
                        2 -> mixed_alphabet()
                    end,
                Str = rand_str(A, 12),
                %% Substrings: sometimes sliced from Str (guaranteed hits), else random.
                Sub =
                    case rand:uniform(2) of
                        1 when byte_size(Str) > 0 ->
                            %% Slice by code point: may cut a grapheme, never a code point.
                            Cps = unicode:characters_to_list(Str),
                            P = rand:uniform(length(Cps)) - 1,
                            L = rand:uniform(length(Cps) - P),
                            unicode:characters_to_binary(lists:sublist(Cps, P + 1, L));
                        _ ->
                            rand_str(A, 3)
                    end,
                N = rand:uniform(16) - 3,
                ?assertEqual(
                    oracle_index_of(Str, Sub),
                    beamtalk_string:index_of({beamtalk_string, Str}, Sub),
                    {index_of, Str, Sub}
                ),
                ?assertEqual(
                    {beamtalk_string, oracle_drop(Str, max(N, 0))},
                    beamtalk_string:drop({beamtalk_string, Str}, N),
                    {drop, Str, N}
                ),
                ?assertEqual(
                    {beamtalk_string, oracle_take(Str, max(N, 0))},
                    beamtalk_string:take({beamtalk_string, Str}, N),
                    {take, Str, N}
                )
            end
         || _ <- lists:seq(1, 5000)
        ]
    end}.

fast_paths_edge_cases_test() ->
    %% CRLF is one grapheme: bare \n / \r never match inside it.
    ?assertEqual(nil, beamtalk_string:index_of({beamtalk_string, <<"a\r\nb">>}, <<"\n">>)),
    ?assertEqual(nil, beamtalk_string:index_of({beamtalk_string, <<"a\r\nb">>}, <<"\r">>)),
    ?assertEqual(2, beamtalk_string:index_of({beamtalk_string, <<"a\r\nb">>}, <<"\r\n">>)),
    ?assertEqual(3, beamtalk_string:index_of({beamtalk_string, <<"a\r\nb">>}, <<"b">>)),
    %% Combining mark right after a match joins the last matched grapheme.
    ?assertEqual(nil, beamtalk_string:index_of({beamtalk_string, <<"ae\x{301}"/utf8>>}, <<"ae">>)),
    %% ZWJ sequence stays one grapheme.
    Family = <<"\x{1F468}\x{200D}\x{1F469}"/utf8>>,
    ?assertEqual(
        {beamtalk_string, <<"b">>},
        beamtalk_string:drop({beamtalk_string, <<Family/binary, "b">>}, 1)
    ),
    ?assertEqual(
        {beamtalk_string, <<"ab">>}, beamtalk_string:drop({beamtalk_string, <<"a\r\nab">>}, 2)
    ),
    ?assertEqual(
        {beamtalk_string, <<"abc">>}, beamtalk_string:take({beamtalk_string, <<"abcdef">>}, 3)
    ),
    ?assertEqual(
        {beamtalk_string, <<"abcdef">>}, beamtalk_string:take({beamtalk_string, <<"abcdef">>}, 99)
    ).

%%% ===========================================================================
%%% byte_per_grapheme/1 word-at-a-time scan vs per-byte reference (BT-4773)
%%% ===========================================================================

%% The original per-byte definition, kept as the oracle.
bpg_reference(<<C, Rest/binary>>) when C < 128, C =/= $\r -> bpg_reference(Rest);
bpg_reference(<<>>) -> true;
bpg_reference(_) -> false.

bpg_check(Bin) ->
    ?assertEqual(bpg_reference(Bin), beamtalk_string:byte_per_grapheme(Bin), Bin).

byte_per_grapheme_ascii_lengths_test() ->
    [bpg_check(binary:copy(<<"a">>, N)) || N <- lists:seq(0, 17)],
    [bpg_check(binary:copy(<<0>>, N)) || N <- lists:seq(0, 17)],
    [bpg_check(binary:copy(<<127>>, N)) || N <- lists:seq(0, 17)].

byte_per_grapheme_cr_every_position_test() ->
    [
        bpg_check(bpg_put(binary:copy(<<"a">>, N), Pos, $\r))
     || N <- lists:seq(1, 17), Pos <- lists:seq(0, N - 1)
    ].

byte_per_grapheme_high_byte_every_position_test() ->
    [
        bpg_check(bpg_put(binary:copy(<<"a">>, N), Pos, B))
     || N <- lists:seq(1, 17), Pos <- lists:seq(0, N - 1), B <- [128, 129, 200, 255]
    ].

byte_per_grapheme_random_test() ->
    rand:seed(exsss, {4773, 1, 2}),
    [
        bpg_check(<<<<(bpg_rand_byte())>> || _ <- lists:seq(1, rand:uniform(18) - 1)>>)
     || _ <- lists:seq(1, 5000)
    ].

byte_per_grapheme_utf8_test() ->
    bpg_check(<<"héllo wörld"/utf8>>),
    bpg_check(<<"a\r\nb">>),
    bpg_check(<<"0123456789abcdef\r">>),
    bpg_check(<<"0123456789abcdef", 200>>).

bpg_put(Bin, Pos, Byte) ->
    <<Pre:Pos/binary, _, Post/binary>> = Bin,
    <<Pre/binary, Byte, Post/binary>>.

%% Mostly ASCII so the word fast path is exercised, with occasional CR / high bytes.
bpg_rand_byte() ->
    case rand:uniform(20) of
        1 -> $\r;
        2 -> 128 + rand:uniform(128) - 1;
        _ -> rand:uniform(127) - 1
    end.

%%% ============================================================================
%%% as_integer/1,2 and as_float/1 (BT-7102)
%%% ============================================================================

as_float_reads_every_decimal_number_test_() ->
    [
        ?_assert(Expected =:= beamtalk_string:as_float(string(Text)))
     || {Text, Expected} <- [
            {~"3.14", 3.14},
            {~"123", 123.0},
            {~"1e3", 1000.0},
            {~"-7", -7.0},
            {~"+7", 7.0},
            {~"1.5E-1", 0.15},
            {~"25e+2", 2500.0},
            {~"007", 7.0},
            {~"0", +0.0},
            {~"-0", -0.0},
            {~"1e-999", +0.0}
        ]
    ].

%% `binary_to_float/1` alone reads the last two.
as_float_rejects_other_text_test_() ->
    [
        ?_test(
            ?assertBtError(parse_error, 'String', asFloat, beamtalk_string:as_float(string(Text)))
        )
     || Text <- [
            ~"",
            ~" ",
            ~" 1.0",
            ~"1.0 ",
            ~"12a",
            ~"1.",
            ~".5",
            ~"+",
            ~"--1",
            ~"1e",
            ~"1e+",
            ~"1.0.0",
            ~"1_000",
            ~"16rFF",
            <<"१"/utf8>>,
            ~"1,5",
            <<"1.0", 0, "junk">>
        ]
    ].

as_float_out_of_range_says_so_test() ->
    #beamtalk_error{kind = Kind, hint = Hint} =
        raised(fun() -> beamtalk_string:as_float(string(~"1e999")) end),
    ?assertEqual(
        {parse_error, string(~"The number is outside the range of a Float")}, {Kind, Hint}
    ).

as_integer_test_() ->
    [
        ?_assertEqual(42, beamtalk_string:as_integer(string(~"42"))),
        ?_assertEqual(-42, beamtalk_string:as_integer(string(~"-42"))),
        ?_assertEqual(255, beamtalk_string:as_integer(string(~"fF"), 16))
    ] ++
        [
            ?_test(
                ?assertBtError(
                    parse_error, 'String', asInteger, beamtalk_string:as_integer(string(Text))
                )
            )
         || Text <- [~"", ~" 1", ~"1.0", ~"12a", ~"1e3"]
        ] ++
        [
            ?_test(
                ?assertBtError(
                    Kind,
                    'String',
                    'asIntegerRadix:',
                    beamtalk_string:as_integer(string(Text), Base)
                )
            )
         || {Kind, Text, Base} <- [
                {parse_error, ~"2", 2},
                {parse_error, ~"", 10},
                {invalid_argument, ~"1", 1},
                {invalid_argument, ~"1", 37}
            ]
        ].

%% The message names the text, and a long text does not flood it.
conversion_error_names_a_bounded_text_test() ->
    #beamtalk_error{message = Short} =
        raised(fun() -> beamtalk_string:as_integer(string(~"12a")) end),
    ?assertEqual(string(~"Cannot read \"12a\" as an Integer"), Short),
    Long = binary:copy(~"x", 100000),
    #beamtalk_error{message = {beamtalk_string, Cut}} =
        raised(fun() -> beamtalk_string:as_float(string(Long)) end),
    ?assert(byte_size(Cut) < 200).

string(Text) -> beamtalk_primitive:string_from_binary(Text).

raised(Fun) ->
    try Fun() of
        Value -> error({no_error, Value})
    catch
        error:#{error := Error} -> Error
    end.
