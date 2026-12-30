%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_property_tests).

%%% **DDD Context:** Runtime (BUnit property engine, ADR 0163)

-moduledoc """
EUnit tests for beamtalk_property, the ADR 0163 property engine (BT-6450).

- The guard test (`guard_*`): the first values for fixed seeds, pinned. A change
  to the PRNG, the seed derivation or a generator's choices fails here first. It
  runs on every OTP of the support window (`otp-window.yml`).
- Determinism: the same seed and options give the same result; a replay of a
  recorded sequence gives the same value.
- The choice source: replay past the end answers 0, so each generator's
  simplest value is its value at choice 0; an out-of-bound choice is invalid,
  except for `integer/0`'s magnitude, which clamps.
- The shrinker: the same-failure rule, the budget, the three passes of BT-6469
  (each from a fixed failing sequence that needs it), and the ten shrink
  targets of the phase 0 evidence (`docs/ADR/0163-property-tests-evidence.md`),
  which must reach their pre-registered value.
- The replay token: round trip, the ADR's example, and malformed tokens.
- The engine uses no `rand` and no process dictionary.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").

-define(P, beamtalk_property).

%%% ============================================================================
%%% Guard test: pinned values for fixed seeds
%%% ============================================================================

%% SplitMix64 from state 0: the published reference outputs.
guard_splitmix64_reference_test() ->
    ?assertEqual(
        [16#E220A8397B1DCDAF, 16#6E789E6AA1B965F4, 16#06C45D188009454F],
        splitmix(0, 3)
    ),
    ?assertEqual(
        [13679457532755275413, 2949826092126892291, 5139283748462763858],
        splitmix(42, 3)
    ).

guard_case_seed_test() ->
    ?assertEqual(
        401854467179553487,
        ?P:case_seed(0, <<"HPACKPropertyTest">>, <<"testTablesStayInStep">>, 1, 1)
    ),
    ?assertEqual(
        8087287805149190876,
        ?P:case_seed(0, <<"HPACKPropertyTest">>, <<"testTablesStayInStep">>, 1, 2)
    ),
    ?assertEqual(2655469522526245118, ?P:case_seed(7, <<"T">>, <<"t">>, 2, 3)),
    %% Atoms name the same property as their UTF-8 binaries.
    ?assertEqual(
        ?P:case_seed(0, <<"HPACKPropertyTest">>, <<"testTablesStayInStep">>, 1, 1),
        ?P:case_seed(0, 'HPACKPropertyTest', testTablesStayInStep, 1, 1)
    ).

guard_bounded_test() ->
    ?assertEqual([5, 1, 0, 5, 3, 2, 3, 3], bounded(6, 1, 8)),
    %% A bound above 2^64 draws two words per attempt.
    ?assertEqual(
        [3306028831865606054, 8731885537248441262, 5877680365737561287],
        bounded((1 bsl 64) + 1, 1, 3)
    ).

guard_generated_values_test() ->
    ?assertEqual(
        [76, 95, 1772, -57, 64862, 13683797636170401885, -106, -25645, 40, -8],
        ?P:sample(?P:integer(), 10, 0)
    ),
    ?assertEqual(
        [[0, -4, 0, 2], [-1, -3], [5, -3, 2], [0, -1, -4, 0], [], [4, 0]],
        ?P:sample(?P:list_of(?P:integer_range(-5, 5), 0, 4), 6, 1)
    ),
    ?assertEqual(
        [{false, c, x}, {false, c, x}, {true, c, x}, {true, a, 224}, {false, b, x}],
        ?P:sample(
            ?P:tuple([?P:boolean(), ?P:elements([a, b, c]), ?P:one_of([?P:byte(), ?P:constant(x)])]),
            5,
            2
        )
    ).

splitmix(S, N) ->
    {Xs, _} = lists:mapfoldl(fun(_, S0) -> ?P:splitmix64(S0) end, S, lists:seq(1, N)),
    Xs.

bounded(Bound, S, N) ->
    {Xs, _} = lists:mapfoldl(fun(_, S0) -> ?P:bounded(Bound, S0) end, S, lists:seq(1, N)),
    Xs.

%%% ============================================================================
%%% The PRNG and seeds
%%% ============================================================================

bounded_in_range_test() ->
    Xs = bounded(7, 99, 2000),
    ?assert(lists:all(fun(X) -> X >= 0 andalso X < 7 end, Xs)),
    ?assertEqual(lists:seq(0, 6), lists:usort(Xs)),
    ?assertEqual([0, 0, 0], bounded(1, 5, 3)).

case_seed_depends_on_every_part_test() ->
    Base = ?P:case_seed(0, <<"C">>, <<"s">>, 1, 1),
    Variants = [
        ?P:case_seed(1, <<"C">>, <<"s">>, 1, 1),
        ?P:case_seed(0, <<"D">>, <<"s">>, 1, 1),
        ?P:case_seed(0, <<"C">>, <<"t">>, 1, 1),
        ?P:case_seed(0, <<"C">>, <<"s">>, 2, 1),
        ?P:case_seed(0, <<"C">>, <<"s">>, 1, 2),
        %% The zero byte after each name keeps "Cs"/"" apart from "C"/"s".
        ?P:case_seed(0, <<"Cs">>, <<>>, 1, 1)
    ],
    ?assertEqual(length(Variants) + 1, length(lists:usort([Base | Variants]))).

%%% ============================================================================
%%% Determinism
%%% ============================================================================

check_is_deterministic_test() ->
    G = ?P:list_of(?P:integer(), 0, 10),
    Check = fun(L) -> lists:sum(L) < 1000 end,
    Opts = #{name => {<<"Det">>, <<"testSum">>, 1}},
    R1 = without_ms(?P:check(G, Check, Opts)),
    R2 = without_ms(?P:check(G, Check, Opts)),
    ?assertMatch(#{result := failed}, R1),
    ?assertEqual(R1, R2).

passing_check_is_deterministic_test() ->
    G = ?P:integer_range(0, 9),
    Seen = fun() ->
        Self = self(),
        Ref = make_ref(),
        Check = fun(X) ->
            Self ! {Ref, X},
            true
        end,
        #{result := passed, cases := 100} = ?P:check(G, Check, #{}),
        collect(Ref, [])
    end,
    ?assertEqual(Seen(), Seen()).

base_seed_changes_cases_test() ->
    G = ?P:integer(),
    Values = fun(Base) ->
        [V || I <- lists:seq(1, 20), {ok, V, _} <- [gen_case(G, Base, I)]]
    end,
    ?assertEqual(Values(0), Values(0)),
    ?assertNotEqual(Values(0), Values(1)).

replay_reproduces_value_test() ->
    G = ?P:tuple([
        ?P:list_of(?P:integer(), 0, 5), ?P:one_of([?P:boolean(), ?P:integer_range(-3, 3)])
    ]),
    lists:foreach(
        fun(I) ->
            {ok, V, Src} = gen_case(G, 0, I),
            Choices = ?P:source_choices(Src),
            {ok, V2, Src2} = ?P:generate(G, ?P:replay_source(Choices)),
            ?assertEqual(V, V2),
            ?assertEqual(Choices, ?P:source_choices(Src2))
        end,
        lists:seq(1, 50)
    ).

gen_case(G, Base, I) ->
    ?P:generate(G, ?P:fresh_source(?P:case_seed(Base, <<"C">>, <<"s">>, 1, I))).

collect(Ref, Acc) ->
    receive
        {Ref, X} -> collect(Ref, [X | Acc])
    after 0 -> lists:reverse(Acc)
    end.

without_ms(#{shrink := S} = R) -> R#{shrink := maps:remove(ms, S)};
without_ms(R) -> R.

%%% ============================================================================
%%% The choice source and the interpreter
%%% ============================================================================

simplest_at_choice_zero_test_() ->
    Cases = [
        {?P:integer(), 0},
        {?P:integer_range(3, 9), 3},
        {?P:integer_range(-9, -3), -3},
        {?P:integer_range(-5, 5), 0},
        {?P:boolean(), false},
        {?P:byte(), 0},
        {?P:constant(k), k},
        {?P:elements([a, b]), a},
        {?P:elements({a, b}), a},
        {?P:one_of([?P:integer_range(4, 5), ?P:boolean()]), 4},
        {?P:list_of(?P:integer(), 0, 5), []},
        {?P:list_of(?P:integer_range(1, 2), 2, 5), [1, 1]},
        {?P:tuple([?P:boolean(), ?P:integer()]), {false, 0}},
        {?P:map(?P:integer_range(1, 3), fun(X) -> X * 10 end), 10},
        {?P:bind(?P:integer_range(2, 3), fun(N) -> ?P:list_of(?P:constant(N), N, N) end), [2, 2]},
        {?P:filter(?P:integer_range(0, 9), fun(X) -> X < 5 end), 0}
    ],
    [?_assertMatch({ok, Want, _}, ?P:generate(G, ?P:replay_source([]))) || {G, Want} <- Cases].

replay_past_end_answers_zero_test() ->
    {ok, V, Src} = ?P:generate(?P:list_of(?P:integer_range(0, 9), 0, 5), ?P:replay_source([1, 7])),
    ?assertEqual([7], V),
    ?assertEqual([1, 7, 0], ?P:source_choices(Src)).

integer_magnitude_then_sign_test() ->
    %% Size class 0 (up to 2^7), magnitude 5, sign 1 (negative).
    ?assertMatch({ok, -5, _}, ?P:generate(?P:integer(), ?P:replay_source([0, 5, 1]))),
    ?assertMatch({ok, 5, _}, ?P:generate(?P:integer(), ?P:replay_source([0, 5, 0]))),
    %% Magnitude 0 draws no sign.
    {ok, 0, Src} = ?P:generate(?P:integer(), ?P:replay_source([0, 0, 1])),
    ?assertEqual([0, 0], ?P:source_choices(Src)).

integer_magnitude_clamps_to_smaller_class_test() ->
    %% Magnitude 1000 was drawn in a larger class; in class 0 it clamps to 128.
    {ok, V, Src} = ?P:generate(?P:integer(), ?P:replay_source([0, 1000, 0])),
    ?assertEqual(128, V),
    ?assertEqual([0, 128, 0], ?P:source_choices(Src)).

integer_range_signs_stay_in_range_test() ->
    G = ?P:integer_range(-3, 10),
    %% Magnitude 7 cannot be negative here, so no sign is drawn.
    {ok, 7, Src} = ?P:generate(G, ?P:replay_source([7, 1])),
    ?assertEqual([7], ?P:source_choices(Src)),
    ?assertMatch({ok, -2, _}, ?P:generate(G, ?P:replay_source([2, 1]))),
    Values = [V || I <- lists:seq(1, 300), {ok, V, _} <- [gen_case(G, 0, I)]],
    ?assert(lists:all(fun(V) -> V >= -3 andalso V =< 10 end, Values)),
    ?assertEqual(lists:seq(-3, 10), lists:usort(Values)).

out_of_bound_choice_is_invalid_test() ->
    ?assertMatch(
        {discard, invalid_choice, _}, ?P:generate(?P:integer_range(0, 3), ?P:replay_source([4]))
    ),
    ?assertMatch(
        {discard, invalid_choice, _}, ?P:generate(?P:elements([a, b]), ?P:replay_source([2]))
    ).

overrun_is_discarded_test() ->
    G = ?P:list_of(?P:boolean(), 25000, 25000),
    ?assertMatch({discard, overrun, _}, ?P:generate(G, ?P:fresh_source(1))).

filter_discards_after_three_attempts_test() ->
    G = ?P:filter(?P:integer_range(1, 9), fun(_) -> false end),
    {discard, filter, Src} = ?P:generate(G, ?P:replay_source([])),
    ?assertEqual([0, 0, 0], ?P:source_choices(Src)),
    %% The second attempt draws afresh and is accepted.
    ?assertMatch(
        {ok, 4, _},
        ?P:generate(
            ?P:filter(?P:integer_range(1, 9), fun(X) -> X > 3 end), ?P:replay_source([0, 3])
        )
    ).

spans_recorded_for_list_elements_test() ->
    G = ?P:list_of(?P:integer_range(0, 9), 0, 5),
    {ok, [3, 4], Src} = ?P:generate(G, ?P:replay_source([1, 3, 1, 4, 0])),
    Spans = lists:sort(?P:source_spans(Src)),
    %% Each element's span starts at its flag; each value has its own span;
    %% the whole list has one.
    ?assert(lists:member({0, 2}, Spans)),
    ?assert(lists:member({2, 4}, Spans)),
    ?assert(lists:member({1, 2}, Spans)),
    ?assert(lists:member({0, 5}, Spans)).

constructors_reject_bad_arguments_test() ->
    ?assertBtError(invalid_argument, 'Arbitrary', 'integerFrom:to:', ?P:integer_range(5, 1)),
    ?assertBtError(invalid_argument, 'Arbitrary', 'elements:', ?P:elements([])),
    ?assertBtError(invalid_argument, 'Arbitrary', 'elements:', ?P:elements({})),
    ?assertBtError(invalid_argument, 'Arbitrary', 'oneOf:', ?P:one_of({})),
    ?assertBtError(invalid_argument, 'Arbitrary', 'frequency:', ?P:frequency([])),
    ?assertBtError(invalid_argument, 'Arbitrary', 'frequency:', ?P:frequency([{0, ?P:byte()}])),
    ?assertBtError(type_error, 'Arbitrary', 'frequency:', ?P:frequency([{1, not_a_generator}])),
    ?assertBtError(type_error, 'Arbitrary', 'frequency:', ?P:frequency([not_a_pair])),
    ?assertBtError(
        invalid_argument, 'Arbitrary', 'listOf:minSize:maxSize:', ?P:list_of(?P:boolean(), 3, 2)
    ),
    ?assertBtError(invalid_argument, 'Arbitrary', 'binaryMaxSize:', ?P:binaryMaxSize(-1)),
    ?assertBtError(invalid_argument, 'Arbitrary', 'stringMaxSize:', ?P:stringMaxSize(-1)),
    ?assertBtError(invalid_argument, 'Arbitrary', 'asciiStringMaxSize:', ?P:asciiStringMaxSize(-1)),
    ?assertBtError(invalid_argument, 'Arbitrary', 'dictionaryOf:to:maxSize:', dictionary_neg()),
    ?assertBtError(type_error, 'Arbitrary', 'map:', ?P:map(?P:boolean(), not_a_fun)),
    ?assertBtError(type_error, 'Arbitrary', 'map:', ?P:map(?P:boolean(), fun() -> ok end)),
    ?assertBtError(type_error, 'Arbitrary', 'bind:', ?P:bind(?P:boolean(), 3)),
    ?assertBtError(type_error, 'Arbitrary', 'filter:', ?P:filter(?P:boolean(), 3)),
    ?assertBtError(type_error, 'Arbitrary class', 'recursive:base:', ?P:recursive(3, ?P:byte())),
    ?assertBtError(type_error, 'Arbitrary class', 'integerFrom:to:', ?P:integer_range(1, nil)),
    ?assertBtError(type_error, 'Arbitrary class', 'integerFrom:to:', ?P:integer_range(nil, 1)),
    ?assertBtError(type_error, 'Arbitrary class', 'listOf:maxSize:', ?P:listOf(?P:byte(), nil)),
    ?assertBtError(
        type_error, 'Arbitrary class', 'listOf:minSize:maxSize:', ?P:listOf(?P:byte(), a, 3)
    ).

dictionary_neg() ->
    ?P:dictionaryOf(?P:byte(), ?P:boolean(), -1).

constructors_reject_non_generators_test() ->
    ?assertBtError(type_error, 'Arbitrary', 'oneOf:', ?P:one_of([42])),
    ?assertBtError(type_error, 'Arbitrary class', 'oneOf:', ?P:one_of(42)),
    ?assertBtError(type_error, 'Arbitrary', 'tuple:', ?P:tuple([?P:byte(), nope])),
    ?assertBtError(
        type_error, 'Arbitrary class', 'listOf:minSize:maxSize:', ?P:list_of(42, 0, 1)
    ),
    ?assertBtError(
        type_error, 'Arbitrary class', 'dictionaryOf:to:maxSize:', ?P:dictionaryOf(1, ?P:byte(), 2)
    ),
    ?assertBtError(
        type_error, 'Arbitrary class', 'dictionaryOf:to:maxSize:', ?P:dictionaryOf(?P:byte(), 1, 2)
    ),
    ?assertBtError(
        type_error, 'Arbitrary class', 'recursive:base:', ?P:recursive(fun(G) -> G end, 42)
    ),
    ?assertBtError(type_error, 'Arbitrary class', 'splitsOf:', ?P:splitsOf(42)),
    %% A String is a tagged tuple, not a sequence.
    ?assertBtError(
        type_error, 'Arbitrary class', 'elements:', ?P:elements({beamtalk_string, <<"ab">>})
    ).

sample_rejects_bad_arguments_test() ->
    ?assertBtError(invalid_argument, 'Arbitrary', 'sample:seed:', ?P:sample(?P:byte(), -1, 0)),
    ?assertBtError(invalid_argument, 'Arbitrary', 'sample:seed:', ?P:sample(?P:byte(), 1, -1)),
    ?assertBtError(type_error, 'Arbitrary', 'sample:seed:', ?P:sample(?P:byte(), 1, x)),
    ?assertBtError(type_error, 'Arbitrary', 'sample:seed:', ?P:sample(?P:byte(), x, 1)),
    Never = ?P:filter(?P:byte(), fun(_) -> false end),
    ?assertBtError(invalid_argument, 'Arbitrary', 'sample:seed:', ?P:sample(Never, 3, 1)).

bind_block_must_answer_a_generator_test() ->
    G = ?P:bind(?P:byte(), fun(_) -> not_a_generator end),
    #{outcome := {fail, #{kind := raised, error := type_error}}} =
        ?P:evaluate(G, fun(_) -> true end, ?P:fresh_source(1)).

generator_is_a_tagged_value_test() ->
    G = ?P:integer(),
    ?assert(?P:is_arbitrary(G)),
    ?assertMatch(#{?BT_CLASS_TAG_KEY := 'Arbitrary'}, G),
    ?assertNot(?P:is_arbitrary(42)),
    ?assertNot(?P:is_arbitrary(#{?BT_CLASS_TAG_KEY => 'Other', description => {integer}})).

%%% ============================================================================
%%% The core generators: the simplest value at choice 0, and the shape of each
%%% ============================================================================

%% Every generator's simplest value is the one an all-zero (or empty) choice
%% sequence makes.
simplest_value_test_() ->
    Simplest = fun(G) ->
        #{value := V, outcome := pass} = ?P:replay(G, fun(_) -> true end, []),
        V
    end,
    Cases = [
        {"integer", ?P:integer(), 0},
        {"integerFrom: spanning 0", ?P:integer_range(-5, 5), 0},
        {"integerFrom: above 0", ?P:integer_range(3, 9), 3},
        {"integerFrom: below 0", ?P:integer_range(-9, -3), -3},
        {"boolean", ?P:boolean(), false},
        {"byte", ?P:byte(), 0},
        {"float", ?P:float(), 0.0},
        {"binary", ?P:binary(), <<>>},
        {"binaryMaxSize:", ?P:binaryMaxSize(8), <<>>},
        {"string", ?P:string(), {beamtalk_string, <<>>}},
        {"stringMaxSize:", ?P:stringMaxSize(8), {beamtalk_string, <<>>}},
        {"asciiString", ?P:asciiString(), {beamtalk_string, <<>>}},
        {"asciiStringMaxSize:", ?P:asciiStringMaxSize(8), {beamtalk_string, <<>>}},
        {"constant:", ?P:constant(x), x},
        {"elements:", ?P:elements([a, b]), a},
        {"oneOf:", ?P:one_of([?P:constant(first), ?P:constant(second)]), first},
        {"frequency:", ?P:frequency([{1, ?P:constant(first)}, {5, ?P:constant(second)}]), first},
        {"listOf:", ?P:listOf(?P:byte()), []},
        {"listOf:maxSize:", ?P:listOf(?P:byte(), 3), []},
        {"listOf:minSize:maxSize:", ?P:list_of(?P:byte(), 2, 3), [0, 0]},
        {"tuple:", ?P:tuple([?P:boolean(), ?P:byte()]), {false, 0}},
        {"dictionaryOf:to:maxSize:", ?P:dictionaryOf(?P:byte(), ?P:boolean(), 3), #{}},
        {"recursive:base:", ?P:recursive(fun(Inner) -> ?P:listOf(Inner, 2) end, ?P:constant(leaf)),
            leaf},
        {"splitsOf:", ?P:splitsOf(<<1, 2, 3>>), [<<1, 2, 3>>]},
        {"splitsOf: a short binary", ?P:splitsOf(<<1>>), [<<1>>]},
        {"map:", ?P:map(?P:byte(), fun(N) -> N + 1 end), 1},
        {"bind:", ?P:bind(?P:byte(), fun(N) -> ?P:constant({n, N}) end), {n, 0}},
        {"filter:", ?P:filter(?P:byte(), fun(N) -> N =:= 0 end), 0}
    ],
    [{Name, ?_assertEqual(Expected, Simplest(G))} || {Name, G, Expected} <- Cases].

float_values_are_finite_and_cover_the_special_cases_test() ->
    Floats = ?P:sample(?P:float(), 2000, 3),
    ?assert(lists:all(fun erlang:is_float/1, Floats)),
    %% Whole numbers and fractions both appear, and both signs.
    ?assert(
        lists:any(fun(F) -> F =:= float(trunc(F)) andalso (F > 0.0 orelse F < 0.0) end, Floats)
    ),
    ?assert(lists:any(fun(F) -> F =/= float(trunc(F)) end, Floats)),
    ?assert(lists:any(fun(F) -> F < 0 end, Floats)),
    %% Choice 0 for the sign, 1 for the sign bit: the zeros are -0.0 and 0.0.
    #{value := Neg} = ?P:replay(?P:float(), fun(_) -> true end, [0, 0, 0, 1]),
    ?assertEqual(<<1:1, 0:63>>, <<Neg/float>>),
    #{value := Pos} = ?P:replay(?P:float(), fun(_) -> true end, []),
    ?assertEqual(<<0:64>>, <<Pos/float>>).

float_choices_order_whole_numbers_then_fractions_test() ->
    Replay = fun(Choices) ->
        #{value := V} = ?P:replay(?P:float(), fun(_) -> true end, Choices),
        V
    end,
    %% Kind 0 (whole), class 0, magnitude M.
    ?assertEqual([1.0, 2.0, 3.0], [Replay([0, 0, M]) || M <- [1, 2, 3]]),
    %% Kind 1 (general): exponent class 0, magnitude 1, sign 1 (negative),
    %% 0 mantissa bits: 2^-1; one bit set: 1.5 * 2^-1.
    ?assertEqual(0.5, Replay([1, 0, 1, 1, 0, 0])),
    ?assertEqual(0.75, Replay([1, 0, 1, 1, 1, 1])),
    ?assertEqual(-0.5, Replay([1, 0, 1, 1, 0, 0, 1])),
    %% A smaller size class clamps the magnitude into it: class 0 holds up to
    %% 2^7, class 12 up to 2^16.
    ?assertEqual(128.0, Replay([0, 0, 256])),
    ?assertEqual(256.0, Replay([0, 12, 256])).

string_values_are_valid_utf8_test() ->
    Strings = ?P:sample(?P:stringMaxSize(12), 300, 5),
    Bins = [B || {beamtalk_string, B} <- Strings],
    ?assertEqual(300, length(Bins)),
    ?assert(lists:all(fun(B) -> unicode:characters_to_binary(B, utf8, utf8) =:= B end, Bins)),
    ?assert(lists:all(fun(B) -> length(unicode:characters_to_list(B)) =< 12 end, Bins)),
    %% Mostly ASCII, with some multi-byte characters.
    ?assert(lists:any(fun(B) -> B =/= <<>> andalso byte_size(B) > string:length(B) end, Bins)),
    ?assert(lists:any(fun(B) -> B =/= <<>> andalso byte_size(B) =:= string:length(B) end, Bins)).

ascii_string_values_are_printable_ascii_test() ->
    Strings = ?P:sample(?P:asciiStringMaxSize(10), 200, 6),
    Chars = lists:append([binary_to_list(B) || {beamtalk_string, B} <- Strings]),
    ?assertNotEqual([], Chars),
    ?assert(lists:all(fun(C) -> C >= 32 andalso C =< 126 end, Chars)),
    ?assert(lists:all(fun({beamtalk_string, B}) -> byte_size(B) =< 10 end, Strings)),
    %% The simplest character is a letter, not a space.
    #{value := {beamtalk_string, <<"aa">>}} =
        ?P:replay(?P:asciiStringMaxSize(4), fun(_) -> true end, [1, 0, 1, 0, 0]).

binary_values_respect_the_size_test() ->
    Bins = ?P:sample(?P:binaryMaxSize(5), 200, 8),
    ?assert(lists:all(fun(B) -> is_binary(B) andalso byte_size(B) =< 5 end, Bins)),
    ?assert(lists:any(fun(B) -> byte_size(B) =:= 5 end, Bins)),
    ?assertEqual([<<>>], lists:usort([B || B <- ?P:sample(?P:binaryMaxSize(0), 5, 1)])).

frequency_follows_the_weights_test() ->
    G = ?P:frequency([{1, ?P:constant(rare)}, {9, ?P:constant(common)}]),
    Values = ?P:sample(G, 2000, 4),
    Rare = length([V || V <- Values, V =:= rare]),
    ?assert(Rare > 100 andalso Rare < 300),
    ?assertEqual([common, rare], lists:usort(Values)).

dictionary_values_are_maps_with_generated_keys_and_values_test() ->
    G = ?P:dictionaryOf(?P:integer_range(0, 4), ?P:boolean(), 6),
    Maps = ?P:sample(G, 100, 2),
    ?assert(lists:all(fun(M) -> is_map(M) andalso map_size(M) =< 5 end, Maps)),
    ?assert(
        lists:all(
            fun(M) ->
                lists:all(
                    fun({K, V}) -> K >= 0 andalso K =< 4 andalso is_boolean(V) end,
                    maps:to_list(M)
                )
            end,
            Maps
        )
    ),
    ?assert(lists:any(fun(M) -> map_size(M) >= 2 end, Maps)).

recursive_depth_is_bounded_test() ->
    Depth = fun
        D(L) when is_list(L) -> 1 + lists:max([0 | [D(X) || X <- L]]);
        D(_) -> 0
    end,
    G = ?P:recursive(fun(Inner) -> ?P:list_of(Inner, 1, 3) end, ?P:constant(leaf)),
    Depths = [Depth(V) || V <- ?P:sample(G, 300, 9)],
    %% Four levels of lists at most, and the base (depth 0) is reached too.
    ?assert(lists:max(Depths) =< 4),
    ?assert(lists:max(Depths) >= 3),
    ?assert(lists:member(0, Depths)).

recursive_block_receives_a_generator_test() ->
    G = ?P:recursive(
        fun(Inner) ->
            true = ?P:is_arbitrary(Inner),
            ?P:map(Inner, fun(V) -> {wrapped, V} end)
        end,
        ?P:constant(leaf)
    ),
    Values = ?P:sample(G, 50, 1),
    ?assert(lists:member(leaf, Values)),
    ?assert(lists:any(fun(V) -> V =/= leaf end, Values)).

splits_join_back_into_the_argument_test() ->
    Bin = list_to_binary(lists:seq(1, 40)),
    Splits = ?P:sample(?P:splitsOf(Bin), 200, 3),
    ?assert(lists:all(fun(Parts) -> iolist_to_binary(Parts) =:= Bin end, Splits)),
    ?assert(lists:all(fun(Parts) -> lists:all(fun(P) -> P =/= <<>> end, Parts) end, Splits)),
    ?assert(lists:any(fun(Parts) -> length(Parts) >= 3 end, Splits)),
    %% A cut-free sequence is one piece; a cut at 1 splits off the first byte.
    #{value := [Bin]} = ?P:replay(?P:splitsOf(Bin), fun(_) -> true end, [0]),
    #{value := [<<1>>, Rest]} = ?P:replay(?P:splitsOf(Bin), fun(_) -> true end, [1, 0, 1, 0, 0]),
    ?assertEqual(Bin, <<1, Rest/binary>>).

splits_of_a_long_binary_cut_at_most_256_times_test() ->
    Bin = binary:copy(<<7>>, 5000),
    Parts = ?P:sample(?P:splitsOf(Bin), 20, 1),
    ?assert(lists:all(fun(Ps) -> length(Ps) =< 257 end, Parts)).

frequency_with_a_huge_weight_still_shrinks_test() ->
    %% A weight of 2^64 on the failing second pair: its draw is about 2^63,
    %% which the shrinker must not enumerate.
    G = ?P:frequency([{1, ?P:constant(a)}, {1 bsl 64, ?P:constant(b)}]),
    R = ?P:check(G, fun(V) -> V =/= b end, #{base_seed => 1}),
    ?assertMatch(#{result := failed, shrunk := #{value := b}}, R).

frequency_shrinks_to_an_earlier_alternative_test() ->
    %% The property fails for every alternative but the first, so the shrunk
    %% case is the earliest failing alternative, not the one the seed picked.
    G = ?P:frequency([{1, ?P:constant(a)}, {5, ?P:constant(b)}, {100, ?P:constant(c)}]),
    R = ?P:check(G, fun(V) -> V =:= a end, #{base_seed => 3}),
    ?assertMatch(#{result := failed, shrunk := #{value := b}}, R),
    %% With very large weights the switch stays inside the budget: it tries each
    %% earlier alternative's start offset, not every lower draw.
    Huge = ?P:frequency([
        {1, ?P:constant(a)}, {1 bsl 40, ?P:constant(b)}, {1 bsl 62, ?P:constant(c)}
    ]),
    R2 = ?P:check(Huge, fun(V) -> V =:= a end, #{base_seed => 5}),
    ?assertMatch(#{result := failed, shrunk := #{value := b}}, R2),
    #{shrink := #{evaluations := Evals, stopped := Stopped}} = R2,
    ?assert(Evals < 20000),
    ?assertEqual(fixpoint, Stopped).

sequence_arguments_accept_only_lists_and_plain_tuples_test() ->
    %% An object reference and a supervisor are tuples too, but not sequences.
    Object = {beamtalk_object, 'Foo', foo, self()},
    Supervisor = {beamtalk_supervisor, a, b, c},
    ?assertBtError(type_error, 'Arbitrary class', 'oneOf:', ?P:one_of(Object)),
    ?assertBtError(type_error, 'Arbitrary class', 'oneOf:', ?P:one_of(Supervisor)),
    ?assertBtError(type_error, 'Arbitrary class', 'elements:', ?P:elements(Object)),
    ?assertBtError(type_error, 'Arbitrary class', 'frequency:', ?P:frequency(Supervisor)),
    %% A List, a Tuple and the empty Tuple still are.
    ?assert(?P:is_arbitrary(?P:one_of({?P:byte(), ?P:boolean()}))),
    ?assert(?P:is_arbitrary(?P:elements({a, b}))),
    ?assertBtError(invalid_argument, 'Arbitrary', 'oneOf:', ?P:one_of({})).

block_arity_error_names_both_counts_test() ->
    Two = fun(_, _) -> ok end,
    lists:foreach(
        fun({Class, Selector, Call}) ->
            #{
                error := #beamtalk_error{
                    kind = type_error, class = C, selector = S, message = {_, M}
                }
            } =
                catch_bt_error(Call),
            ?assertEqual({Class, Selector}, {C, S}),
            ?assertMatch({_, _}, binary:match(M, <<"1 argument">>)),
            ?assertMatch({_, _}, binary:match(M, <<"2 arguments">>))
        end,
        [
            {'Arbitrary', 'map:', fun() -> ?P:map(?P:byte(), Two) end},
            {'Arbitrary', 'bind:', fun() -> ?P:bind(?P:byte(), Two) end},
            {'Arbitrary', 'filter:', fun() -> ?P:filter(?P:byte(), Two) end},
            {'Arbitrary class', 'recursive:base:', fun() -> ?P:recursive(Two, ?P:byte()) end}
        ]
    ),
    %% Something that is not a block keeps the plain type error.
    #{error := #beamtalk_error{message = {_, M2}}} =
        catch_bt_error(fun() -> ?P:map(?P:byte(), 42) end),
    ?assertEqual(nomatch, binary:match(M2, <<"argument">>)).

catch_bt_error(Fun) ->
    try
        Fun(),
        no_error
    catch
        error:Error -> Error
    end.

%%% ============================================================================
%%% Isolated evaluation: the caller is killed; a late result (BT-6487)
%%% ============================================================================

caller_killed_leaves_no_worker_test() ->
    Test = self(),
    Name = beamtalk_property_tests_worker,
    Caller = spawn(fun() ->
        Check = fun(_) ->
            register(Name, self()),
            Test ! {worker, self()},
            %% sleep: the worker hangs until the caller's death takes it down
            timer:sleep(infinity)
        end,
        evaluate_isolated(?P:byte(), Check, 60000)
    end),
    Worker =
        receive
            {worker, W} -> W
        after 5000 -> error(worker_did_not_start)
        end,
    ?assertEqual(Worker, whereis(Name)),
    WMon = monitor(process, Worker),
    exit(Caller, kill),
    receive
        {'DOWN', WMon, process, Worker, _} -> ok
    after 5000 -> error(worker_outlived_its_caller)
    end,
    ?assertEqual(undefined, whereis(Name)).

timed_out_worker_leaves_nothing_for_the_next_case_test() ->
    %% A check that hangs past its limit is killed. The next case, whose check
    %% answers `false`, fails on its own answer: it is not given a stale one.
    Test = self(),
    Hang = fun(_) ->
        Test ! {hung, self()},
        %% sleep: the worker hangs until the limit kills it
        timer:sleep(infinity)
    end,
    #{outcome := {fail, #{kind := timeout, phase := check}}} =
        evaluate_isolated(?P:byte(), Hang, 500),
    Worker =
        receive
            {hung, W} -> W
        after 5000 -> error(worker_did_not_start)
        end,
    ?assertNot(is_process_alive(Worker)),
    ?assertMatch(
        #{outcome := {fail, #{kind := false}}},
        evaluate_isolated(?P:byte(), fun(_) -> false end, 5000)
    ),
    ?assertEqual([], flush_mailbox()).

%% A normal pass: the worker's answer is the result, and the teardown leaves
%% nothing in the mailbox.
a_passing_evaluation_leaves_an_empty_mailbox_test() ->
    Check = fun(_) -> true end,
    ?assertMatch(#{outcome := pass}, evaluate_isolated(?P:byte(), Check, 5000)),
    ?assertEqual([], flush_mailbox()).

%% BT-6930: what a case leaves running gets the group leader the case's mark
%% replaced. The mark still forwards a write sent to it after the release, then
%% ends.
released_case_hands_its_processes_back_test() ->
    with_mark_idle(fun() ->
        Parent = self(),
        Check = fun(_) ->
            Left = spawn(fun wait_for_stop/0),
            Parent ! {left, Left},
            true
        end,
        #{case_mark := Mark} = Evaluation = evaluate_isolated(?P:byte(), Check, 5000),
        Left =
            receive
                {left, Pid} -> Pid
            end,
        ?assertEqual({group_leader, Mark}, process_info(Left, group_leader)),
        MarkRef = monitor(process, Mark),
        ok = ?P:after_case(Evaluation, undefined),
        ?assertEqual({group_leader, group_leader()}, process_info(Left, group_leader)),
        ?assertEqual(ok, io:put_chars(Mark, <<>>)),
        receive
            {'DOWN', MarkRef, process, Mark, Reason} -> ?assertEqual(normal, Reason)
        end,
        Left ! stop
    end).

%% BT-7468: the cases of a property share one mark. Its release scans all
%% processes of the node, which cost more than the cases when each had its own.
%% What a case leaves is handed back when the property ends.
cases_of_a_property_share_one_mark_test() ->
    Parent = self(),
    Check = fun(_) ->
        Parent ! {left, group_leader(), spawn(fun wait_for_stop/0)},
        true
    end,
    #{result := passed} = ?P:check(?P:byte(), Check, #{cases => 5, case_limit_ms => 5000}),
    Seen = [
        receive
            {left, Mark, Left} -> {Mark, Left}
        end
     || _ <- lists:seq(1, 5)
    ],
    ?assertMatch([_], lists:usort([Mark || {Mark, _} <- Seen])),
    lists:foreach(
        fun({_, Left}) ->
            ?assertEqual({group_leader, group_leader()}, process_info(Left, group_leader)),
            Left ! stop
        end,
        Seen
    ).

%% A mark whose owner dies (a test killed at its deadline) releases itself.
mark_of_a_dead_owner_releases_itself_test() ->
    with_mark_idle(fun() ->
        Parent = self(),
        {Owner, OwnerRef} = spawn_monitor(fun() ->
            Parent ! {mark, beamtalk_property_cleanup:new_mark()},
            wait_for_stop()
        end),
        Mark =
            receive
                {mark, M} -> M
            end,
        MarkRef = monitor(process, Mark),
        exit(Owner, kill),
        receive
            {'DOWN', OwnerRef, process, Owner, _} -> ok
        end,
        receive
            {'DOWN', MarkRef, process, Mark, _} -> ok
        end
    end).

%% A process the case started on another node carries the mark too.
released_case_hands_back_processes_on_other_nodes_test_() ->
    {timeout, 60, fun hands_back_processes_on_other_nodes/0}.

hands_back_processes_on_other_nodes() ->
    {ok, Peer, Node} = beamtalk_dist_test_helper:start_peer("bt6930"),
    try
        Parent = self(),
        Check = fun(_) ->
            Parent ! {left, spawn(Node, timer, sleep, [infinity])},
            true
        end,
        Evaluation = evaluate_isolated(?P:byte(), Check, 30000),
        Left =
            receive
                {left, Pid} -> Pid
            end,
        ok = ?P:after_case(Evaluation, undefined),
        Expected = {group_leader, group_leader()},
        ok = beamtalk_test_wait:until(fun() ->
            rpc:call(Node, erlang, process_info, [Left, group_leader]) =:= Expected
        end)
    after
        beamtalk_dist_test_helper:stop_peer(Peer)
    end.

with_mark_idle(Fun) ->
    beamtalk_test_boot:with_app_env(beamtalk_stdlib, property_mark_idle_ms, 500, Fun).

wait_for_stop() ->
    receive
        stop -> ok
    end.

evaluate_isolated(G, Check, LimitMs) ->
    ?P:evaluate_isolated(G, Check, ?P:fresh_source(1), LimitMs).

flush_mailbox() ->
    receive
        M -> [M | flush_mailbox()]
    after 0 -> []
    end.

bind_block_answering_an_empty_generator_map_fails_cleanly_test() ->
    Empty = #{?BT_CLASS_TAG_KEY => 'Arbitrary'},
    G = ?P:bind(?P:byte(), fun(_) -> Empty end),
    #{outcome := {fail, #{kind := raised, error := type_error}}} =
        ?P:evaluate(G, fun(_) -> true end, ?P:fresh_source(1)).

shrinks_through_the_new_generators_test() ->
    %% A property over a float shrinks to a small whole number.
    R = ?P:check(?P:float(), fun(F) -> F < 3.0 end, #{base_seed => 1}),
    #{result := failed, shrunk := #{value := V}} = R,
    ?assertEqual(3.0, V),
    %% And a string property to the shortest failing string.
    S = ?P:check(
        ?P:string(),
        fun({beamtalk_string, B}) -> byte_size(B) < 2 end,
        #{base_seed => 1}
    ),
    #{result := failed, shrunk := #{value := {beamtalk_string, <<"aa">>}}} = S.

%%% ============================================================================
%%% Evaluation and the same-failure rule
%%% ============================================================================

evaluate_outcomes_test() ->
    G = ?P:integer_range(0, 9),
    Src = ?P:replay_source([4]),
    ?assertMatch(
        #{outcome := pass, value := 4, choices := [4]}, ?P:evaluate(G, fun(_) -> true end, Src)
    ),
    %% Any answer but false passes.
    ?assertMatch(#{outcome := pass}, ?P:evaluate(G, fun(_) -> nil end, Src)),
    ?assertMatch(
        #{outcome := {fail, #{kind := false}}, value := 4}, ?P:evaluate(G, fun(_) -> false end, Src)
    ),
    ?assertMatch(
        #{outcome := {discard, assume}}, ?P:evaluate(G, fun(X) -> ?P:assume(X > 5) end, Src)
    ),
    ?assertMatch(
        #{outcome := {fail, #{kind := raised, error := {error, badarith}}}},
        ?P:evaluate(G, fun(X) -> X / 0 end, Src)
    ).

evaluate_beamtalk_error_kind_test() ->
    Raise = fun(_) -> beamtalk_error:raise(beamtalk_error:new(does_not_understand, 'Integer')) end,
    #{outcome := {fail, F}} = ?P:evaluate(?P:boolean(), Raise, ?P:replay_source([])),
    ?assertMatch(#{kind := raised, error := does_not_understand}, F),
    %% The raising method is the caller of the raise, not the raise helper.
    {Kind, Error, {M, _, _}} = ?P:signature(F),
    ?assertEqual({raised, does_not_understand, ?MODULE}, {Kind, Error, M}).

raise_in_generator_block_fails_with_choices_test() ->
    G = ?P:map(?P:integer_range(0, 9), fun(X) -> 10 div (X - 3) end),
    E = ?P:evaluate(G, fun(_) -> true end, ?P:replay_source([3])),
    ?assertMatch(
        #{outcome := {fail, #{kind := raised, error := {error, badarith}}}, choices := [3]}, E
    ),
    ?assertError(badarith, ?P:generate(G, ?P:replay_source([3]))).

signature_distinguishes_raising_method_test() ->
    F1 = #{kind => raised, error => x, where => {m, f, 1}},
    F2 = #{kind => raised, error => x, where => {m, g, 1}},
    F3 = #{kind => raised, error => y, where => {m, f, 1}},
    F4 = #{kind => false, error => false, where => undefined},
    ?assertEqual(4, length(lists:usort([?P:signature(F) || F <- [F1, F2, F3, F4]]))).

same_failure_rule_test() ->
    %% Below 50 the property fails a different way, so shrinking stops at 50
    %% instead of following the other failure down to 10.
    Check = fun
        (X) when X >= 50 -> error(big);
        (X) when X >= 10 -> error(small);
        (_) -> true
    end,
    R = ?P:check(?P:integer_range(0, 1000), Check, #{name => {<<"Same">>, <<"testRule">>, 1}}),
    #{result := failed, original := #{value := V0}, shrunk := #{value := V, outcome := {fail, F}}} =
        R,
    ?assert(V0 >= 50),
    ?assertEqual(50, V),
    ?assertMatch(#{error := {error, big}}, F).

%%% ============================================================================
%%% check/3: options, events, budget, discards
%%% ============================================================================

check_passes_test() ->
    R = ?P:check(?P:integer(), fun is_integer/1, #{cases => 30}),
    ?assertMatch(#{result := passed, cases := 30, attempts := 30, discards := #{}}, R).

discard_limit_gives_up_test() ->
    R = ?P:check(?P:filter(?P:integer(), fun(_) -> false end), fun(_) -> true end, #{}),
    ?assertMatch(#{result := gave_up, cases := 0, attempts := 50, discards := #{filter := 50}}, R),
    R2 = ?P:check(?P:integer(), fun(_) -> ?P:assume(false) end, #{}),
    ?assertMatch(#{result := gave_up, discards := #{assume := 50}}, R2).

discards_do_not_count_as_cases_test() ->
    G = ?P:integer_range(0, 9),
    R = ?P:check(G, fun(X) -> ?P:assume(X =/= 0) end, #{cases => 40}),
    #{result := passed, cases := 40, attempts := Attempts, discards := #{assume := D}} = R,
    ?assertEqual(40 + D, Attempts).

events_test() ->
    Self = self(),
    Ref = make_ref(),
    OnEvent = fun(E) -> Self ! {Ref, element(1, E)} end,
    #{result := failed, failing_case := I, shrink := #{steps := Steps}} =
        ?P:check(?P:integer_range(0, 100), fun(X) -> X < 5 end, #{on_event => OnEvent}),
    Events = collect(Ref, []),
    ?assertEqual(I, length([e || case_start <- Events])),
    ?assertEqual(1, length([e || failed <- Events])),
    ?assertEqual(Steps, length([e || shrunk <- Events])),
    ?assert(Steps > 0).

custom_evaluator_test() ->
    Self = self(),
    Ref = make_ref(),
    Eval = fun(G, C, Src) ->
        Self ! {Ref, eval},
        ?P:evaluate(G, C, Src)
    end,
    #{result := failed, failing_case := I, shrink := #{evaluations := N}} =
        ?P:check(?P:integer_range(0, 100), fun(X) -> X < 5 end, #{evaluate => Eval}),
    ?assertEqual(I + N, length(collect(Ref, []))).

evaluation_budget_test() ->
    G = ?P:list_of(?P:integer_range(0, 1000), 0, 10),
    R = ?P:check(G, fun(L) -> lists:sum(L) =< 100 end, #{max_evaluations => 3}),
    ?assertMatch(#{result := failed, shrink := #{evaluations := 3, stopped := limit}}, R),
    %% The smallest value found so far still fails.
    #{shrunk := #{outcome := {fail, _}, value := V}} = R,
    ?assert(lists:sum(V) > 100).

deadline_stops_shrinking_test() ->
    Past = erlang:monotonic_time(millisecond),
    R = ?P:check(?P:integer_range(0, 1000), fun(X) -> X < 5 end, #{deadline => Past}),
    ?assertMatch(
        #{result := failed, shrink := #{evaluations := 0, steps := 0, stopped := limit}}, R
    ),
    #{original := O, shrunk := S} = R,
    ?assertEqual(O, S).

shrinking_reaches_fixpoint_test() ->
    R = ?P:check(?P:integer_range(0, 1000), fun(X) -> X < 5 end, #{}),
    ?assertMatch(#{shrunk := #{value := 5}, shrink := #{stopped := fixpoint}}, R).

shortlex_test() ->
    ?assert(?P:shortlex_lt([9], [0, 0])),
    ?assert(?P:shortlex_lt([0, 1], [1, 0])),
    ?assertNot(?P:shortlex_lt([1, 0], [1, 0])),
    ?assertNot(?P:shortlex_lt([0, 0, 0], [5, 5])).

%%% ============================================================================
%%% The phase 0 shrink targets
%%% ============================================================================
%%
%% The ten targets of docs/ADR/0163-property-tests-evidence.md, at base seed 0
%% with spans (the default). ADR 0163's gate: each is found, and shrinks to
%% its pre-registered value.

shrink_targets_test_() ->
    [{atom_to_list(Name), fun() -> shrink_target(T) end} || {Name, _, _, _, _} = T <- targets()].

shrink_target({Name, G, Check, Cases, Want}) ->
    R = ?P:check(G, Check, #{name => {<<"ShrinkTargets">>, atom_to_binary(Name), 1}, cases => Cases}),
    ?assertMatch(#{result := failed, shrink := #{stopped := fixpoint}}, R),
    #{shrunk := #{value := Got}} = R,
    ?assertEqual({Name, Want}, {Name, Got}).

targets() ->
    ActionHeader = action_header(),
    [
        {t1, ?P:list_of(?P:integer_range(0, 1000), 0, 10), fun(L) -> lists:sum(L) =< 100 end, 100, [
                101
            ]},
        {t2, ?P:map(?P:list_of(?P:integer_range(0, 10), 0, 10), fun lists:sort/1),
            fun(L) -> not adjacent_equal(L) end, 100, [0, 0]},
        {t3, ?P:integer(), fun(X) -> X =< 100 end, 100, 101},
        {t4, ?P:list_of(?P:integer(), 0, 10), fun(L) -> length(L) < 3 end, 100, [0, 0, 0]},
        {t5,
            ?P:bind(?P:integer_range(0, 10), fun(N) ->
                ?P:map(?P:list_of(?P:integer_range(0, N), 0, 5), fun(L) -> {N, L} end)
            end), fun({_, L}) -> lists:all(fun(X) -> X < 5 end, L) end, 100, {5, [5]}},
        {t6, ?P:filter(?P:integer_range(0, 1000), fun(X) -> X rem 2 =:= 0 end),
            fun(X) -> X < 50 end, 100, 50},
        {t7,
            ?P:one_of([
                ?P:integer_range(0, 100),
                ?P:map(?P:list_of(?P:integer_range(0, 9), 0, 20), fun length/1)
            ]), fun(X) -> X < 5 end, 100, 5},
        {t8, ?P:tuple([?P:integer_range(0, 100), ?P:integer_range(0, 100)]),
            fun({X, Y}) -> X + Y < 10 end, 100, {0, 10}},
        {t9, ?P:list_of(?P:integer_range(0, 1000), 0, 10), fun(L) -> length(lists:usort(L)) < 2 end,
            100, [0, 1]},
        {t10, ?P:list_of(ActionHeader, 0, 6),
            fun(L) ->
                not lists:any(fun({_, _, V}) -> binary:match(V, <<255>>) =/= nomatch end, L)
            end,
            1000, [
                {store, <<":method">>, <<255>>}
            ]}
    ].

%% hpack's `actionHeader` from the phase 0 evidence.
action_header() ->
    Bytes = fun(Lo, Hi, Max) ->
        ?P:map(?P:list_of(?P:integer_range(Lo, Hi), 0, Max), fun list_to_binary/1)
    end,
    Name = ?P:one_of([
        ?P:elements([<<":method">>, <<":path">>, <<"content-type">>, <<"x-a">>]), Bytes(32, 126, 12)
    ]),
    ?P:tuple([?P:elements([store, store_name, no_store, never_store]), Name, Bytes(0, 255, 16)]).

adjacent_equal([A, A | _]) -> true;
adjacent_equal([_ | T]) -> adjacent_equal(T);
adjacent_equal(_) -> false.

%%% ============================================================================
%%% The BT-6469 passes
%%% ============================================================================
%%
%% Each starts from a fixed failing sequence that the other passes leave short
%% of the smallest value (checked by removing the pass).

shrink_choices_rejects_a_passing_sequence_test() ->
    ?assertError(badarg, ?P:shrink_choices(?P:integer_range(0, 9), fun(_) -> true end, [3], #{})).

lower_equal_choices_together_test() ->
    %% A sorted list with a duplicate, found as #(6, 6): each 6 alone cannot
    %% move without losing the duplicate.
    G = ?P:map(?P:list_of(?P:integer_range(0, 10), 0, 10), fun lists:sort/1),
    {Shrunk, _} = ?P:shrink_choices(G, fun(L) -> not adjacent_equal(L) end, [1, 6, 1, 6, 0], #{}),
    ?assertMatch(#{value := [0, 0], choices := [1, 0, 1, 0, 0]}, Shrunk).

reorder_adjacent_sibling_spans_test() ->
    %% Two different values, found as #(1, 0): each element is preceded by its
    %% list flag, so sorting choices never swaps the elements.
    G = ?P:list_of(?P:integer_range(0, 1000), 0, 10),
    Check = fun(L) -> length(lists:usort(L)) < 2 end,
    {Shrunk, _} = ?P:shrink_choices(G, Check, [1, 1, 1, 0, 0], #{}),
    ?assertMatch(#{value := [0, 1]}, Shrunk),
    %% The reorder is a span pass: without spans it stays.
    {NoSpans, _} = ?P:shrink_choices(G, Check, [1, 1, 1, 0, 0], #{spans => false}),
    ?assertMatch(#{value := [1, 0]}, NoSpans).

reorder_by_the_smallest_sequence_test() ->
    %% Planted bug A's shape: a stored block and a resize, in either order.
    %% Found as [resize, block]: the resize's choices are fewer but start
    %% larger, so the block goes first (the order whose concatenation is
    %% smallest, not shortlex order of the siblings).
    Check = fun(L) ->
        not (lists:any(fun(S) -> element(1, S) =:= resize end, L) andalso
            lists:any(fun(S) -> S =/= {block, []} andalso element(1, S) =:= block end, L))
    end,
    Start = [1, 1, 0, 1, 0, 1, 0, 0, 0],
    ?assertMatch(#{value := [{resize, 0}, {block, [0]}]}, ?P:replay(steps(), Check, Start)),
    {Shrunk, _} = ?P:shrink_choices(steps(), Check, Start, #{}),
    ?assertMatch(
        #{value := [{block, [0]}, {resize, 0}], choices := [1, 0, 1, 0, 0, 1, 1, 0, 0]}, Shrunk
    ).

reorder_swaps_non_adjacent_siblings_test() ->
    %% Planted bug B's shape: the smallest failure is a resize, then a stored
    %% block. Found as [block, resize, empty block]: sorting the three fails,
    %% swapping the first and the last does not, and the span pass then deletes
    %% the leading empty block.
    Start = [1, 0, 1, 0, 0, 1, 1, 0, 1, 0, 0, 0],
    Check = fun(L) -> not dropped_resize(L, false, false) end,
    ?assertMatch(
        #{value := [{block, [0]}, {resize, 0}, {block, []}]}, ?P:replay(steps(), Check, Start)
    ),
    {Shrunk, _} = ?P:shrink_choices(steps(), Check, Start, #{}),
    ?assertMatch(#{value := [{resize, 0}, {block, [0]}]}, Shrunk).

%% A small model of phase 0's hpack steps: a block of stored values, or a resize.
steps() ->
    Step = ?P:one_of([
        ?P:map(?P:list_of(?P:integer_range(0, 3), 0, 4), fun(L) -> {block, L} end),
        ?P:map(?P:integer_range(0, 50), fun(N) -> {resize, N} end)
    ]),
    ?P:list_of(Step, 0, 10).

%% Fails on a stored block after a resize, or on any block after a resize that
%% followed a stored block.
dropped_resize([], _Resized, _Stored) ->
    false;
dropped_resize([{resize, _} | T], _Resized, Stored) ->
    dropped_resize(T, {true, Stored}, Stored);
dropped_resize([{block, [_ | _]} | _], {true, _}, _Stored) ->
    true;
dropped_resize([{block, []} | _], {true, true}, _Stored) ->
    true;
dropped_resize([{block, L} | T], Resized, Stored) ->
    dropped_resize(T, Resized, Stored orelse L =/= []).

switch_alternative_and_zero_its_span_test() ->
    %% The smallest failure is {b, 0, 0} (alternative 1); found as {c, 3, 4}
    %% (alternative 2). Lowering the index alone reads {b, 3, 4}, which passes;
    %% the trailing component keeps the decrement pass from deleting the span.
    Alt = fun(Tag) ->
        ?P:map(?P:tuple([?P:integer_range(0, 9), ?P:integer_range(0, 9)]), fun({X, Y}) ->
            {Tag, X, Y}
        end)
    end,
    Sw = ?P:one_of([?P:map(?P:integer_range(0, 9), fun(X) -> {a, X} end), Alt(b), Alt(c)]),
    Fails = fun
        ({b, 0, 0}) -> true;
        ({c, X, Y}) -> X + Y >= 5;
        (_) -> false
    end,
    G = ?P:tuple([Sw, ?P:integer_range(0, 9)]),
    Check = fun({X, N}) -> N < 5 orelse not Fails(X) end,
    {Shrunk, _} = ?P:shrink_choices(G, Check, [2, 3, 4, 7], #{}),
    ?assertMatch(#{value := {{b, 0, 0}, 5}}, Shrunk).

alternatives_recorded_for_one_of_test() ->
    G = ?P:tuple([?P:integer_range(0, 9), ?P:one_of([?P:boolean(), ?P:integer_range(0, 9)])]),
    #{alternatives := Alts} = ?P:replay(G, fun(_) -> true end, [4, 1, 7]),
    ?assertEqual([{1, 3, all}], Alts).

%%% ============================================================================
%%% The replay token
%%% ============================================================================

token_round_trip_test() ->
    Name = {<<"HPACKPropertyTest">>, <<"testTablesStayInStep">>, 1},
    lists:foreach(
        fun(Choices) ->
            Token = ?P:encode_token(Name, Choices),
            ?assertEqual({ok, Name, Choices}, ?P:decode_token(Token))
        end,
        [
            [],
            [0],
            [127],
            [128],
            [300, 0, 5],
            [1 bsl 64, (1 bsl 64) + 1, 16#FFFFFFFFFFFFFFFF],
            lists:seq(0, 600)
        ]
    ).

token_format_test() ->
    Name = {<<"HPACKPropertyTest">>, <<"testTablesStayInStep">>, 1},
    %% The ADR's example token.
    Token = <<"HPACKPropertyTest>>testTablesStayInStep#1=p1.AwEAAgEC">>,
    ?assertEqual(Token, ?P:encode_token(Name, [3, 1, 0, 2, 1, 2])),
    ?assertEqual({ok, Name, [3, 1, 0, 2, 1, 2]}, ?P:decode_token(Token)),
    ?assertEqual(<<"C>>s#2=p1.">>, ?P:encode_token({'C', s, 2}, [])),
    %% Keyword selectors carry colons.
    ?assertEqual({ok, {<<"C">>, <<"at:put:">>, 3}, [1]}, ?P:decode_token(<<"C>>at:put:#3=p1.AQ">>)).

token_rejects_malformed_test() ->
    ?assertEqual({error, malformed}, ?P:decode_token(<<"no separator">>)),
    ?assertEqual({error, malformed}, ?P:decode_token(<<"C>>s=p1.AQ">>)),
    ?assertEqual({error, malformed}, ?P:decode_token(<<"Cs#1=p1.AQ">>)),
    ?assertEqual({error, malformed}, ?P:decode_token(<<"C>>s#0=p1.AQ">>)),
    ?assertEqual({error, malformed}, ?P:decode_token(<<"C>>s#x=p1.AQ">>)),
    ?assertEqual({error, malformed}, ?P:decode_token(not_a_binary)),
    ?assertEqual({error, {unknown_version, <<"p2">>}}, ?P:decode_token(<<"C>>s#1=p2.AQ">>)),
    %% A varint whose continuation bit runs off the end.
    ?assertEqual({error, bad_payload}, ?P:decode_token(<<"C>>s#1=p1.gA">>)),
    ?assertEqual({error, bad_payload}, ?P:decode_token(<<"C>>s#1=p1.!!">>)).

failure_token_replays_shrunk_case_test() ->
    G = ?P:list_of(?P:integer_range(0, 1000), 0, 10),
    Check = fun(L) -> lists:sum(L) =< 100 end,
    Name = {<<"Tok">>, <<"testSum">>, 2},
    #{result := failed, token := Token, shrunk := #{value := V}} = ?P:check(G, Check, #{
        name => Name
    }),
    {ok, Name, Choices} = ?P:decode_token(Token),
    ?assertMatch(#{outcome := {fail, _}, value := V}, ?P:replay(G, Check, Choices)).

%%% ============================================================================
%%% No rand, no process dictionary
%%% ============================================================================

no_rand_and_no_process_dictionary_test() ->
    {ok, {_, [{imports, Imports}]}} = beam_lib:chunks(beam_file(), [imports]),
    Forbidden = [
        MFA
     || {M, F, _} = MFA <- Imports,
        M =:= rand orelse M =:= random orelse
            (M =:= erlang andalso lists:member(F, [put, get, erase, get_keys]))
    ],
    ?assertEqual([], Forbidden).

%% The module's .beam on the code path (`code:which/1` answers
%% `cover_compiled` under cover).
beam_file() ->
    case code:which(?P) of
        Path when is_list(Path) -> Path;
        _ -> code:where_is_file(atom_to_list(?P) ++ ".beam")
    end.

%%% ============================================================================
%%% Isolated evaluation, per-case deadline and ensure (BT-6452)
%%% ============================================================================

isolated_name() -> {<<"Iso">>, <<"check">>, 1}.

isolated_passes_test() ->
    G = ?P:integer_range(0, 9),
    ?assertMatch(
        #{result := passed, cases := 20},
        ?P:check(G, fun(N) -> N >= 0 end, #{cases => 20, case_limit_ms => 1000})
    ).

%% The check runs in a worker, not in the caller.
isolated_runs_in_a_worker_test() ->
    Caller = self(),
    #{result := passed} = ?P:check(
        ?P:integer(),
        fun(_) ->
            Caller ! {ran_in, self()},
            true
        end,
        #{cases => 1, case_limit_ms => 1000}
    ),
    receive
        {ran_in, Pid} -> ?assertNotEqual(Caller, Pid)
    after 1000 -> ?assert(false)
    end.

%% A worker is gone, with the name it registered, when the evaluation returns.
isolated_raising_case_leaves_no_registered_name_test() ->
    Name = bt6452_eunit_leaked_name,
    Check = fun(_) ->
        register(Name, self()),
        error(boom)
    end,
    #{result := failed} = ?P:check(?P:byte(), Check, #{cases => 5, case_limit_ms => 1000}),
    ?assertEqual(undefined, whereis(Name)).

%% A linked process gets the worker's exit signal.
isolated_kills_linked_processes_test() ->
    Caller = self(),
    Check = fun(_) ->
        Linked = spawn_link(fun() ->
            receive
                stop -> ok
            end
        end),
        Caller ! {linked, Linked},
        true
    end,
    #{result := passed} = ?P:check(?P:byte(), Check, #{cases => 1, case_limit_ms => 1000}),
    %% The exit signal is asynchronous: wait for the linked process to go.
    receive
        {linked, Pid} ->
            Mon = erlang:monitor(process, Pid),
            receive
                {'DOWN', Mon, process, Pid, _} -> ok
            after 1000 -> ?assert(false)
            end
    after 1000 -> ?assert(false)
    end.

%% A hung case fails at that case, as a timeout, with a token.
isolated_hung_case_fails_with_a_token_test() ->
    Check = fun(_) ->
        receive
            never -> ok
        end
    end,
    R = ?P:check(?P:byte(), Check, #{name => isolated_name(), case_limit_ms => 50}),
    ?assertMatch(#{result := failed, failing_case := 1}, R),
    #{shrunk := #{outcome := {fail, Failure}}, token := Token} = R,
    ?assertMatch(#{kind := timeout, limit_ms := 50}, Failure),
    ?assertMatch(<<"Iso>>check#1=p1.", _/binary>>, Token),
    %% The token is the failing case's choices, and replays to the same failure.
    {ok, _Name, Choices} = ?P:decode_token(Token),
    ?assertMatch(
        #{outcome := {fail, #{kind := timeout}}},
        ?P:evaluate_isolated(?P:byte(), Check, ?P:replay_source(Choices), 50)
    ).

%% The worker is killed at the deadline, not left running.
isolated_hung_worker_is_killed_test() ->
    Caller = self(),
    Check = fun(_) ->
        Caller ! {worker, self()},
        receive
            never -> ok
        end
    end,
    #{result := failed} = ?P:check(?P:byte(), Check, #{case_limit_ms => 50, max_evaluations => 3}),
    %% The shrinker evaluates again, each time with a worker of its own.
    Workers = [_ | _] = drain_workers(),
    ?assertEqual([], [W || W <- Workers, is_process_alive(W)]).

drain_workers() ->
    receive
        {worker, Pid} -> [Pid | drain_workers()]
    after 0 -> []
    end.

%% A worker that exits without answering is a raised exit, not a hang.
isolated_worker_exit_is_a_failure_test() ->
    Check = fun(_) -> exit(self(), kill) end,
    #{result := failed, shrunk := #{outcome := {fail, Failure}}} =
        ?P:check(?P:byte(), Check, #{case_limit_ms => 1000, max_evaluations => 3}),
    ?assertMatch(#{kind := raised, class := exit}, Failure).

isolated_assume_discards_test() ->
    Check = fun(N) ->
        ?P:assume(N rem 2 =:= 0),
        true
    end,
    ?assertMatch(
        #{result := passed, cases := 10},
        ?P:check(?P:integer_range(0, 9), Check, #{cases => 10, case_limit_ms => 1000})
    ).

ensure_runs_after_every_evaluation_test() ->
    Caller = self(),
    Ensure = fun(V) -> Caller ! {ensured, V} end,
    #{result := passed} = ?P:check(
        ?P:integer_range(0, 9),
        fun(_) -> true end,
        #{cases => 5, case_limit_ms => 1000, ensure => Ensure}
    ),
    ?assertEqual(5, length(drain_ensured([]))).

%% It runs in the calling process, after the worker is gone.
ensure_runs_in_the_caller_after_the_worker_is_gone_test() ->
    Caller = self(),
    Tag = make_ref(),
    Check = fun(_) ->
        Caller ! {Tag, worker, self()},
        true
    end,
    Ensure = fun(_) ->
        receive
            {Tag, worker, W} -> Caller ! {Tag, ensure, self(), is_process_alive(W)}
        after 1000 -> Caller ! {Tag, ensure, self(), no_worker}
        end
    end,
    #{result := passed} = ?P:check(
        ?P:byte(), Check, #{cases => 1, case_limit_ms => 1000, ensure => Ensure}
    ),
    receive
        {Tag, ensure, Pid, Alive} ->
            ?assertEqual(Caller, Pid),
            ?assertEqual(false, Alive)
    after 1000 -> ?assert(false)
    end.

ensure_runs_during_shrinking_test() ->
    Caller = self(),
    Ensure = fun(V) -> Caller ! {ensured, V} end,
    #{result := failed, shrunk := #{value := 10}} = ?P:check(
        ?P:integer(),
        fun(N) -> N < 10 end,
        #{case_limit_ms => 1000, ensure => Ensure}
    ),
    ?assert(length(drain_ensured([])) > 5).

ensure_runs_after_a_hung_case_test() ->
    Caller = self(),
    Check = fun(_) ->
        receive
            never -> ok
        end
    end,
    Ensure = fun(V) -> Caller ! {ensured, V} end,
    #{result := failed} = ?P:check(
        ?P:byte(), Check, #{case_limit_ms => 50, max_evaluations => 2, ensure => Ensure}
    ),
    ?assert(length(drain_ensured([])) >= 1).

%% A failing ensure stops shrinking at once: no evaluation follows it.
ensure_failure_stops_shrinking_test() ->
    Caller = self(),
    Ensure = fun(V) ->
        Caller ! {ensured, V},
        case V >= 10 of
            true -> erlang:error(teardown_broke);
            false -> ok
        end
    end,
    R = ?P:check(?P:integer(), fun(N) -> N < 10 end, #{case_limit_ms => 1000, ensure => Ensure}),
    ?assertMatch(
        #{result := ensure_failed, ensure := #{class := error, reason := teardown_broke}}, R
    ),
    %% Only the original failing case was torn down after the first failure.
    Seen = drain_ensured([]),
    ?assertEqual(1, length([V || V <- Seen, V >= 10])).

drain_ensured(Acc) ->
    receive
        {ensured, V} -> drain_ensured([V | Acc])
    after 0 -> lists:reverse(Acc)
    end.

receive_one() ->
    receive
        M -> M
    after 1000 -> timeout
    end.

%% A generator may make the atom `undefined`: its case is still torn down.
ensure_runs_for_a_generated_undefined_test() ->
    Caller = self(),
    Ensure = fun(V) -> Caller ! {ensured, V} end,
    #{result := passed} = ?P:check(
        ?P:constant(undefined),
        fun(_) -> true end,
        #{cases => 3, case_limit_ms => 1000, ensure => Ensure}
    ),
    ?assertEqual([undefined, undefined, undefined], drain_ensured([])).

%% A hang in generation is a timeout with no choices, and says so.
isolated_hung_generation_is_marked_test() ->
    G = ?P:map(?P:byte(), fun(_) ->
        receive
            never -> ok
        end
    end),
    #{result := failed, shrunk := #{outcome := {fail, Failure}}} =
        ?P:check(G, fun(_) -> true end, #{case_limit_ms => 50, max_evaluations => 2}),
    ?assertMatch(#{kind := timeout, phase := generate}, Failure).

%% The limit counts from the case's first turn, not from its spawn. Here
%% processes of a higher priority keep every scheduler for longer than the limit,
%% and the caller is woken before the case is.
isolated_limit_does_not_count_the_wait_for_a_first_turn_test() ->
    Limit = 30,
    Busy = fun Loop(Until) ->
        erlang:monotonic_time(millisecond) < Until andalso Loop(Until)
    end,
    Self = self(),
    Priority = process_flag(priority, max),
    try
        Until = erlang:monotonic_time(millisecond) + 3 * Limit,
        [
            spawn_opt(fun() -> Busy(Until) end, [link, {priority, high}])
         || _ <- lists:seq(1, 2 * erlang:system_info(schedulers_online))
        ],
        Hang = fun(_) ->
            Self ! checking,
            receive
                never -> ok
            end
        end,
        #{result := failed, shrunk := #{outcome := {fail, Failure}}} =
            ?P:check(?P:byte(), Hang, #{case_limit_ms => Limit, max_evaluations => 1}),
        ?assertMatch(#{kind := timeout, phase := check}, Failure),
        receive
            checking -> ok
        after 0 -> error(the_check_did_not_run)
        end
    after
        process_flag(priority, Priority)
    end.

%% A check that always hangs, over a generator that hangs on the zero choice:
%% shrinking must not accept the generation hang in place of the check hang.
shrink_keeps_a_check_hang_apart_from_a_generation_hang_test() ->
    G = ?P:map(?P:byte(), fun
        (0) ->
            receive
                never -> ok
            end;
        (N) ->
            N
    end),
    Check = fun(_) ->
        receive
            never -> ok
        end
    end,
    R = ?P:check(G, Check, #{case_limit_ms => 30, max_evaluations => 40}),
    #{result := failed, shrunk := #{outcome := {fail, Failure}}} = R,
    ?assertMatch(#{kind := timeout, phase := check}, Failure).
