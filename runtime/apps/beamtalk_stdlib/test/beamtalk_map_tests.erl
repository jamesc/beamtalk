%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_map_tests).

-moduledoc """
Tests for beamtalk_map helper module and compiled
bt@stdlib@dictionary stdlib dispatch.
""".
-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

%%% ============================================================================
%%% at_if_absent/3
%%% ============================================================================

at_if_absent_found_test() ->
    ?assertEqual(1, beamtalk_map:at_if_absent(#{a => 1}, a, fun() -> 99 end)).

at_if_absent_missing_test() ->
    ?assertEqual(99, beamtalk_map:at_if_absent(#{a => 1}, b, fun() -> 99 end)).

at_if_absent_empty_map_test() ->
    ?assertEqual(42, beamtalk_map:at_if_absent(#{}, x, fun() -> 42 end)).

at_if_absent_block_not_called_when_present_test() ->
    %% Block should NOT be called when key is present
    ?assertEqual(
        1,
        beamtalk_map:at_if_absent(#{a => 1}, a, fun() -> error(should_not_be_called) end)
    ).

%%% ============================================================================
%%% at_if_present/3 and at_if_present_if_absent/4 (BT-3824)
%%% ============================================================================

at_if_present_found_test() ->
    ?assertEqual(10, beamtalk_map:at_if_present(#{a => 1}, a, fun(V) -> V * 10 end)).

at_if_present_missing_test() ->
    ?assertEqual(
        nil, beamtalk_map:at_if_present(#{a => 1}, b, fun(_) -> error(should_not_be_called) end)
    ).

at_if_present_stored_nil_is_present_test() ->
    ?assertEqual(
        {got, nil}, beamtalk_map:at_if_present(#{a => nil}, a, fun(V) -> {got, V} end)
    ).

at_if_present_if_absent_found_test() ->
    ?assertEqual(
        10,
        beamtalk_map:at_if_present_if_absent(
            #{a => 1}, a, fun(V) -> V * 10 end, fun() -> error(should_not_be_called) end
        )
    ).

at_if_present_if_absent_missing_test() ->
    ?assertEqual(
        99,
        beamtalk_map:at_if_present_if_absent(
            #{a => 1}, b, fun(_) -> error(should_not_be_called) end, fun() -> 99 end
        )
    ).

%%% ============================================================================
%%% lookup_for_threading/3 (ADR 0131 Phase 2d, BT-3798)
%%% ============================================================================

lookup_for_threading_found_test() ->
    ?assertEqual(
        {ok, 1}, beamtalk_map:lookup_for_threading(#{a => 1}, 'at:ifAbsent:', a)
    ).

lookup_for_threading_missing_test() ->
    ?assertEqual(error, beamtalk_map:lookup_for_threading(#{a => 1}, 'at:ifAbsent:', b)),
    ?assertEqual(error, beamtalk_map:lookup_for_threading(#{}, 'at:ifAbsent:', a)).

lookup_for_threading_nil_value_is_found_test() ->
    %% A stored nil is a present key, not an absent one.
    ?assertEqual(
        {ok, nil}, beamtalk_map:lookup_for_threading(#{a => nil}, 'at:ifAbsent:', a)
    ).

lookup_for_threading_value_type_instance_is_not_a_dictionary_test() ->
    %% A value-type instance is a tagged map, not a Dictionary.
    Point = #{'$beamtalk_class' => 'Point', x => 1},
    assert_type_error(
        'Point', fun() -> beamtalk_map:lookup_for_threading(Point, 'at:ifAbsent:', x) end
    ).

lookup_for_threading_non_map_receivers_test() ->
    assert_type_error('List', fun() ->
        beamtalk_map:lookup_for_threading([], 'at:ifAbsent:', a)
    end),
    assert_type_error('Integer', fun() ->
        beamtalk_map:lookup_for_threading(3, 'at:ifAbsent:', a)
    end),
    assert_type_error('Symbol', fun() ->
        beamtalk_map:lookup_for_threading(nope, 'at:ifAbsent:', a)
    end).

assert_type_error(Class, Fun) ->
    ?assertBtError(type_error, Class, 'at:ifAbsent:', Fun()).

%%% ============================================================================
%%% do/2
%%% ============================================================================

do_iterates_values_test() ->
    Self = self(),
    beamtalk_map:do(#{a => 1, b => 2}, fun(V) -> Self ! {value, V} end),
    Values = collect_messages([]),
    ?assertEqual(lists:sort([1, 2]), lists:sort(Values)).

do_empty_map_test() ->
    ?assertEqual(nil, beamtalk_map:do(#{}, fun(_V) -> ok end)).

do_returns_nil_test() ->
    ?assertEqual(nil, beamtalk_map:do(#{a => 1}, fun(_V) -> ok end)).

%%% ============================================================================
%%% do_with_key/2
%%% ============================================================================

do_with_key_iterates_pairs_test() ->
    Self = self(),
    beamtalk_map:do_with_key(#{a => 1, b => 2}, fun(K, V) -> Self ! {pair, K, V} end),
    Pairs = collect_pair_messages([]),
    ?assertEqual(lists:sort([{a, 1}, {b, 2}]), lists:sort(Pairs)).

do_with_key_empty_map_test() ->
    ?assertEqual(nil, beamtalk_map:do_with_key(#{}, fun(_K, _V) -> ok end)).

do_with_key_returns_nil_test() ->
    ?assertEqual(nil, beamtalk_map:do_with_key(#{x => y}, fun(_K, _V) -> ok end)).

%%% ============================================================================
%%% includes/2
%%% ============================================================================

includes_present_value_test() ->
    ?assert(beamtalk_map:includes(#{a => 1, b => 2}, 1)).

includes_absent_value_test() ->
    ?assertNot(beamtalk_map:includes(#{a => 1, b => 2}, 3)).

includes_empty_map_test() ->
    ?assertNot(beamtalk_map:includes(#{}, anything)).

includes_checks_values_not_keys_test() ->
    %% includes/2 checks values, not keys
    ?assertNot(beamtalk_map:includes(#{a => 1}, a)),
    ?assert(beamtalk_map:includes(#{a => 1}, 1)).

%%% ============================================================================
%%% print_string/1
%%% ============================================================================

print_string_empty_map_test() ->
    ?assertEqual(<<"#{}">>, beamtalk_map:print_string(#{})).

print_string_single_entry_test() ->
    Result = beamtalk_map:print_string(#{1 => 2}),
    ?assertEqual(<<"#{1 => 2}">>, Result).

print_string_strips_beamtalk_class_tag_test() ->
    %% $beamtalk_class tag should be stripped from output
    Result = beamtalk_map:print_string(#{'$beamtalk_class' => 'Dictionary', a => 1}),
    %% Should only show the 'a => 1' pair, not $beamtalk_class
    ?assertNotEqual(nomatch, binary:match(Result, <<"a">>)),
    ?assertEqual(nomatch, binary:match(Result, <<"$beamtalk_class">>)).

print_string_sorted_keys_test() ->
    %% Keys should be sorted for deterministic output
    Result = beamtalk_map:print_string(#{b => 2, a => 1}),
    %% 'a' should appear before 'b'
    {PosA, _} = binary:match(Result, <<"a">>),
    {PosB, _} = binary:match(Result, <<"b">>),
    ?assert(PosA < PosB).

%%% ============================================================================
%%% Compiled bt@stdlib@dictionary dispatch/3
%%% ============================================================================

dictionary_class_test() ->
    ok = beamtalk_test_boot:boot_real_stdlib('Dictionary'),
    ?assertMatch(
        {?BT_CLASS_OBJECT_TAG, 'Dictionary', _},
        'bt@stdlib@dictionary':dispatch('class', [], #{a => 1})
    ),
    ?assertMatch(
        {?BT_CLASS_OBJECT_TAG, 'Dictionary', _}, 'bt@stdlib@dictionary':dispatch('class', [], #{})
    ).

dictionary_keys_test() ->
    ?assertEqual([a], 'bt@stdlib@dictionary':dispatch('keys', [], #{a => 1})),
    ?assertEqual([], 'bt@stdlib@dictionary':dispatch('keys', [], #{})).

dictionary_values_test() ->
    ?assertEqual([1], 'bt@stdlib@dictionary':dispatch('values', [], #{a => 1})).

dictionary_size_test() ->
    ?assertEqual(2, 'bt@stdlib@dictionary':dispatch('size', [], #{a => 1, b => 2})),
    ?assertEqual(0, 'bt@stdlib@dictionary':dispatch('size', [], #{})).

dictionary_at_test() ->
    ?assertEqual(1, 'bt@stdlib@dictionary':dispatch('at:', [a], #{a => 1, b => 2})).

dictionary_at_put_test() ->
    ?assertEqual(
        #{a => 1, b => 2},
        'bt@stdlib@dictionary':dispatch('at:put:', [b, 2], #{a => 1})
    ).

dictionary_at_if_absent_test() ->
    ?assertEqual(
        1, 'bt@stdlib@dictionary':dispatch('at:ifAbsent:', [a, fun() -> 99 end], #{a => 1})
    ),
    ?assertEqual(
        99, 'bt@stdlib@dictionary':dispatch('at:ifAbsent:', [b, fun() -> 99 end], #{a => 1})
    ).

dictionary_at_if_present_test() ->
    ?assertEqual(
        2, 'bt@stdlib@dictionary':dispatch('at:ifPresent:', [a, fun(V) -> V + 1 end], #{a => 1})
    ),
    ?assertEqual(
        nil, 'bt@stdlib@dictionary':dispatch('at:ifPresent:', [b, fun(V) -> V + 1 end], #{a => 1})
    ).

dictionary_at_if_present_if_absent_test() ->
    Present = fun(V) -> V + 1 end,
    Absent = fun() -> 99 end,
    ?assertEqual(
        2,
        'bt@stdlib@dictionary':dispatch('at:ifPresent:ifAbsent:', [a, Present, Absent], #{a => 1})
    ),
    ?assertEqual(
        99,
        'bt@stdlib@dictionary':dispatch('at:ifPresent:ifAbsent:', [b, Present, Absent], #{a => 1})
    ).

dictionary_includes_key_test() ->
    ?assertEqual(true, 'bt@stdlib@dictionary':dispatch('includesKey:', [a], #{a => 1})),
    ?assertEqual(false, 'bt@stdlib@dictionary':dispatch('includesKey:', [b], #{a => 1})).

dictionary_remove_key_test() ->
    ?assertEqual(#{}, 'bt@stdlib@dictionary':dispatch('removeKey:', [a], #{a => 1})).

dictionary_merge_test() ->
    ?assertEqual(
        #{a => 1, b => 2},
        'bt@stdlib@dictionary':dispatch('merge:', [#{b => 2}], #{a => 1})
    ).

dictionary_keys_and_values_do_test() ->
    ?assertEqual(
        nil,
        'bt@stdlib@dictionary':dispatch('keysAndValuesDo:', [fun(_, _) -> ok end], #{a => 1})
    ).

%%% ============================================================================
%%% Compiled bt@stdlib@dictionary has_method/1
%%% ============================================================================

dictionary_responds_to_test() ->
    ?assertEqual(true, 'bt@stdlib@dictionary':has_method('class')),
    ?assertEqual(true, 'bt@stdlib@dictionary':has_method('keys')),
    ?assertEqual(true, 'bt@stdlib@dictionary':has_method('values')),
    ?assertEqual(true, 'bt@stdlib@dictionary':has_method('size')),
    ?assertEqual(true, 'bt@stdlib@dictionary':has_method('at:')),
    ?assertEqual(true, 'bt@stdlib@dictionary':has_method('at:put:')),
    ?assertEqual(true, 'bt@stdlib@dictionary':has_method('at:ifAbsent:')),
    ?assertEqual(true, 'bt@stdlib@dictionary':has_method('includesKey:')),
    ?assertEqual(true, 'bt@stdlib@dictionary':has_method('removeKey:')),
    ?assertEqual(true, 'bt@stdlib@dictionary':has_method('merge:')),
    ?assertEqual(true, 'bt@stdlib@dictionary':has_method('keysAndValuesDo:')),
    ?assertEqual(false, 'bt@stdlib@dictionary':has_method('nonExistent')).

%%% ============================================================================
%%% Does Not Understand
%%% ============================================================================

dictionary_does_not_understand_test() ->
    ?assertBtError(
        does_not_understand,
        'Dictionary',
        'bt@stdlib@dictionary':dispatch('nonExistent', [], #{a => 1})
    ).

%%% ============================================================================
%%% Error paths
%%% ============================================================================

dictionary_at_missing_key_test() ->
    %% maps:get raises {badkey, Key} for missing keys — same as pre-migration
    ?assertError(
        {badkey, missing},
        'bt@stdlib@dictionary':dispatch('at:', [missing], #{a => 1})
    ).

%%% ============================================================================
%%% beamtalk_primitive:send integration tests
%%% ============================================================================

primitive_send_size_test() ->
    ?assertEqual(2, beamtalk_primitive:send(#{a => 1, b => 2}, 'size', [])),
    ?assertEqual(0, beamtalk_primitive:send(#{}, 'size', [])).

primitive_send_keys_test() ->
    ?assertEqual([a], beamtalk_primitive:send(#{a => 1}, 'keys', [])).

primitive_send_at_test() ->
    ?assertEqual(1, beamtalk_primitive:send(#{a => 1}, 'at:', [a])).

primitive_send_at_put_test() ->
    ?assertEqual(
        #{a => 1, b => 2},
        beamtalk_primitive:send(#{a => 1}, 'at:put:', [b, 2])
    ).

primitive_send_includes_key_test() ->
    ?assertEqual(true, beamtalk_primitive:send(#{a => 1}, 'includesKey:', [a])),
    ?assertEqual(false, beamtalk_primitive:send(#{a => 1}, 'includesKey:', [b])).

%%% ============================================================================
%%% Helpers
%%% ============================================================================

collect_messages(Acc) ->
    receive
        {value, V} -> collect_messages([V | Acc])
    after 100 -> lists:reverse(Acc)
    end.

collect_pair_messages(Acc) ->
    receive
        {pair, K, V} -> collect_pair_messages([{K, V} | Acc])
    after 100 -> lists:reverse(Acc)
    end.

%%% ============================================================================
%%% pairs_for_threading/2 (ADR 0131, BT-3841)
%%% ============================================================================

pairs_for_threading_untagged_map_test() ->
    ?assertEqual(
        [{a, 1}, {b, 2}],
        lists:sort(beamtalk_map:pairs_for_threading(#{a => 1, b => 2}, 'keysAndValuesDo:'))
    ),
    ?assertEqual([], beamtalk_map:pairs_for_threading(#{}, 'doWithKey:')).

pairs_for_threading_tagged_map_raises_type_error_test() ->
    %% An `Ets` handle or a value-type instance is a map tagged with its class.
    Tagged = #{'$beamtalk_class' => 'Ets', table => some_table},
    ?assertBtError(
        type_error,
        _,
        'keysAndValuesDo:',
        beamtalk_map:pairs_for_threading(Tagged, 'keysAndValuesDo:')
    ).

pairs_for_threading_non_map_raises_type_error_test() ->
    ?assertBtError(type_error, _, 'doWithKey:', beamtalk_map:pairs_for_threading(42, 'doWithKey:')).

%%% ============================================================================
%%% merge/2 (BT-6211)
%%% ============================================================================

merge_other_wins_test() ->
    ?assertEqual(
        #{a => 1, b => 3, c => 4}, beamtalk_map:merge(#{a => 1, b => 2}, #{b => 3, c => 4})
    ).

merge_accepts_a_tagged_map_test() ->
    %% A `Value` instance is a map tagged with its class; `merge:` has always
    %% accepted it, so the declaration is not a `Dictionary` guard.
    Tagged = #{'$beamtalk_class' => 'Point', x => 1},
    ?assertEqual(
        #{a => 1, '$beamtalk_class' => 'Point', x => 1},
        beamtalk_map:merge(#{a => 1}, Tagged)
    ).

merge_non_map_raises_the_one_wording_test() ->
    ?assertError(
        #{
            error := #beamtalk_error{
                kind = type_error,
                class = 'Dictionary',
                selector = 'merge:',
                message =
                    {beamtalk_string,
                        <<"Argument 1 of 'merge:' on Dictionary expects Dictionary, got Integer">>},
                details = #{
                    argument := 1,
                    parameter := other,
                    expected := 'Dictionary',
                    actual := 'Integer'
                }
            }
        },
        beamtalk_map:merge(#{a => 1}, 42)
    ).

%%% Module-level fixture (BT-4962): loading a compiled `bt@stdlib@*` module starts
%%% class processes; with no runtime app to own them they would outlive this suite.
eunit_wrapper_(Tests) -> beamtalk_test_class_teardown:leak_free(Tests).
