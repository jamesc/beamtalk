%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_condition_tests).

%%% **DDD Context:** Object System Context

-moduledoc """
The loops of `beamtalk_condition` answer what `lists` answers for a condition
that answers Booleans, and refuse any other answer (BT-7072).
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").

lists_to_try() ->
    [[], [1], [2], [1, 2], [2, 1], [1, 2, 3, 4], [4, 3, 2, 1], [2, 2, 2], [1, 1]].

agrees_with_lists_test() ->
    Even = fun(N) -> N rem 2 =:= 0 end,
    Odd = fun(N) -> not Even(N) end,
    [
        begin
            ?assertEqual(lists:filter(Even, L), beamtalk_condition:filter(Even, L, 'List', s)),
            ?assertEqual(lists:filter(Odd, L), beamtalk_condition:reject(Even, L, 'List', s)),
            ?assertEqual(
                length(lists:filter(Even, L)), beamtalk_condition:count(Even, L, 'List', s)
            ),
            ?assertEqual(lists:any(Even, L), beamtalk_condition:any(Even, L, 'List', s)),
            ?assertEqual(lists:all(Even, L), beamtalk_condition:all(Even, L, 'List', s)),
            ?assertEqual(
                lists:takewhile(Even, L), beamtalk_condition:takewhile(Even, L, 'List', s)
            ),
            ?assertEqual(
                lists:dropwhile(Even, L), beamtalk_condition:dropwhile(Even, L, 'List', s)
            ),
            ?assertEqual(
                lists:partition(Even, L), beamtalk_condition:partition(Even, L, 'List', s)
            ),
            ?assertEqual(
                case lists:search(Even, L) of
                    {value, V} -> {ok, V};
                    false -> not_found
                end,
                beamtalk_condition:detect(Even, L, 'List', s)
            ),
            ?assertEqual(
                lists:sort(fun erlang:'>='/2, L),
                beamtalk_condition:sort(fun erlang:'>='/2, L, 'List', s)
            )
        end
     || L <- lists_to_try()
    ].

another_answer_is_refused_test() ->
    One = fun(_) -> 1 end,
    [
        ?assertBtError(
            type_error, beamtalk_condition:Function(One, [a, b], 'List', 'select:')
        )
     || Function <- [
            filter, reject, count, any, all, takewhile, dropwhile, partition, detect
        ]
    ].

%% `lists:sort/2` takes another path for each length and order.
sort_refuses_another_answer_test() ->
    [
        ?assertBtError(
            type_error,
            beamtalk_condition:sort(fun(_, _) -> nil end, lists:seq(1, N), 'List', 'sort:')
        )
     || N <- [2, 3, 5, 40]
    ],
    %% Boolean for the first comparisons only.
    ?assertBtError(
        type_error,
        beamtalk_condition:sort(
            fun
                (A, B) when A < 20, B < 20 -> A =< B;
                (_, _) -> nil
            end,
            lists:seq(1, 40),
            'List',
            'sort:'
        )
    ).

%% An error of the block itself is not taken for its answer.
sort_leaves_the_blocks_own_error_test() ->
    ?assertError(
        {case_clause, 7},
        beamtalk_condition:sort(fun(_, _) -> error({case_clause, 7}) end, [1, 2], 'List', 'sort:')
    ).

message_names_the_condition_and_the_value_test() ->
    #{error := Error} = beamtalk_condition:not_boolean('List', 'select:', 5),
    ?assertMatch(#beamtalk_error{kind = type_error, class = 'List', selector = 'select:'}, Error),
    ?assertEqual(
        {beamtalk_string,
            <<"The condition of 'select:' must answer true or false, got 5 (Integer)">>},
        Error#beamtalk_error.message
    ),
    %% A value whose text can be long or hold a secret is named by its class.
    #{error := OfList} = beamtalk_condition:not_boolean('Block', 'whileTrue:', [1]),
    ?assertEqual(
        {beamtalk_string, <<"The condition of 'whileTrue:' must answer true or false, got List">>},
        OfList#beamtalk_error.message
    ).
