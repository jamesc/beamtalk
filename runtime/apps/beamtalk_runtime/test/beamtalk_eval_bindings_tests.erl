%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_eval_bindings_tests).

-moduledoc """
Unit tests for beamtalk_eval_bindings (BT-7162). This module is the compiled
input: its `eval/1` runs the fun it finds in the bindings.
""".
-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").

-export([eval/1]).

eval(#{run := Run} = Bindings) -> Run(Bindings).

run(Fun) -> beamtalk_eval_bindings:eval(?MODULE, #{run => Fun, x => 1}).

lost(Fun) ->
    Caught =
        try run(Fun) of
            Answer -> {answered, Answer}
        catch
            error:Error -> Error
        end,
    ?assert(beamtalk_eval_bindings:is_lost(Caught)).

the_bindings_come_back_without_the_key_test() ->
    {7, Bindings} = run(fun(B) -> {7, B#{y => 2}} end),
    ?assertMatch(#{x := 1, y := 2}, Bindings),
    ?assertEqual([run, x, y], lists:sort(maps:keys(Bindings))).

a_users_dictionary_in_place_of_the_bindings_raises_test() ->
    lost(fun(_) -> {ok, #{a => 99}} end).

something_else_in_place_of_the_bindings_raises_test() ->
    lost(fun(_) -> {ok, 7} end).

the_bindings_of_another_input_raise_test() ->
    Self = self(),
    _ = run(fun(B) ->
        Self ! {earlier, B},
        {ok, B}
    end),
    Earlier =
        receive
            {earlier, B} -> B
        after 0 -> none
        end,
    lost(fun(_) -> {ok, Earlier} end).

the_bindings_as_the_answer_raise_test() ->
    lost(fun(B) -> {B, B} end),
    lost(fun(B) -> {{7, B}, B} end),
    lost(fun(B) -> {[{<<"1">>, 1}, {<<"2">>, {7, B}}], B} end).

the_bindings_in_a_variable_raise_test() ->
    lost(fun(B) -> {7, B#{y => {7, B}}} end).

dictionaries_and_pairs_of_the_user_pass_test() ->
    Values = [#{a => 1}, {ok, #{a => 1}}, [{<<"s">>, #{}}], [{<<"s">>, 1} | 2], [], {}],
    [?assertMatch({V, #{y := V}}, run(fun(B) -> {V, B#{y => V}} end)) || V <- Values].

an_error_of_the_input_passes_unchanged_test() ->
    ?assertError(boom, run(fun(_) -> error(boom) end)),
    ?assertThrow(away, run(fun(_) -> throw(away) end)).

only_this_error_is_lost_test() ->
    ?assertNot(beamtalk_eval_bindings:is_lost(beamtalk_error:new(internal_error, 'REPL'))),
    ?assertNot(beamtalk_eval_bindings:is_lost(boom)).

%% BT-7178: the session gets a copy, in which nothing is shared.
variables_that_a_copy_makes_too_large_raise_test() ->
    Doubled = lists:foldl(fun(_, A) -> {A, fun() -> A end} end, 1, lists:seq(1, 50)),
    ?assertBtError(resource_limit, run(fun(B) -> {7, B#{y => Doubled}} end)),
    ?assertBtError(resource_limit, run(fun(B) -> {Doubled, B} end)),
    ?assertBtError(resource_limit, run(fun(B) -> {7, B#{x := Doubled}} end)).

%% The answer, the variable and the list it is made of have five copies of the list (BT-7178).
a_variable_with_large_data_twice_passes_test() ->
    Long = lists:seq(1, 1_000_000),
    Input = fun(#{long := L} = B) -> {[L, L], B#{y => [L, L]}} end,
    ?assertMatch(
        {_, #{y := [_, _]}},
        beamtalk_eval_bindings:eval(?MODULE, #{run => Input, long => Long})
    ).

%% Five steps with one list: each is checked alone, as the variables are (BT-7178).
traced_steps_with_the_same_large_data_pass_test() ->
    Long = lists:seq(1, 1_000_000),
    Input = fun(#{long := L} = B) ->
        {[{<<"a := long">>, L} || _ <- lists:seq(1, 5)], B#{a => L}}
    end,
    ?assertMatch(
        {[_, _, _, _, _], #{a := [_ | _]}},
        beamtalk_eval_bindings:eval(?MODULE, #{run => Input, long => Long}, steps)
    ).
