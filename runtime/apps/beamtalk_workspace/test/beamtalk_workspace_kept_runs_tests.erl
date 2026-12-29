%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_kept_runs_tests).

-moduledoc """
EUnit tests for `beamtalk_workspace_kept_runs` (BT-7376): what a person ran in the IDE,
encrypted by it.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

-define(KEPT, beamtalk_workspace_kept_runs).

kept_test_() ->
    {foreach, fun setup/0, fun cleanup/1, [
        fun the_runs_of_one_person_in_their_order/0,
        fun forgetting_is_for_one_person/0,
        fun the_last_200_are_kept/0,
        fun the_oldest_go_when_it_is_too_much/0,
        fun who_ran_nothing_for_longest_goes_first/0,
        fun what_makes_no_sense_is_refused/0,
        fun nothing_can_be_read_from_outside/0,
        fun it_ends_with_the_process/0
    ]}.

setup() ->
    ok = beamtalk_test_proc:stop_registered(?KEPT),
    {ok, _} = ?KEPT:start_link(),
    ok.

cleanup(_) ->
    beamtalk_test_proc:stop_registered(?KEPT).

whose(N) ->
    <<N:256>>.

the_runs_of_one_person_in_their_order() ->
    ok = ?KEPT:keep(whose(1), <<"one">>),
    ok = ?KEPT:keep(whose(2), <<"other">>),
    ok = ?KEPT:keep(whose(1), <<"two">>),
    ?assertEqual({ok, [<<"one">>, <<"two">>]}, ?KEPT:kept(whose(1))),
    ?assertEqual({ok, [<<"other">>]}, ?KEPT:kept(whose(2))),
    ?assertEqual({ok, []}, ?KEPT:kept(whose(3))).

forgetting_is_for_one_person() ->
    ok = ?KEPT:keep(whose(1), <<"one">>),
    ok = ?KEPT:keep(whose(2), <<"other">>),
    ok = ?KEPT:forget(whose(1)),
    ok = ?KEPT:forget(whose(3)),
    ?assertEqual({ok, []}, ?KEPT:kept(whose(1))),
    ?assertEqual({ok, [<<"other">>]}, ?KEPT:kept(whose(2))),
    %% Not only out of the list.
    ?assertEqual(1, table_size()).

the_last_200_are_kept() ->
    [ok = ?KEPT:keep(whose(1), <<N:32>>) || N <- lists:seq(1, 203)],
    ?assertEqual({ok, [<<N:32>> || N <- lists:seq(4, 203)]}, ?KEPT:kept(whose(1))),
    ?assertEqual(200, table_size()).

the_oldest_go_when_it_is_too_much() ->
    Large = binary:copy(<<"x">>, 1_000_000),
    ok = ?KEPT:keep(whose(1), <<"small">>),
    ok = ?KEPT:keep(whose(1), <<Large/binary, "1">>),
    ok = ?KEPT:keep(whose(1), <<Large/binary, "2">>),
    ok = ?KEPT:keep(whose(1), <<Large/binary, "3">>),
    %% The small one would still fit, but one between is gone.
    ?assertEqual(
        {ok, [<<Large/binary, "2">>, <<Large/binary, "3">>]}, ?KEPT:kept(whose(1))
    ),
    ?assertEqual(2, table_size()).

who_ran_nothing_for_longest_goes_first() ->
    [ok = ?KEPT:keep(whose(N), <<N:32>>) || N <- lists:seq(1, 50)],
    ok = ?KEPT:keep(whose(1), <<"again">>),
    ok = ?KEPT:keep(whose(51), <<"new">>),
    ?assertEqual({ok, []}, ?KEPT:kept(whose(2))),
    ?assertEqual({ok, [<<1:32>>, <<"again">>]}, ?KEPT:kept(whose(1))),
    ?assertEqual({ok, [<<"new">>]}, ?KEPT:kept(whose(51))),
    ?assertEqual(51, table_size()).

what_makes_no_sense_is_refused() ->
    ?assertMatch({error, #beamtalk_error{kind = not_kept}}, ?KEPT:keep(<<"me">>, <<"one">>)),
    TooLarge = binary:copy(<<"x">>, 1_048_577),
    ?assertMatch({error, #beamtalk_error{kind = not_kept}}, ?KEPT:keep(whose(1), TooLarge)),
    ?assertEqual({ok, []}, ?KEPT:kept(whose(1))).

nothing_can_be_read_from_outside() ->
    ok = ?KEPT:keep(whose(1), <<"one">>),
    %% White-box: what other code in this node can get at is the point here.
    #{table := Table} = State = sys:get_state(?KEPT),
    ?assertError(badarg, ets:tab2list(Table)),
    ?assertEqual(nomatch, binary:match(term_to_binary(State), <<"one">>)).

it_ends_with_the_process() ->
    ok = ?KEPT:keep(whose(1), <<"one">>),
    ok = beamtalk_test_proc:stop_registered(?KEPT),
    ?assertMatch({error, #beamtalk_error{kind = not_kept}}, ?KEPT:kept(whose(1))),
    ?assertMatch({error, #beamtalk_error{kind = not_kept}}, ?KEPT:keep(whose(1), <<"two">>)),
    {ok, _} = ?KEPT:start_link(),
    ?assertEqual({ok, []}, ?KEPT:kept(whose(1))).

table_size() ->
    %% White-box: a run that is out of the list must be out of memory too.
    #{table := Table} = sys:get_state(?KEPT),
    ets:info(Table, size).
