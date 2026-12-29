%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_kept_runs_tests).

-moduledoc """
EUnit tests for `beamtalk_workspace_kept_runs` (BT-7376): what the person ran in the IDE,
encrypted by it.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

-define(KEPT, beamtalk_workspace_kept_runs).

kept_test_() ->
    {foreach, fun setup/0, fun cleanup/1, [
        fun they_come_back_in_their_order_until_forgotten/0,
        fun the_last_200_are_kept/0,
        fun the_oldest_go_when_it_is_too_much/0,
        fun one_that_is_too_long_is_refused/0,
        fun it_ends_with_the_process/0
    ]}.

setup() ->
    ok = beamtalk_test_proc:stop_registered(?KEPT),
    {ok, _} = ?KEPT:start_link(),
    ok.

cleanup(_) ->
    beamtalk_test_proc:stop_registered(?KEPT).

they_come_back_in_their_order_until_forgotten() ->
    ?assertEqual({ok, []}, ?KEPT:kept()),
    ok = ?KEPT:keep(<<"one">>),
    ok = ?KEPT:keep(<<"two">>),
    ?assertEqual({ok, [<<"one">>, <<"two">>]}, ?KEPT:kept()),
    ok = ?KEPT:forget(),
    ?assertEqual({ok, []}, ?KEPT:kept()).

the_last_200_are_kept() ->
    [ok = ?KEPT:keep(<<N:32>>) || N <- lists:seq(1, 203)],
    ?assertEqual({ok, [<<N:32>> || N <- lists:seq(4, 203)]}, ?KEPT:kept()).

the_oldest_go_when_it_is_too_much() ->
    Large = binary:copy(<<"x">>, 1_000_000),
    [ok = ?KEPT:keep(Run) || Run <- [<<"small">>, <<Large/binary, "1">>]],
    [ok = ?KEPT:keep(<<Large/binary, N>>) || N <- "23"],
    %% The small one would still fit, but one between is gone.
    ?assertEqual({ok, [<<Large/binary, "2">>, <<Large/binary, "3">>]}, ?KEPT:kept()).

one_that_is_too_long_is_refused() ->
    TooLong = binary:copy(<<"x">>, 1_048_577),
    ?assertMatch({error, #beamtalk_error{kind = not_kept}}, ?KEPT:keep(TooLong)),
    ?assertEqual({ok, []}, ?KEPT:kept()).

it_ends_with_the_process() ->
    ok = ?KEPT:keep(<<"one">>),
    ok = beamtalk_test_proc:stop_registered(?KEPT),
    ?assertMatch({error, #beamtalk_error{kind = not_kept}}, ?KEPT:kept()),
    ?assertMatch({error, #beamtalk_error{kind = not_kept}}, ?KEPT:keep(<<"two">>)),
    ?assertMatch({error, #beamtalk_error{kind = not_kept}}, ?KEPT:forget()),
    {ok, _} = ?KEPT:start_link(),
    ?assertEqual({ok, []}, ?KEPT:kept()).
