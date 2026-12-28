%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_exit_reason_tests).

-moduledoc """
EUnit tests for beamtalk_exit_reason (ADR 0172 §3): which kind each exit reason
of Erlang is, and which of them has an exception.
""".
-include("beamtalk.hrl").
-include_lib("eunit/include/eunit.hrl").

every_other_end_has_no_error_test_() ->
    [
        ?_assertEqual(
            #{?BT_CLASS_TAG_KEY => 'ExitReason', kind => Kind, error => nil, raw => Raw},
            beamtalk_exit_reason:from_term(Raw)
        )
     || {Raw, Kind} <- [
            {normal, normal},
            {shutdown, shutdown},
            {{shutdown, {any, term}}, shutdown},
            {killed, killed},
            {noproc, gone},
            {noconnection, disconnected}
        ]
    ].

a_crash_has_an_exception_test_() ->
    [
        ?_assertMatch(
            #{kind := crashed, raw := Raw, error := #{error := #beamtalk_error{}}},
            beamtalk_exit_reason:from_term(Raw)
        )
     || Raw <- [
            broken,
            {badarith, [{erlang, '/', [1, 0], []}]},
            {noproc, {gen_server, call, [x]}},
            {{shutdown, x}, []},
            <<"text">>
        ]
    ].

an_error_of_the_actor_is_that_error_test() ->
    Error = beamtalk_error:new(type_error, 'Job', 'run:'),
    #{error := #{error := Cause}} = beamtalk_exit_reason:from_term(
        {Error, [{?MODULE, run, 1, []}]}
    ),
    ?assertEqual({type_error, 'run:'}, {Cause#beamtalk_error.kind, Cause#beamtalk_error.selector}).
